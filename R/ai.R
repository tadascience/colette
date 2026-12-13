# The only file that calls a model, with ai-tools.R for the programs that do it for a plan.
#
# A task is a request, a list with `system`, `prompt` and `fields` (the names of the texts and flags wanted
# back), and a function that applies the reply. Building and applying are ordinary functions, tested
# without a model.

#' Choose who answers for Colette
#'
#' `ai_provider()` uses the ellmer package and the model named in the private
#' configuration (see [private_config_path()]):
#'
#' ```yaml
#' ai:
#'   model: anthropic            # or "ollama/<model>", "openai/<model>"...
#' ```
#'
#' `claude-code` and `codex`, or `claude-code/<model>` and `codex/<model>`, run
#' the program of that name, which you install and sign in to yourself: it can
#' use a plan that you already have. It answers without tools, so it reads none
#' of your files.
#'
#' Anything else is passed to [ellmer::chat()] as it is, and ellmer finds the
#' credentials, usually in an environment variable. Most providers bill each
#' request to the account that the key belongs to; a local model is free. What
#' each reply used is kept in the private data, in `ai-usage.csv`, and the
#' application shows the total of the month.
#'
#' `custom_ai()` makes a provider from a function, to use something else than ellmer or to test.
#'
#' @param journal A [journal()], or its path.
#' @param ask A function of `system`, `prompt` and `fields` that returns a named list. `fields` is a named
#'   character vector: `"string"` or `"boolean"` for each element wanted.
#' @param name What to call the provider in interview records.
#' @return An object of class `colette_ai`, or `NULL` when no model is configured. Everything but
#'   interviews and drafts works without one.
#' @export
ai_provider <- function(journal) {
  journal <- journal(journal)
  model <- journal$private$ai$model
  if (is.null(model)) return(NULL)
  model_ai(model, journal)
}

# Who answers, from the name of a model.
model_ai <- function(model, journal) {
  if (is_tool(sub("/.*$", "", model))) return(tool_ai(model, journal))
  rlang::check_installed("ellmer", "to use this model.")
  ellmer_ai(model, journal)
}

ellmer_ai <- function(model, journal) {
  chat <- function(system) ellmer::chat(model, system_prompt = system, echo = "none")
  count <- function(asked) {
    count_usage(log_chat(journal, sub("/.*$", "", model), asked))
  }
  structure(list(
    name = model,
    ask = function(system, prompt, fields) {
      asked <- chat(system)
      reply <- asked$chat_structured(prompt, type = ellmer_type(fields))
      count(asked)
      reply
    },
    ask_async = function(system, prompt, fields) {
      asked <- chat(system)
      promises::then(asked$chat_structured_async(prompt, type = ellmer_type(fields)), function(reply) {
        count(asked)
        reply
      })
    }
  ), class = "colette_ai")
}

ellmer_type <- function(fields) {
  types <- lapply(fields, function(type) {
    switch(type, string = ellmer::type_string(), boolean = ellmer::type_boolean())
  })
  do.call(ellmer::type_object, as.list(types))
}

#' @rdname ai_provider
#' @export
custom_ai <- function(ask, name = "custom") {
  structure(list(
    name = name, ask = ask,
    ask_async = function(...) promises::promise(function(resolve, reject) resolve(ask(...)))
  ), class = "colette_ai")
}

#' @export
print.colette_ai <- function(x, ...) {
  cli::cli_text("AI provider for Colette: {.val {x$name}}")
  invisible(x)
}

run_request <- function(ai, request) check_reply(ai$ask(request$system, request$prompt, request$fields), request)

run_request_async <- function(ai, request) {
  # An error before the request leaves, a missing key for example, is a failed promise too.
  promises::then(
    promises::promise(function(resolve, reject) resolve(ai$ask_async(request$system, request$prompt, request$fields))),
    function(reply) check_reply(reply, request)
  )
}

check_reply <- function(reply, request) {
  for (field in names(request$fields)) {
    ok <- switch(request$fields[[field]],
      string = rlang::is_string(reply[[field]]) && nzchar(trimws(reply[[field]])),
      boolean = rlang::is_bool(reply[[field]])
    )
    if (!isTRUE(ok)) cli::cli_abort("The model\u2019s reply has no usable {.field {field}}. Try again.")
  }
  reply
}

need_ai <- function(ai) {
  if (is.null(ai)) {
    cli::cli_abort(c(
      "No AI model is configured for this journal.",
      i = "Choose {.emph Set up AI} in the application, or name one as {.field ai.model} in the file given by {.fn private_config_path}."
    ))
  }
}

conventions <- function(journal) {
  files <- file.path(journal$root, journal$config$editorial$conventions)
  files <- files[file.exists(files)]
  if (!length(files)) return("(The journal has no written conventions.)")
  paste(vapply(files, read_text, ""), collapse = "\n\n")
}

# Text that others wrote (issue titles, pages) is given to the model between markers, as material.
material <- function(title, text) {
  sprintf("# %s\n\n<material>\n%s\n</material>\n", title, trimws(gsub("</?material>", "", text)))
}

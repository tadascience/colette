# Choosing a model from the application. Colette works without one.
#
# Keys are never asked for nor written: they stay where ellmer finds them, in environment variables. Nor are logins: one
# signs in with the program itself. What is kept is the name of the model, in the private configuration.

# `url` is where to get what is missing.
ai_services <- list(
  "claude-code" = list(label = "Claude Code, with a Claude plan", url = "https://code.claude.com/docs/en/setup"),
  codex = list(label = "Codex, with a ChatGPT plan", url = "https://learn.chatgpt.com/docs/codex/cli"),
  anthropic = list(label = "Anthropic (Claude)", keys = "ANTHROPIC_API_KEY", url = "https://platform.claude.com/settings/keys"),
  openai = list(label = "OpenAI (GPT)", keys = "OPENAI_API_KEY", url = "https://platform.openai.com/api-keys"),
  google_gemini = list(label = "Google (Gemini)", keys = c("GEMINI_API_KEY", "GOOGLE_API_KEY"), url = "https://aistudio.google.com/apikey"),
  mistral = list(label = "Mistral", keys = "MISTRAL_API_KEY", url = "https://console.mistral.ai/api-keys"),
  ollama = list(label = "Ollama, on this computer", url = "https://ollama.com/download")
)

has_key <- function(service) any(nzchar(Sys.getenv(service$keys)))

# Writes `ai.model` in the private configuration, and leaves the rest of the file as it is, comments included. `NULL` is
# no model.
save_model <- function(journal, model) {
  path <- private_config_path(journal$root)
  if (is.null(model) && !file.exists(path)) return(invisible(path))
  lines <- if (file.exists(path)) strsplit(read_text(path), "\n")[[1]] else character()
  at <- grep("^ai:", lines)
  if (length(at)) {
    # The section goes on until something else starts at the margin.
    rest <- seq_along(lines) > at[1]
    end <- which(rest & grepl("^[^ \t#]", lines))
    inside <- rest & seq_along(lines) < (if (length(end)) end[1] else length(lines) + 1L)
    lines <- lines[!(inside & grepl("^[ \t]+model:", lines))]
    lines[at[1]] <- "ai:"
  } else if (!is.null(model)) {
    lines <- c(lines, if (length(lines)) "", "ai:")
    at <- length(lines)
  }
  if (!is.null(model)) lines <- append(lines, paste0("  model: ", jsonlite::toJSON(model, auto_unbox = TRUE)), at[1])
  text <- paste0(paste(lines, collapse = "\n"), "\n")
  # Read back before anything is replaced.
  trial <- tempfile(fileext = ".yml")
  on.exit(unlink(trial))
  write_text(trial, text)
  if (!identical(read_private_config(trial)$ai$model, model)) cli::cli_abort("Could not write the model in {.file {path}}.")
  write_text(path, text)
  Sys.chmod(path, "0600")
  invisible(path)
}

# The smallest request there is: whether the model answers, in the form that the application needs.
hello_request <- function() list(
  system = "You check that an application can reach you.", prompt = "Set `ready` to true.", fields = c(ready = "boolean")
)

# What is missing before a service can be used, as `text` and the `code` that gets it. NULL when nothing is. `status` is the [tool_status()] of
# a program.
service_needs <- function(name, status = NULL) {
  service <- ai_services[[name]]
  if (is_tool(name)) {
    tool <- ai_tools[[name]]
    if (is.null(status)) return(list(text = paste("Install", tool$name, "and sign in to it."), url = service$url))
    if (!status$signed_in) return(list(text = paste(tool$name, "is installed, but not signed in. In a terminal, run:"), code = tool$sign_in))
    return(NULL)
  }
  if (!requireNamespace("ellmer", quietly = TRUE)) {
    return(list(text = "Colette reaches it with the ellmer package. In R, run:", code = "pak::pak(\"ellmer\")"))
  }
  if (length(service$keys) && !has_key(service)) {
    return(list(
      text = "It needs a key. Put it in ~/.Renviron, after the equals sign, and start colette again. Never paste it here.",
      code = paste0(service$keys[1], "="), url = service$url
    ))
  }
}

# Who bills, said before a model is chosen. `plan`: a program is signed in with a subscription.
billing_text <- function(name, plan = FALSE) {
  if (name == "ollama") return("Free: it runs on this computer.")
  if (is_tool(name) && plan) return("It uses the plan that you signed in with, and counts towards its limits.")
  if (is_tool(name)) return("You are signed in without a plan: each request is charged to the account that you signed in with.")
  "Each request is charged to the account that the key belongs to. A subscription to its chat application usually does not cover it."
}

setup_ai_dialog <- function(current) {
  services <- vapply(ai_services, function(s) s$label, "")
  found <- vapply(names(services), function(name) {
    if (is_tool(name)) !is.null(find_tool(name)) else has_key(ai_services[[name]])
  }, logical(1))
  chosen <- if (!is.null(current)) sub("/.*$", "", current)
  if (!isTRUE(chosen %in% names(services))) chosen <- names(services)[c(which(found), 1L)[1]]
  shiny::modalDialog(
    title = "Set up AI", easyClose = TRUE,
    htmltools::p(
      "Colette can interview you, and draft from what you said. What they read is sent to the service that you choose: the activity, your ",
      "pages and your answers. They are asked only when you click."
    ),
    shiny::radioButtons("ai_service", NULL, stats::setNames(names(services), paste0(services, ifelse(found, " \u2014 found here", ""))), chosen, width = "100%"),
    shiny::uiOutput("ai_details"),
    shiny::uiOutput("ai_result"),
    footer = htmltools::tagList(
      if (!is.null(current)) shiny::actionButton("ai_stop", "Work without AI", class = "me-auto"),
      shiny::modalButton("Cancel"), shiny::actionButton("ai_connect", "Connect", class = "btn-primary")
    )
  )
}

service_view <- function(name, current = NULL, status = NULL) {
  needs <- service_needs(name, status)
  if (!is.null(needs)) return(htmltools::div(
    htmltools::p(class = "mb-2", needs$text, if (!is.null(needs$url)) htmltools::a(href = needs$url, target = "_blank", rel = "noopener", "See how")),
    if (!is.null(needs$code)) htmltools::tags$pre(needs$code)
  ))
  model <- if (!is.null(current) && startsWith(current, paste0(name, "/"))) substring(current, nchar(name) + 2L) else ""
  htmltools::tagList(
    shiny::textInput("ai_model", "Model", model, placeholder = if (name == "ollama") "One that you have, such as the name that `ollama list` gives" else "Its default"),
    htmltools::p(class = "text-secondary small", billing_text(name, isTRUE(status$plan)), " Connecting sends one short question.")
  )
}

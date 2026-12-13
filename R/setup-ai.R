# Choosing a model from the application. Colette works without one, and says what one would add.
#
# Keys are never asked for nor written: they stay where ellmer finds them, in environment variables. Nor are logins: one
# signs in with the program itself. What is kept is the name of the model, in the private configuration.

# `url` is where to get what is missing, `prices` the page that says what it costs.
ai_services <- list(
  "claude-code" = list(
    label = "Claude Code, with a Claude plan", url = "https://code.claude.com/docs/en/setup",
    prices = c("Claude plans and prices" = "https://claude.com/pricing")
  ),
  codex = list(
    label = "Codex, with a ChatGPT plan", url = "https://learn.chatgpt.com/docs/codex/cli",
    prices = c("ChatGPT plans and Codex limits" = "https://learn.chatgpt.com/docs/pricing")
  ),
  anthropic = list(
    label = "Anthropic (Claude)", keys = "ANTHROPIC_API_KEY", url = "https://platform.claude.com/settings/keys",
    prices = c("Anthropic API prices" = "https://platform.claude.com/docs/en/about-claude/pricing")
  ),
  openai = list(
    label = "OpenAI (GPT)", keys = "OPENAI_API_KEY", url = "https://platform.openai.com/api-keys",
    prices = c("OpenAI API prices" = "https://developers.openai.com/api/docs/pricing")
  ),
  google_gemini = list(
    label = "Google (Gemini)", keys = c("GEMINI_API_KEY", "GOOGLE_API_KEY"), url = "https://aistudio.google.com/apikey",
    prices = c("Gemini API prices" = "https://aistudio.google.com/docs/pricing")
  ),
  mistral = list(
    label = "Mistral", keys = "MISTRAL_API_KEY", url = "https://console.mistral.ai/api-keys",
    prices = c("Mistral API prices" = "https://docs.mistral.ai/inference/pricing")
  ),
  ollama = list(
    label = "Ollama, on this computer", url = "https://ollama.com/download",
    prices = c("Models to choose from, and their size" = "https://ollama.com/library")
  )
)

has_ellmer <- function() requireNamespace("ellmer", quietly = TRUE)

has_key <- function(service) !length(service$keys) || any(nzchar(Sys.getenv(service$keys)))

renviron_path <- function() {
  path <- Sys.getenv("R_ENVIRON_USER")
  if (nzchar(path)) path else "~/.Renviron"
}

# The models that Ollama has here. NULL when it is not running.
local_models <- function() {
  tryCatch(as.character(suppressMessages(ellmer::models_ollama())$id), error = function(e) NULL)
}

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

# ---- what is shown ----

# What a model adds, and what it does not change.
ai_benefits <- function() {
  item <- function(title, text) htmltools::tags$li(htmltools::strong(title, .noWS = "after"), text)
  htmltools::div(
    class = "colette-benefits",
    htmltools::p(class = "mb-1", "With AI, Colette can:"),
    htmltools::tags$ul(
      class = "mb-2",
      item("Interview you", " about your day: why you did things, what was hard, what comes next."),
      item("Suggest a summary", ", or a whole entry, from your activity, your notes and what you said."),
      item("Tell a longer story", ": the overview of a month, a quarter or a year.")
    ),
    htmltools::p(class = "mb-0", "You decide what goes in. They are asked only when you click, and never change your own words.")
  )
}

# Shown before the button is used, with the mouse or the keyboard.
setup_ai_button <- function(id, label = "Set up AI", class = "btn-primary btn-sm", button = shiny::actionButton) {
  bslib::tooltip(button(id, label, class = class), ai_benefits(), placement = "right", options = list(customClass = "colette-tooltip"))
}

ai_invitation <- function(declined) {
  if (declined) return(setup_ai_button("setup_ai", class = "colette-legend", button = shiny::actionLink))
  htmltools::div(
    class = "colette-invitation",
    htmltools::div(
      class = "d-flex gap-2 align-items-center mb-2",
      htmltools::img(src = "colette/colette.svg", alt = "", width = 36, height = 36),
      htmltools::strong("Colette is more useful with AI")
    ),
    htmltools::p(class = "small mb-2", "Be interviewed about your day, and get drafts to start from. Everything else works without it."),
    htmltools::div(
      class = "d-flex gap-2 align-items-center",
      setup_ai_button("setup_ai"),
      shiny::actionLink("decline_ai", "Not now", class = "small")
    )
  )
}

setup_ai_dialog <- function(current) {
  services <- vapply(ai_services, function(s) s$label, "")
  installed <- vapply(names(services), function(name) is_tool(name) && !is.null(find_tool(name)), logical(1))
  key <- vapply(ai_services, function(s) length(s$keys) > 0L && has_key(s), logical(1))
  labels <- paste0(services, ifelse(installed, " \u2014 installed", ifelse(key, " \u2014 key found", "")))
  found <- installed | key
  chosen <- if (!is.null(current)) sub("/.*$", "", current)
  if (!isTRUE(chosen %in% names(services))) chosen <- names(services)[c(which(found), 1L)[1]]
  shiny::modalDialog(
    title = "Set up AI", easyClose = TRUE, size = "l",
    bslib::layout_columns(
      col_widths = c(5, 7), fill = FALSE, gap = "2rem",
      htmltools::div(
        ai_benefits(),
        htmltools::p(
          class = "text-secondary small mt-3",
          "What Colette reads is sent to the service you choose: the day's activity, your pages, and your answers, off the record included."
        )
      ),
      htmltools::div(
        shiny::radioButtons(
          "ai_service", "Who answers for Colette", width = "100%",
          choiceNames = labels, choiceValues = names(services), selected = chosen
        ),
        shiny::uiOutput("ai_details")
      )
    ),
    shiny::uiOutput("ai_result"),
    footer = htmltools::tagList(
      if (!is.null(current)) shiny::actionButton("ai_stop", "Work without AI", class = "me-auto"),
      shiny::modalButton("Cancel"), shiny::uiOutput("ai_connect_button", inline = TRUE)
    )
  )
}

# What a service needs, and the model to use. `models` is what Ollama has, and `status` the
# [tool_status()] of a program, when it is the one.
service_view <- function(name, current, models = NULL, status = NULL) {
  service <- ai_services[[name]]
  link <- function(text, url = service$url) {
    htmltools::a(href = url, target = "_blank", rel = "noopener", text, .noWS = "after")
  }
  again <- function(label) shiny::actionButton("ai_check", label, class = "btn-sm")
  model <- if (!is.null(current) && startsWith(current, paste0(name, "/"))) substring(current, nchar(name) + 2L) else ""
  billing <- htmltools::div(
    class = "colette-invitation small mb-2", htmltools::strong("What it costs. "), billing_text(name, isTRUE(status$plan)),
    if (name != "ollama") " Colette asks only when you click, one request for each question or draft, and shows the total of the month.",
    htmltools::div(class = "mt-1", link(names(service$prices), service$prices[[1]]))
  )
  if (is_tool(name)) {
    tool <- ai_tools[[name]]
    if (is.null(status)) return(htmltools::tagList(
      htmltools::p("It is not installed here. ", link(paste("Install", tool$name)), ", and sign in to it."),
      htmltools::p(class = "small", link(names(service$prices), service$prices[[1]])),
      again("Look for it again")
    ))
    if (!status$signed_in) return(htmltools::tagList(
      htmltools::p("It is installed, but not signed in. In a terminal, run:"),
      htmltools::tags$pre(tool$sign_in),
      htmltools::p(class = "small", link(names(service$prices), service$prices[[1]])),
      again("I signed in")
    ))
    return(htmltools::tagList(
      shiny::textInput("ai_model", "Model (optional)", model, placeholder = paste("The default of", tool$name)),
      billing,
      htmltools::p(
        class = "text-secondary small", "It answers without tools: it cannot read your files or run anything. ",
        if (name == "codex") "Codex adds instructions of its own, about 20,000 tokens for each request. ",
        htmltools::strong("Connect"), " sends one short question."
      )
    ))
  }
  if (!has_ellmer()) return(htmltools::tagList(
    htmltools::p("Colette reaches it with the ellmer package. Install it in R:"),
    htmltools::tags$pre("pak::pak(\"ellmer\")"), again("I installed it")
  ))
  if (name == "ollama") {
    if (is.null(models)) return(htmltools::tagList(
      htmltools::p("It is free, and what you say stays on this computer. ", link("Install Ollama"), ", start it, and get a model in it."),
      again("Look for it again")
    ))
    if (!length(models)) return(htmltools::tagList(
      htmltools::p("Ollama is running, without a model. Get one first, see ", link("its site"), "."), again("Look again")
    ))
    return(htmltools::tagList(
      shiny::selectInput("ai_model", "Model", models, selected = if (model %in% models) model), billing
    ))
  }
  if (!has_key(service)) return(htmltools::tagList(
    htmltools::p("It needs a key, which you get from ", link("your account there"), "."),
    billing,
    htmltools::p("Add this line to ", htmltools::code(renviron_path(), .noWS = "after"), ", with your key after the equals sign:"),
    htmltools::tags$pre(paste0(service$keys[1], "=")),
    htmltools::p(class = "text-secondary small", "Do not paste a key here: Colette does not ask for it, and does not keep it."),
    again("I added it")
  ))
  htmltools::tagList(
    shiny::textInput("ai_model", "Model (optional)", model, placeholder = "The one that ellmer recommends"),
    billing,
    htmltools::p(class = "text-secondary small", htmltools::strong("Connect"), " sends one short question, which is charged too.")
  )
}

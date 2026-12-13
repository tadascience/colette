# Claude Code and Codex: programs that the person installed and signed in to, so that a plan they already have can be used.
#
# colette runs the program as it is, and never reads, copies or asks for a login. The prompt holds text written by
# strangers (titles of issues), so the program answers without tools: no commands, no files, no web. It is not given the
# person's own instructions either: they may be private, and they are not about the journal.

ai_tools <- list(
  "claude-code" = list(program = "claude", name = "Claude Code", sign_in = "claude auth login"),
  codex = list(program = "codex", name = "Codex", sign_in = "codex login")
)

is_tool <- function(service) service %in% names(ai_tools)

user_home <- function() if (.Platform$OS.type == "windows") Sys.getenv("USERPROFILE") else path.expand("~")

# An application started from the desktop may not have the PATH of a terminal.
find_tool <- function(service) {
  program <- ai_tools[[service]]$program
  found <- unname(Sys.which(program))
  if (nzchar(found)) return(found)
  usual <- file.path(c(file.path(user_home(), ".local", "bin"), "/opt/homebrew/bin", "/usr/local/bin"), program)
  usual <- usual[file.exists(usual)]
  if (length(usual)) usual[1]
}

# Without keys: with one, the program would bill its account instead of using the plan. The others are none of its business.
tool_env <- function(...) {
  env <- Sys.getenv()
  env <- stats::setNames(as.character(env), names(env))
  secret <- grepl("(_API_KEY|_TOKEN|_PAT|_SECRET|_PASSWORD)$", names(env)) & names(env) != "CLAUDE_CODE_OAUTH_TOKEN"
  env <- env[!secret]
  more <- c(...)
  env[names(more)] <- more
  env
}

# `NULL` when the program is not installed. `plan`: a subscription is used, not an account billed for each request.
tool_status <- function(service) {
  program <- find_tool(service)
  if (is.null(program)) return(NULL)
  args <- if (service == "codex") c("login", "status") else c("auth", "status")
  result <- tryCatch(
    processx::run(program, args, env = tool_env(), error_on_status = FALSE, timeout = 20),
    error = function(e) list(status = 1L, stdout = "", stderr = "")
  )
  signed_in <- identical(as.integer(result$status), 0L)
  plan <- if (service == "codex") {
    grepl("using ChatGPT", paste(result$stdout, result$stderr), fixed = TRUE)
  } else {
    status <- tryCatch(jsonlite::fromJSON(result$stdout), error = function(e) NULL)
    identical(status$authMethod, "claude.ai") && !is.null(status$subscriptionType)
  }
  list(signed_in = signed_in, plan = signed_in && plan)
}

tool_schema <- function(fields) {
  jsonlite::toJSON(list(
    type = "object", properties = lapply(fields, function(type) list(type = type)),
    required = I(names(fields)), additionalProperties = FALSE
  ), auto_unbox = TRUE)
}

claude_args <- function(system_file, schema, model = NULL) {
  c(
    "-p", "--safe-mode", "--tools", "", "--strict-mcp-config", "--disable-slash-commands", "--no-session-persistence",
    "--system-prompt-file", system_file, "--output-format", "json", "--json-schema", schema,
    if (!is.null(model)) c("--model", model)
  )
}

# What Codex could act or look with. `known` is what the installed version has: it refuses a name that it does not know.
codex_args <- function(dir, schema_file, known, model = NULL) {
  off <- c(
    "shell_tool", "unified_exec", "view_image", "image_generation", "multi_agent", "apps", "plugins", "remote_plugin",
    "memories", "goals", "hooks", "browser_use", "browser_use_external", "in_app_browser", "computer_use", "tool_suggest",
    "sleep_tool", "skill_mcp_dependency_install", "shell_snapshot"
  )
  if (!"shell_tool" %in% known) {
    cli::cli_abort("This version of Codex does not say how to keep it from running commands, so Colette does not use it.")
  }
  c(
    "exec", "--cd", dir, "--sandbox", "read-only", "--ephemeral", "--skip-git-repo-check", "--ignore-user-config", "--ignore-rules",
    "-c", "approval_policy=\"never\"", "-c", "web_search=\"disabled\"",
    unlist(lapply(intersect(off, known), function(feature) c("--disable", feature))),
    "--output-schema", schema_file, "--json", if (!is.null(model)) c("--model", model), "-"
  )
}

# Codex reads instructions and skills from its home, so Colette's sessions have their own. It holds a link to the login.
codex_home <- function() {
  theirs <- Sys.getenv("CODEX_HOME")
  if (!nzchar(theirs)) theirs <- file.path(user_home(), ".codex")
  login <- normalizePath(file.path(theirs, "auth.json"), mustWork = FALSE)
  if (!file.exists(login)) {
    cli::cli_abort(c(
      "Codex keeps no login in {.file {login}}.",
      i = "Run {.code codex login}. If you did, set {.code cli_auth_credentials_store = \"file\"} in its configuration first."
    ))
  }
  home <- file.path(colette_dir("data"), "codex")
  dir.create(home, recursive = TRUE, showWarnings = FALSE, mode = "0700")
  link <- file.path(home, "auth.json")
  if (!identical(normalizePath(link, mustWork = FALSE), login)) {
    unlink(link)
    if (!isTRUE(suppressWarnings(file.symlink(login, link)))) cli::cli_abort("Could not link to the login of Codex from {.file {home}}.")
  }
  normalizePath(home)
}

codex_features <- function(program, env) {
  listed <- processx::run(program, c("features", "list"), env = env, error_on_status = FALSE, timeout = 20)$stdout
  sub("\\s.*$", "", strsplit(listed, "\n")[[1]])
}

# ---- what comes back ----

read_claude <- function(out) {
  # One line of JSON, sometimes after a warning.
  lines <- grep("^\\{", strsplit(out, "\n")[[1]], value = TRUE)
  said <- tryCatch(jsonlite::fromJSON(lines[length(lines)]), error = function(e) NULL)
  if (is.null(said) || isTRUE(said$is_error)) return(list(error = said$result))
  used <- said$usage
  list(
    reply = said$structured_output, model = paste(names(said$modelUsage), collapse = " "),
    input = sum(used$input_tokens, used$cache_creation_input_tokens, used$cache_read_input_tokens),
    output = sum(used$output_tokens), cost = said$total_cost_usd %||% NA_real_
  )
}

read_codex <- function(out) {
  events <- lapply(strsplit(out, "\n")[[1]], function(line) {
    tryCatch(jsonlite::fromJSON(line, simplifyVector = FALSE), error = function(e) NULL)
  })
  found <- list(input = 0, output = 0, cost = NA_real_, model = "default")
  for (event in events) {
    type <- if (is.list(event)) event$type %||% "" else ""
    if (type == "item.completed" && identical(event$item$type, "agent_message")) last <- event$item$text
    if (type == "error") found$error <- event$message
    if (type == "turn.failed") found$error <- event$error$message %||% found$error
    if (type == "turn.completed") {
      found$error <- NULL  # it recovered
      found$input <- event$usage$input_tokens %||% 0
      found$output <- event$usage$output_tokens %||% 0
      # The last message is the answer; those before say what it is doing.
      found$reply <- tryCatch(jsonlite::fromJSON(last), error = function(e) NULL)
    }
  }
  found
}

# ---- one request ----

start_tool <- function(service, model, system, prompt, fields) {
  program <- find_tool(service)
  if (is.null(program)) cli::cli_abort("{ai_tools[[service]]$name} is not installed, or not found.")
  dir <- tempfile("colette-ai-")
  work <- file.path(dir, "empty")
  dir.create(work, recursive = TRUE, mode = "0700")
  path <- function(name) file.path(dir, name)
  # In files: command lines can be read by everyone on the computer.
  if (service == "codex") {
    home <- codex_home()
    env <- tool_env(CODEX_HOME = home, HOME = home)
    write_text(path("schema.json"), tool_schema(fields))
    write_text(path("prompt"), paste0(system, "\n\nAnswer from what is below, without any tool.\n\n", prompt))
    args <- codex_args(work, path("schema.json"), codex_features(program, env), model)
  } else {
    env <- tool_env()
    write_text(path("system"), system)
    write_text(path("prompt"), prompt)
    args <- claude_args(path("system"), tool_schema(fields), model)
  }
  process <- processx::process$new(
    program, args, stdin = path("prompt"), stdout = path("out"), stderr = path("err"), env = env, wd = work, cleanup_tree = TRUE
  )
  list(process = process, dir = dir, service = service)
}

finish_tool <- function(run, journal) {
  on.exit(unlink(run$dir, recursive = TRUE))
  said <- function(name) {
    path <- file.path(run$dir, name)
    if (file.exists(path)) read_text(path) else ""
  }
  found <- if (run$service == "codex") read_codex(said("out")) else read_claude(said("out"))
  name <- ai_tools[[run$service]]$name
  if (!is.null(found$error) || run$process$get_exit_status() != 0L || is.null(found$reply)) {
    why <- found$error %||% trimws(said("err"))
    why <- if (length(why) && nzchar(why)) substr(why, 1, 500) else "It did not say why."
    cli::cli_abort(c("{name} did not answer.", x = "{why}"))
  }
  count_usage({
    plan <- isTRUE(tool_status(run$service)$plan)
    log_usage(journal, run$service, found$model, found$input, found$output, if (plan) 0 else found$cost)
  })
  as.list(found$reply)
}

tool_ai <- function(name, journal, limit = 300) {
  service <- sub("/.*$", "", name)
  model <- if (grepl("/", name, fixed = TRUE)) sub("^[^/]*/", "", name)
  stop_late <- function(run) {
    run$process$kill_tree()
    unlink(run$dir, recursive = TRUE)
    simpleError(sprintf("%s did not answer within %s minutes.", ai_tools[[service]]$name, round(limit / 60)))
  }
  structure(list(
    name = name,
    ask = function(system, prompt, fields) {
      run <- start_tool(service, model, system, prompt, fields)
      run$process$wait(limit * 1000)
      if (run$process$is_alive()) stop(stop_late(run))
      finish_tool(run, journal)
    },
    ask_async = function(system, prompt, fields) promises::promise(function(resolve, reject) {
      run <- start_tool(service, model, system, prompt, fields)
      until <- Sys.time() + limit
      look <- function() {
        if (!run$process$is_alive()) {
          tryCatch(resolve(finish_tool(run, journal)), error = reject)
        } else if (Sys.time() > until) {
          reject(stop_late(run))
        } else {
          later::later(look, 0.2)
        }
      }
      look()
    })
  ), class = "colette_ai")
}

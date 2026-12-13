# Tests never use the network, the user's GitHub login, or the user's configuration.

local_journal <- function(config = list(), private = list(), git = FALSE, env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  home <- withr::local_tempdir(.local_envir = env)
  withr::local_envvar(c(
    COLETTE_HOME = home, GITHUB_PAT = "", GH_TOKEN = "", GITHUB_TOKEN = "",
    GIT_CONFIG_GLOBAL = file.path(home, "gitconfig"), GIT_CONFIG_NOSYSTEM = "1", LANGUAGE = "en"
  ), .local_envir = env)
  writeLines(c("[user]", "name = Ada", "email = ada@example.org", "[init]", "defaultBranch = main"), file.path(home, "gitconfig"))
  shared <- utils::modifyList(list(
    author = list(github = "ada", name = "Ada Lovelace"),
    timezone = "Europe/Paris",
    sources = list(repos = list("ada/engine", "lab/*"))
  ), config)
  yaml::write_yaml(shared, file.path(root, "colette.yml"))
  if (length(private)) {
    path <- private_config_path(root)
    dir.create(dirname(path), recursive = TRUE)
    yaml::write_yaml(private, path)
  }
  if (git) {
    git(root, "init", "--quiet")
    git(root, "add", ".")
    git(root, "commit", "--quiet", "-m", "Start")
  }
  journal(root)
}

# A bare repository as `origin`, and a second checkout to play somebody else. For colette, it is ada/log on GitHub.
local_remote <- function(journal, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  git(dir, "init", "--quiet", "--bare", "origin.git")
  origin <- file.path(dir, "origin.git")
  git(journal$root, "remote", "add", "origin", origin)
  git(journal$root, "push", "--quiet", "origin", "main")
  git(dir, "clone", "--quiet", origin, "other")
  testthat::local_mocked_bindings(journal_repos = function(...) "ada/log", .package = "colette", .env = env)
  list(origin = origin, other = file.path(dir, "other"))
}

publish <- function(journal, ..., api = fake_github()) publish_journal(journal, ..., api = api)

# The website that GitHub would make, in a copy.
quarto_site <- function(journal, env = parent.frame()) {
  copy <- withr::local_tempdir(.local_envir = env)
  file.copy(setdiff(list.files(journal$root, all.files = TRUE, full.names = TRUE, no.. = TRUE), file.path(journal$root, ".git")), copy, recursive = TRUE)
  processx::run("quarto", c("render", "--output-dir", "_colette"), wd = copy)
  file.path(copy, "_colette")
}

# A model that says what it is told to, and remembers what it was asked.
scripted_ai <- function(...) {
  replies <- list(...)
  seen <- new.env()
  ai <- custom_ai(function(system, prompt, fields) {
    seen$requests <- c(seen$requests, list(list(system = system, prompt = prompt, fields = fields)))
    replies[[length(seen$requests)]]
  }, "scripted")
  ai$seen <- seen
  ai
}
asks <- function(question, needed = NULL) c(list(question = question), if (!is.null(needed)) list(needed = needed))
writes <- function(text) list(text = text, note = "x")

entry <- function(day = "2026-12-10", summary = "Worked on the engine.", extra = character()) {
  paste(c(
    paste("#", period_title(day)), "## summary", summary, "## engine",
    "- Fixed the gears. [ada/engine#1](https://github.com/ada/engine/pull/1)", extra,
    "*Draft by Colette (AI) from public GitHub activity.*"
  ), collapse = "\n\n")
}

# GitHub, from lists.
fake_github <- function(prs = list(), issues = list(), commits = list(), private = character(), closers = list()) {
  calls <- new.env()
  calls$all <- character()
  function(endpoint, ..., q = NULL, page = 1L) {
    calls$all <- c(calls$all, endpoint)
    reply <- function(items) list(total_count = length(items), incomplete_results = FALSE, items = items)
    if (endpoint == "GET /search/commits") return(reply(commits))
    if (endpoint == "GET /search/issues") {
      pr <- grepl("is:pr", q)
      items <- if (pr) prs else issues
      keep <- if (grepl("is:unmerged", q)) function(x) !is.null(x$closed_at) && is.null(x$pull_request$merged_at)
        else if (grepl("is:merged", q)) function(x) !is.null(x$pull_request$merged_at)
        else if (grepl("is:closed", q)) function(x) !is.null(x$closed_at)
        else function(x) TRUE
      return(reply(Filter(keep, items)))
    }
    if (grepl("/events$", endpoint)) {
      number <- sub("^.*/issues/([0-9]+)/events$", "\\1", endpoint)
      return(list(list(event = "closed", actor = list(login = closers[[number]]))))
    }
    list(private = sub("^GET /repos/", "", endpoint) %in% private)
  }
}

gh_item <- function(repo, number, title, created, closed = NULL, merged = NULL, pr = TRUE) {
  item <- list(
    repository_url = paste0("https://api.github.com/repos/", repo), number = number, title = title,
    html_url = sprintf("https://github.com/%s/%s/%d", repo, if (pr) "pull" else "issues", number),
    created_at = created, closed_at = closed %||% merged
  )
  if (pr) item$pull_request <- list(merged_at = merged)
  item
}

gh_commit <- function(repo, message, date, parents = 1L) {
  list(
    repository = list(full_name = repo), html_url = paste0("https://github.com/", repo, "/commit/abc"),
    commit = list(message = message, author = list(date = date)), parents = rep(list(list()), parents)
  )
}

#' Start a journal
#'
#' Creates a directory with a `colette.yml`, a README and the journal's editorial conventions, and makes it a Git
#' repository. Nothing is sent anywhere: create a repository on GitHub and add it as the
#' `origin` remote when you want to publish.
#'
#' Files that exist are left as they are, so it can also be used to add a `colette.yml` to a journal kept by hand.
#'
#' @param path The directory.
#' @param github The author's GitHub login.
#' @param repos The repositories to collect activity from: `"owner/name"`, or `"owner/*"` for
#'   every public repository of an owner.
#' @param name The author's name.
#' @param title The journal's title.
#' @param timezone The calendar that decides what day it is.
#' @param format `"md"` for Markdown or `"qmd"` for Quarto.
#' @param git Whether to run `git init` when it is not a repository yet.
#' @return The [journal()].
#' @examples
#' path <- file.path(tempdir(), "journal")
#' create_journal(path, github = "ada", repos = "ada/engine", name = "Ada", git = FALSE)
#' list.files(path)
#' @export
create_journal <- function(path, github, repos, name = github, title = paste0(name, "'s journal"),
                           timezone = Sys.timezone(), format = c("md", "qmd"), git = TRUE) {
  format <- rlang::arg_match(format)
  config <- list(
    title = title,
    author = list(github = github, name = name),
    timezone = timezone %||% "UTC",
    sources = list(repos = as.list(repos)),
    entries = list(format = format)
  )
  # Read back before anything is written: a mistake is reported, and leaves nothing behind.
  trial <- tempfile(fileext = ".yml")
  on.exit(unlink(trial))
  yaml::write_yaml(config, trial)
  config$author$short_name <- read_shared_config(trial)$author$short_name

  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  keep <- function(file, text) {
    target <- file.path(path, file)
    if (file.exists(target)) {
      cli::cli_inform("{.file {file}} exists already. It is left as it is.")
    } else {
      write_text(target, text)
    }
  }
  fill <- function(file) {
    text <- read_text(system.file("templates", file, package = "colette"))
    for (field in c("title", "format", "name")) {
      value <- switch(field, title = title, format = format, name = config$author$short_name)
      text <- gsub(paste0("{{", field, "}}"), value, text, fixed = TRUE)
    }
    text
  }
  keep("colette.yml", paste0(
    "# The journal's settings, public when the journal is. Private ones go in the file given by\n",
    "# colette::private_config_path(). See vignette(\"journal\", package = \"colette\").\n",
    yaml::as.yaml(config)
  ))
  keep("README.md", fill("README.md"))
  keep("AGENTS.md", fill("AGENTS.md"))
  if (git && !is_git_repo(path)) {
    git(path, "init", "--quiet", "--initial-branch", shared_defaults()$publish$branch)
  }
  journal(path)
}

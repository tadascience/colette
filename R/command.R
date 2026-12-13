# The `colette` command: a small file that starts R, and what it runs. The logic is in run_app().

#' Start colette from the command line
#'
#' `install_command()` writes a command called `colette`, so that the application opens without starting R first:
#'
#' ```sh
#' colette                              # the journal in this directory, or else the ones opened last time
#' colette ~/journal ~/journal-private  # these ones
#' ```
#'
#' Press Ctrl+C in the terminal to stop it.
#'
#' The command uses the R that installed it and the colette package installed there. Update the package, and the
#' command follows. It is a script for `sh`: there is none for Windows yet.
#'
#' @param dir Where to write it: a directory on your `PATH`.
#' @param overwrite Whether to replace a file called `colette` that this function did not write.
#' @return The path of the command, invisibly.
#' @examplesIf .Platform$OS.type != "windows"
#' install_command(tempfile())
#' @export
install_command <- function(dir = "~/.local/bin", overwrite = FALSE) {
  if (.Platform$OS.type == "windows") cli::cli_abort("There is no command for Windows yet. Use {.fn run_app}.")
  dir <- path.expand(dir)
  path <- file.path(dir, "colette")
  mark <- "# Written by colette::install_command()."
  # A link is never ours, and may be broken, which file.exists() does not see.
  linked <- !Sys.readlink(path) %in% c("", NA)
  ours <- !linked && file.exists(path) && mark %in% readLines(path, warn = FALSE)
  if ((linked || file.exists(path)) && !ours && !overwrite) {
    cli::cli_abort(c("{.file {path}} exists already.", i = "Use {.code overwrite = TRUE} to replace it."))
  }
  # write_text() replaces the link, not the file that it leads to.
  write_text(path, paste0(paste(c(
    "#!/bin/sh", mark,
    paste("exec", shQuote(file.path(R.home("bin"), "Rscript")), "-e 'options(rlang_backtrace_on_error = \"none\"); colette:::run_command()' \"$@\"")
  ), collapse = "\n"), "\n"))
  Sys.chmod(path, "755")
  cli::cli_inform(c(v = "Wrote {.file {path}}."))
  on_path <- normalizePath(strsplit(Sys.getenv("PATH"), .Platform$path.sep)[[1]], mustWork = FALSE)
  if (!normalizePath(dir) %in% on_path) cli::cli_inform(c("!" = "{.path {dir}} is not on your {.envvar PATH}."))
  invisible(path)
}

command_help <- "Usage: colette [JOURNAL]...

Opens journals in the browser: those given, or the one in this directory, or
else the ones opened last time. The first one is shown first.

  -h, --help     Show this help
  --version      Show the version"

run_command <- function(args = commandArgs(TRUE), open = run_app) {
  if (any(args %in% c("-h", "--help"))) return(cat(command_help, "\n", sep = ""))
  if ("--version" %in% args) return(cat(format(utils::packageVersion("colette")), "\n", sep = ""))
  unknown <- grep("^-", args, value = TRUE)
  if (length(unknown)) cli::cli_abort(c("There is no option {.code {unknown}}.", i = "See {.code colette --help}."), call = NULL)
  journals <- command_journals(args)
  # Reported here, before they are remembered.
  roots <- vapply(journals, function(path) journal(path)$root, "")
  if (length(args)) write_text(last_journals_path(), jsonlite::toJSON(unname(roots)))
  cli::cli_inform("Press Ctrl+C to stop.")
  open(unname(roots), launch.browser = TRUE)
}

last_journals_path <- function() file.path(colette_dir("data"), "last-journals.json")

command_journals <- function(args) {
  if (length(args)) return(args)
  if (file.exists("colette.yml")) return(".")
  file <- last_journals_path()
  last <- if (file.exists(file)) tryCatch(as.character(jsonlite::fromJSON(read_text(file))), error = function(e) character())
  found <- last[file.exists(file.path(last, "colette.yml"))]
  if (!length(found)) {
    cli::cli_abort(c(
      "Which journal? There is none in this directory, and none was given before.",
      i = "Give its directory once: {.code colette ~/journal}. After that, {.code colette} is enough."
    ), call = NULL)
  }
  found
}

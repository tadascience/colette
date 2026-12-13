#' Open a journal
#'
#' A journal is a directory of Markdown files with a `colette.yml`. The files are
#' the source of truth: everything in this package reads and writes them, and
#' keeps nothing else that could not be rebuilt.
#'
#' @section Layout:
#' - `YYYY/MM/YYYY-MM-DD.md`: a day's entry.
#' - `YYYY/MM/index.md`, `YYYY/Qn/index.md`, `YYYY/index.md`: overviews.
#' - `github-events.csv`, `activity.png`, `github-volume.png`: the activity
#'   of a period and its graphs, which can be regenerated.
#'
#' @param path The journal's directory, holding `colette.yml`.
#' @return An object of class `colette_journal`.
#' @seealso [create_journal()] to start one, [run_app()] to work on it.
#' @export
journal <- function(path = ".") {
  if (inherits(path, "colette_journal")) {
    return(path)
  }
  if (!dir.exists(path)) {
    cli::cli_abort("There is no directory {.path {path}}.")
  }
  root <- normalizePath(path, winslash = "/")
  file <- file.path(root, "colette.yml")
  if (!file.exists(file)) {
    cli::cli_abort(c(
      "{.path {root}} is not a journal: it has no {.file colette.yml}.",
      i = "Use {.fn create_journal} to start one."
    ))
  }
  config <- read_shared_config(file)
  private <- read_private_config(private_config_path(root))
  if (length(private$interview$dispatch_to) && !identical(config$visibility, "private")) {
    cli::cli_abort(c(
      "{.path {root}} is not a private journal: it cannot hold the interviews of others.",
      i = "Set {.field interview.dispatch_to} in the settings of a private one."
    ))
  }
  structure(
    list(
      root = root,
      # Where the journal itself is on GitHub, when it is there.
      repo = tryCatch(github_remote(root, config$publish$remote), error = function(e) NULL),
      config = config,
      private = private,
      data = private_data_path(root)
    ),
    class = "colette_journal"
  )
}

#' @export
print.colette_journal <- function(x, ...) {
  entries <- list_entries(x)
  cli::cli_text("{.strong {x$config$title}}{if (is_private(x)) ' (private)'} at {.path {x$root}}")
  cli::cli_text("{nrow(entries)} entr{?y/ies} by {x$config$author$name}, on the calendar of {x$config$timezone}")
  if (nrow(entries)) cli::cli_text("Latest: {max(entries$date)}")
  invisible(x)
}

journal_today <- function(journal) {
  as.Date(format(Sys.time(), tz = journal$config$timezone, "%Y-%m-%d"))
}

#' List the daily entries of a journal
#'
#' @param journal A [journal()], or its path.
#' @return A data frame with one row per entry, in date order: `date` and `path`,
#'   relative to the journal.
#' @export
list_entries <- function(journal) {
  journal <- journal(journal)
  files <- list.files(
    journal$root,
    pattern = "^[0-9]{4}-[0-9]{2}-[0-9]{2}[.]q?md$", recursive = TRUE
  )
  dates <- as.Date(substr(basename(files), 1, 10), format = "%Y-%m-%d")
  # Only where entries belong: a copy kept elsewhere is not an entry.
  ok <- !is.na(dates) & dirname(files) == format(dates, "%Y/%m")
  found <- data.frame(date = dates[ok], path = files[ok])
  found <- found[order(found$date, found$path), ]
  twice <- unique(found$date[duplicated(found$date)])
  if (length(twice)) {
    cli::cli_abort("{format(twice)} {?has/have} both an {.file .md} and a {.file .qmd} entry. Keep one.")
  }
  rownames(found) <- NULL
  found
}

#' Read and write the pages of a journal
#'
#' A page is named by its period: a day (`"2026-12-11"`), or the overview of a month
#' (`"2026-12"`), a quarter (`"2026-Q4"`) or a year (`"2026"`).
#'
#' `write_page()` never overwrites work it has not seen. Pass the `hash` that `read_page()`
#' returned: if the file has changed since, or exists when it did not, nothing is
#' written and an error of class `colette_changed_on_disk` is raised.
#'
#' @param journal A [journal()], or its path.
#' @param period The page: a date or a string, see above.
#' @param text The whole page, as one string.
#' @param hash The `hash` of the page as it was read: `NULL` for a page that did
#'   not exist.
#' @return `read_page()` returns a list with `period`, `path` (relative to the journal),
#'   `exists`, `text` (`""` for a page that does not exist) and `hash`.
#'   `write_page()` returns the page as it now is, invisibly.
#' @export
read_page <- function(journal, period) {
  journal <- journal(journal)
  path <- page_path(journal, period)
  file <- file.path(journal$root, path)
  found <- file.exists(file)
  text <- if (found) read_text(file) else ""
  list(
    period = parse_period(period)$id,
    path = path,
    exists = found,
    text = text,
    hash = if (found) rlang::hash(text)
  )
}

#' @rdname read_page
#' @export
write_page <- function(journal, period, text, hash = NULL) {
  journal <- journal(journal)
  current <- read_page(journal, period)
  if (!identical(current$hash, hash)) {
    cli::cli_abort(c(
      "{.file {current$path}} changed on disk since it was opened.",
      i = "Nothing was written. Read it again, then apply your changes."
    ), class = "colette_changed_on_disk")
  }
  text <- paste0(sub("\\s+$", "", paste(text, collapse = "\n")), "\n")
  write_text(file.path(journal$root, current$path), text)
  invisible(read_page(journal, period))
}

page_path <- function(journal, period) {
  p <- parse_period(period)
  stem <- file.path(period_folder(period), if (p$kind == "day") p$id else "index")
  candidates <- paste0(stem, c(".md", ".qmd"))
  found <- file.exists(file.path(journal$root, candidates))
  if (all(found)) {
    cli::cli_abort("There is both {.file {candidates[1]}} and {.file {candidates[2]}}. Keep one.")
  }
  if (any(found)) candidates[found] else paste0(stem, ".", journal$config$entries$format)
}

# The text as it is on disk, in UTF-8 whatever the locale.
read_text <- function(file) {
  text <- readBin(file, "raw", file.size(file))
  text <- rawToChar(text)
  Encoding(text) <- "UTF-8"
  gsub("\r\n", "\n", text, fixed = TRUE)
}

# Through a temporary file in the same directory, so that a crash leaves the old
# page or the new one, never half of it.
write_text <- function(file, text) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  temporary <- tempfile(".colette-", dirname(file))
  on.exit(unlink(temporary))
  writeBin(charToRaw(enc2utf8(text)), temporary)
  if (!file.rename(temporary, file)) {
    cli::cli_abort("Could not write {.file {file}}.")
  }
  invisible(file)
}

#' Unsaved text
#'
#' The application keeps a copy of what is being typed outside the journal, so that
#' a crash or a closed window loses nothing.
#' @noRd
unsaved_path <- function(journal, period) data_file(journal, "unsaved", paste0(parse_period(period)$id, ".json"))

keep_unsaved <- function(journal, period, text, hash, drafted = FALSE) {
  write_text(unsaved_path(journal, period), jsonlite::toJSON(
    list(text = text, hash = hash, drafted = drafted, time = format(Sys.time(), "%Y-%m-%d %H:%M")),
    auto_unbox = TRUE, null = "null"
  ))
}

read_unsaved <- function(journal, period) {
  path <- unsaved_path(journal, period)
  if (file.exists(path)) tryCatch(jsonlite::fromJSON(read_text(path)), error = function(e) NULL)
}

forget_unsaved <- function(journal, period) unlink(unsaved_path(journal, period))

# Pages saved with a draft of Colette's in them, until they are committed: that commit credits Colette. An empty file per
# page, because the page may be published another day.
drafted_path <- function(journal, period) data_file(journal, "drafted", parse_period(period)$id)
keep_drafted <- function(journal, period) write_text(drafted_path(journal, period), "")
forget_drafted <- function(journal, periods) for (period in periods) unlink(drafted_path(journal, period))
was_drafted <- function(journal, periods) vapply(periods, function(p) file.exists(drafted_path(journal, p)), logical(1))

# A journal whose website shows ads names their list as `ads.file` in `colette.yml`. Colette chooses one for the page they draft, and
# the choice is written in the same file, under `pages`, when the author keeps the draft. The website reads it from there: the pages
# hold no ads. The rest of the file is the journal's own, and only the line of the page is ever changed.
#
#   ads:
#     - id: engine
#       title: "The engine"
#       text: "What it is, in a sentence."
#   pages:
#     "2026-12-10": engine

# The ads of a journal, as a data frame with `id`, `title` and `text`. NULL when it has none.
read_ads <- function(journal) {
  file <- journal$config$ads$file
  if (is.null(file)) return(NULL)
  path <- file.path(journal$root, file)
  if (!file.exists(path)) cli::cli_abort("{.file {file}}, named as {.field ads.file} in {.file colette.yml}, does not exist.")
  ads <- read_yaml_file(path)$ads
  field <- function(name) vapply(ads, function(ad) if (rlang::is_string(ad[[name]])) ad[[name]] else NA_character_, "")
  found <- data.frame(id = field("id"), title = field("title"), text = field("text"))
  if (!length(ads) || anyNA(found$id) || anyNA(found$title) || !all(grepl("^[A-Za-z0-9_.-]+$", found$id)) || anyDuplicated(found$id)) {
    cli::cli_abort(c(
      "{.file {file}} must have a list of {.field ads}, each with an {.field id} and a {.field title}.",
      i = "An {.field id} is made of letters, digits, {.val -}, {.val _} and {.val .}, and is not used twice."
    ))
  }
  found$text[is.na(found$text)] <- ""
  found
}

# What the model is told about the ads, and the list it chooses from.
ads_rules <- function(ads) {
  if (is.null(ads)) return(NULL)
  c(
    "- The website of the journal shows one ad next to this page. `ad` is the `id` of the one that fits what the page is about best, from the list of ads.",
    "  It is chosen for the page, never for its reader."
  )
}

ads_material <- function(ads) {
  if (is.null(ads)) return(NULL)
  material("The ads", paste(sprintf("- `%s`: %s. %s", ads$id, ads$title, ads$text), collapse = "\n"))
}

#' Choose the ad of a page
#'
#' A journal whose website shows ads names their list as `ads.file` in `colette.yml`: a YAML file with a list of `ads`, each with an
#' `id`, a `title` and a `text`. Colette chooses one when drafting a page, see [draft_page()], and the application keeps it when the
#' draft is saved. The choice goes in the same file, under `pages`, as `"2026-12-10": engine`: the page itself holds no ad, and the
#' website reads it from there.
#'
#' Only that line of the file changes: its comments and the rest stay as they are.
#'
#' @param journal A [journal()], or its path.
#' @param period A day or a month.
#' @param ad The `id` of an ad of the list.
#' @return The path of the file, relative to the journal, invisibly.
#' @export
choose_ad <- function(journal, period, ad) {
  journal <- journal(journal)
  ads <- read_ads(journal)
  if (is.null(ads)) cli::cli_abort("The journal has no ads: {.field ads.file} is not set in {.file colette.yml}.")
  if (!rlang::is_string(ad) || !ad %in% ads$id) {
    cli::cli_abort("{.val {ad}} is not an ad of {.file {journal$config$ads$file}}. Known: {.val {ads$id}}.")
  }
  file <- journal$config$ads$file
  path <- file.path(journal$root, file)
  key <- parse_period(period)$id
  text <- set_page_ad(read_text(path), key, ad)
  # The file is the journal's own, written by hand: nothing is written that does not read back as this choice.
  read <- tryCatch(yaml::yaml.load(text, eval.expr = FALSE), error = function(e) NULL)
  if (!identical(read$pages[[key]], ad) || !identical(read$ads, read_yaml_file(path)$ads)) {
    cli::cli_abort(c("{.file {file}} cannot be changed without changing more than its line for {key}.", i = "Add {.code pages:} at the end of the file, without indentation."))
  }
  write_text(path, text)
  invisible(file)
}

# The text of the file with the line of `key` under `pages` set to `ad`, added at the end of that list when there is none.
set_page_ad <- function(text, key, ad) {
  lines <- strsplit(sub("\n$", "", text), "\n")[[1]]
  line <- sprintf("  \"%s\": %s", key, ad)
  at <- which(grepl("^pages:\\s*(#.*)?$", lines))
  if (!length(at)) return(paste0(paste(c(sub("\\s+$", "", paste(lines, collapse = "\n")), "", "pages:", line), collapse = "\n"), "\n"))
  last <- at[1]
  while (last < length(lines) && grepl("^(\\s+\\S|\\s*$)", lines[last + 1])) last <- last + 1L
  while (last > at[1] && !nzchar(trimws(lines[last]))) last <- last - 1L
  block <- seq_len(last)[seq_len(last) > at[1]]
  same <- block[grepl(sprintf("^\\s+[\"']?%s[\"']?\\s*:", regex_escape(key)), lines[block])]
  lines <- if (length(same)) replace(lines, same[1], line) else append(lines, line, after = last)
  paste0(paste(lines, collapse = "\n"), "\n")
}

# The ad of a draft, between the moment it is put in the editor and the moment the page is saved. Outside the journal: a draft is
# never written to it by itself.
pending_ad_path <- function(journal, period) data_file(journal, "ads", parse_period(period)$id)
keep_pending_ad <- function(journal, period, ad) {
  if (is.null(ad)) unlink(pending_ad_path(journal, period)) else write_text(pending_ad_path(journal, period), ad)
}
take_pending_ad <- function(journal, period) {
  path <- pending_ad_path(journal, period)
  if (!file.exists(path)) return(NULL)
  ad <- trimws(read_text(path))
  choose_ad(journal, period, ad)
  unlink(path)
  invisible(ad)
}

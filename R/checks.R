# What can be checked about a page without a model. The author is free to ignore a warning about
# their own text; an AI draft with a problem is not offered for use.

paragraphs <- function(text) {
  blocks <- trimws(strsplit(text, "\n[ \t]*\n")[[1]])
  blocks[nzchar(blocks)]
}

squash <- function(text) trimws(gsub("\\s+", " ", text))

is_quote <- function(blocks) startsWith(blocks, ">")

# Paragraphs in the first person are the author's own words, and so are quotations. In a journal that Colette writes
# in the first person, `drafted` has the paragraphs that they wrote: those are nobody's own words until the author changes them.
authors_words <- function(text, drafted = character()) {
  blocks <- paragraphs(text)
  prose <- !grepl("^([>#|*<-]|!\\[)", blocks)
  first_person <- grepl("\\b(I|I['\u2019](m|ve|ll|d)|my|me|mine|myself)\\b", blocks, perl = TRUE)
  blocks[is_quote(blocks) | (prose & first_person & !squash(blocks) %in% drafted)]
}

# What Colette wrote as "I" in the drafts of a page, kept with the private data. A paragraph that is not there, because it was
# changed or because the draft was made on another computer, is the author's: in doubt, it is protected.
drafted_words_path <- function(journal, period) data_file(journal, "drafted-words", paste0(parse_period(period)$id, ".json"))

drafted_words <- function(journal, period, text) {
  path <- drafted_words_path(journal, period)
  # The author edited the page, and nobody revised it since: all of it is theirs.
  line <- status_line(text) %||% ""
  edited <- grepl("dited by", line) && !grepl("since revised by", line)
  if (!in_first_person(journal) || edited || !file.exists(path)) return(character())
  tryCatch(as.character(jsonlite::fromJSON(read_text(path))), error = function(e) character())
}

keep_drafted_words <- function(journal, period, text, current) {
  p <- parse_period(period)
  before <- drafted_words(journal, period, current)
  new <- setdiff(squash(authors_words(text)), squash(authors_words(current, before)))
  # The words of an interview are the author's, wherever Colette puts them.
  said <- squash(unlist(lapply(passages_between(journal, p$first, p$last)$answer, paragraphs)))
  new <- setdiff(new, said)
  write_text(drafted_words_path(journal, period), jsonlite::toJSON(union(before, new)))
}

status_line <- function(text) {
  lines <- trimws(strsplit(text, "\n")[[1]])
  lines <- lines[nzchar(lines)]
  last <- if (length(lines)) lines[length(lines)] else ""
  if (grepl("^[*](Draft by|Drafted by|Edited by) .*[*]$", last)) last
}

replace_status_line <- function(text, line) {
  old <- status_line(text)
  text <- sub("\\s+$", "", text)
  if (!is.null(old)) text <- sub("\\s+$", "", substr(text, 1, nchar(text) - nchar(old)))
  paste0(text, "\n\n", line, "\n")
}

author_link <- function(journal) {
  author <- journal$config$author
  sprintf("[%s](https://github.com/%s)", author$short_name, author$github)
}

# Who drafted the page, according to its status line. NULL when it does not say.
drafted_by <- function(line) {
  found <- regmatches(line, regexec("^[*]Draft by (.*?)( from .*)?[.]?[*]$", line, perl = TRUE))[[1]]
  if (length(found)) return(found[2])
  found <- regmatches(line, regexec("^[*]Drafted by (.*?);", line, perl = TRUE))[[1]]
  if (length(found)) found[2]
}

#' Say who wrote a page
#'
#' Pages end with a status line that says who drafted them and whether a person
#' edited them:
#'
#' - `*Draft by Colette (AI) from public GitHub activity.*`
#' - `*Drafted by Colette (AI); edited by [Ada](https://github.com/ada).*`
#' - `*Drafted by Colette (AI); edited by [Ada](https://github.com/ada); since revised by Colette (AI).*`
#'
#' `mark_edited()` says that the author edited the page, and has reviewed any later revision.
#' Call it only when they say so. `mark_drafted()` says that an agent wrote or changed it, and
#' never removes the author's name.
#'
#' @param journal A [journal()], or its path.
#' @param text The page.
#' @param sources What a new draft was written from. By default, GitHub activity.
#' @param agent Who drafted it. By default, `editorial.agent` in `colette.yml`.
#' @return The page with its new status line.
#' @export
mark_edited <- function(journal, text) {
  journal <- journal(journal)
  drafter <- drafted_by(status_line(text) %||% "")
  line <- if (is.null(drafter)) {
    sprintf("*Edited by %s.*", author_link(journal))
  } else {
    sprintf("*Drafted by %s; edited by %s.*", drafter, author_link(journal))
  }
  replace_status_line(text, line)
}

#' @rdname mark_edited
#' @export
mark_drafted <- function(journal, text, sources = NULL, agent = NULL) {
  journal <- journal(journal)
  agent <- agent %||% agent_name(journal)
  sources <- sources %||% activity_source(journal)
  old <- status_line(text)
  line <- if (is.null(old)) {
    sprintf("*Draft by %s from %s.*", agent, sources)
  } else if (!grepl("dited by", old)) {
    drafter <- drafted_by(old)
    if (grepl(agent, drafter, fixed = TRUE)) old else sub(drafter, paste(drafter, "and", agent), old, fixed = TRUE)
  } else if (grepl("since revised by", old)) {
    revisers <- sub("^.*since revised by (.*?)[.]?[*]$", "\\1", old, perl = TRUE)
    if (grepl(agent, revisers, fixed = TRUE)) old else sub("[.]?[*]$", paste0(" and ", agent, ".*"), old)
  } else {
    sub("[.]?[*]$", paste0("; since revised by ", agent, ".*"), old)
  }
  replace_status_line(text, line)
}

#' Check a page
#'
#' Looks for what can go wrong without judging the writing: the title, the status line,
#' references that GitHub would not link, and patterns that must never be published
#' (`privacy.forbidden` in the private configuration).
#'
#' With `old`, the page as it was, it also checks that the author's own words are still there:
#' paragraphs in the first person and quotations. Where Colette writes as "I" (`editorial.voice: first` in `colette.yml`),
#' the paragraphs that they drafted and the author left as they were do not count.
#'
#' @param journal A [journal()], or its path.
#' @param period The page's period.
#' @param text The page.
#' @param old The page before a change made by an agent, if there was one.
#' @return A data frame with one row per problem: `problem`, and `blocking`, `TRUE` when the page must not be
#'   published as it is.
#' @export
check_page <- function(journal, period, text, old = NULL) {
  journal <- journal(journal)
  problems <- character()
  blocking <- logical()
  add <- function(problem, block = FALSE) {
    problems <<- c(problems, problem)
    blocking <<- c(blocking, rep(block, length(problem)))
  }
  for (found in find_forbidden(journal, text)) add(found, TRUE)
  if (any(grepl("^(<{7}|={7}|>{7})( |$)", strsplit(text, "\n")[[1]]))) {
    add("There are conflict markers from Git in the page.", TRUE)
  }
  title <- paste("#", period_title(period))
  first <- grep("^# ", strsplit(text, "\n")[[1]], value = TRUE)
  if (parse_period(period)$kind == "day" && !identical(first[1], title)) {
    add(sprintf("The title should be \u201c%s\u201d.", title))
  }
  if (journal$config$editorial$status_line && is.null(status_line(text))) {
    add("The page does not end with a status line saying who wrote it.")
  }
  # GitHub links owner/repo#12 in an issue, not in a file.
  bare <- gsub("\\[[^]]*\\]\\([^)]*\\)", "", text)
  bare <- gsub("`[^`]*`|https?://\\S+", "", bare)
  references <- regmatches(bare, gregexpr("(?<![\\w/])[\\w.-]+/[\\w.-]+#[0-9]+", bare, perl = TRUE))[[1]]
  for (reference in unique(references)) add(sprintf("%s is not a link.", reference))
  if (!is.null(old)) {
    now <- squash(gsub("(^|\n)>[ \t]?", "\\1", text))
    for (words in authors_words(old, drafted_words(journal, period, old))) {
      kept <- squash(gsub("(^|\n)>[ \t]?", "\\1", words))
      if (!grepl(kept, now, fixed = TRUE)) {
        add(sprintf("The author\u2019s own words were changed or removed: \u201c%s\u201d", shorten(kept)), TRUE)
      }
    }
    before <- status_line(old) %||% ""
    after <- status_line(text) %||% ""
    if (grepl("dited by", before) && !grepl("dited by", after)) {
      add("The status line no longer says that a person edited the page.", TRUE)
    }
    if (!grepl("dited by", before) && grepl("dited by", after)) {
      add("The status line says that a person edited the page, and nobody said so.", TRUE)
    }
  }
  data.frame(problem = problems, blocking = blocking)
}

shorten <- function(text, n = 80L) ifelse(nchar(text) > n, paste0(substr(text, 1, n - 1L), "\u2026"), text)

# Says which pattern matched and where, not the matched text: the message may end up in a log.
find_forbidden <- function(journal, text) {
  lines <- strsplit(text, "\n")[[1]]
  unlist(lapply(journal$private$privacy$forbidden, function(pattern) {
    at <- which(grepl(pattern, lines, perl = TRUE))
    if (length(at)) sprintf("Line %d matches the forbidden pattern \u201c%s\u201d.", at[1], pattern)
  }))
}

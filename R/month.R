# What a month is written from: its entries and the counts in the activity files. Gathered here, without a model.

#' Gather what happened in a month
#'
#' Puts together what the review of a month is written from. Nothing is collected from GitHub and no AI is involved: it reads the
#' journal's entries and activity files.
#'
#' @param journal A [journal()], or its path.
#' @param month A month (`"2026-12"`).
#' @return A list:
#'   - `days`: a row per day with an entry or activity. `date`, `path` (relative to the journal), `exists`, whether it has an entry,
#'     `status` (`"draft"`, `"edited"`, `"revised"` since it was edited, or `NA`), `summary` (one line), `events` and `commits`.
#'   - `repos`: `repo`, `days` with activity, `events` and `commits`, the busiest first.
#'   - `counts`: the number of pull requests opened and merged, and issues opened and closed.
#'   - `checked`: the first and last day that the activity files cover, or `NULL`.
#' @seealso [scaffold_month()] to start the page from it, [draft_page()] to ask Colette for a draft.
#' @export
gather_month <- function(journal, month) {
  journal <- journal(journal)
  p <- parse_period(month)
  if (p$kind != "month") cli::cli_abort("{.val {p$id}} is not a month. For a day, use {.fn collect_activity}.")
  files <- activity_files(p$first)
  within <- function(path) {
    rows <- read_counts(journal, path)
    if (is.null(rows)) return(NULL)
    rows$date <- as.Date(paste0(p$year, "-01-01")) + rows$day - 1
    rows[rows$date >= p$first & rows$date <= p$last, ]
  }
  daily <- within(files$year)
  by_repo <- within(files$repos) %||%
    data.frame(repo = character(), events = integer(), commits = integer(), date = as.Date(character()))
  by_repo$repo <- canonical_repo(journal, by_repo$repo)
  by_repo <- by_repo[not_the_journal(journal, by_repo$repo), ]

  entries <- list_entries(journal)
  entries <- entries[entries$date >= p$first & entries$date <= p$last, ]
  active <- by_repo$date[by_repo$events > 0 | by_repo$commits > 0]
  dates <- sort(unique(c(entries$date, active)))
  tally <- function(values) vapply(seq_along(dates), function(i) as.integer(sum(values[by_repo$date == dates[i]])), 1L)
  days <- data.frame(
    date = format(dates), path = vapply(format(dates), page_path, "", journal = journal, USE.NAMES = FALSE),
    exists = dates %in% entries$date, events = tally(by_repo$events), commits = tally(by_repo$commits)
  )
  own <- read_page(journal, p$id)$text
  texts <- lapply(seq_len(nrow(days)), function(i) if (days$exists[i]) read_text(file.path(journal$root, days$path[i])))
  days$status <- vapply(texts, page_status, "")
  days$summary <- vapply(seq_along(texts), function(i) {
    if (is.null(texts[[i]])) return("")
    line_about(own, basename(days$path[i])) %||% first_sentence(texts[[i]], journal$config$entries$summary_heading)
  }, "")

  repos <- unique(by_repo$repo)
  per_repo <- function(values) vapply(repos, function(r) as.integer(sum(values[by_repo$repo == r])), 1L, USE.NAMES = FALSE)
  repos <- data.frame(
    repo = repos,
    days = vapply(repos, function(r) length(unique(by_repo$date[by_repo$repo == r])), 1L, USE.NAMES = FALSE),
    events = per_repo(by_repo$events), commits = per_repo(by_repo$commits)
  )
  repos <- repos[order(-repos$events, -repos$commits, repos$repo), ]
  rownames(repos) <- NULL

  list(
    month = p$id, days = days, repos = repos,
    counts = stats::setNames(vapply(counted_types, function(type) as.integer(sum(daily[[type]])), 1L), counted_types),
    checked = if (!is.null(daily) && nrow(daily)) range(daily$date)
  )
}

page_status <- function(text) {
  line <- if (!is.null(text)) status_line(text)
  if (is.null(line)) return(NA_character_)
  if (grepl("since revised by", line)) "revised" else if (grepl("dited by", line)) "edited" else "draft"
}

# What the page of a month already says about a day, in its list.
line_about <- function(text, link) {
  # An item may go on over several lines.
  items <- strsplit(gsub("\n[ \t]+(?=[^ \t\n*-])", " ", text, perl = TRUE), "\n")[[1]]
  item <- grep(paste0("](", link, ")"), items[grepl("^[-*] \\[", items)], fixed = TRUE, value = TRUE)
  if (!length(item)) return(NULL)
  said <- sub("^[^)]*\\)[^\u2014]*\u2014\\s*", "", item[1])
  if (!identical(said, item[1]) && nzchar(said)) said
}

# The first sentence of a section, or of the page, as plain text.
first_sentence <- function(text, heading = NULL, n = 100L) {
  blocks <- paragraphs(gsub("(^|\n)(#+ [^\n]*)(?=\n|$)", "\\1\n\\2\n", drop_status_line(text), perl = TRUE))
  at <- if (!is.null(heading)) which(tolower(blocks) == tolower(paste("##", heading)))
  if (length(at)) blocks <- blocks[-seq_len(at[1])]
  prose <- blocks[!grepl("^([>#|<]|!\\[|\\*Draft)", blocks)]
  if (!length(prose)) return("")
  plain <- squash(sub("^[-*] ", "", strsplit(prose[1], "\n[-*] ")[[1]][1]))
  plain <- gsub("\\[([^]]*)\\]\\([^)]*\\)", "\\1", plain)
  shorten(regmatches(plain, regexpr("^.*?([.!?](?=\\s|$)|$)", plain, perl = TRUE)), n)
}

days_heading <- "Daily summaries"

# The line of a day in the list of its month: a link, whether somebody edited the entry, and what it was about.
day_lines <- function(days) {
  mark <- c(edited = " \u270e", revised = " \u270e*")[days$status]
  mark[is.na(mark)] <- ""
  sprintf("- [%s](%s)%s \u2014 %s", substr(days$date, 9, 10), basename(days$path), mark, days$summary)
}

#' Start the review of a month
#'
#' Writes a plain first version, without AI: the counts of the month, its graph when there is one, and a linked line for each entry. The
#' review itself goes at the top, and is left to write.
#'
#' @inheritParams gather_month
#' @param gathered What [gather_month()] returned.
#' @return The page, as one string. Nothing is written.
#' @export
scaffold_month <- function(journal, month, gathered = gather_month(journal, month)) {
  journal <- journal(journal)
  p <- parse_period(month)
  counts <- gathered$counts
  line <- and_list(c(
    count_phrase(counts[["pr_opened"]], "pull request opened", "pull requests opened"),
    count_phrase(counts[["pr_merged"]], "pull request merged", "pull requests merged"),
    count_phrase(counts[["issue_opened"]], "issue opened", "issues opened"),
    count_phrase(counts[["issue_closed"]], "issue closed", "issues closed")
  ))
  days <- gathered$days[gathered$days$exists, ]
  text <- paste(c(
    paste("#", period_title(p$id)),
    "## Activity",
    if (nzchar(line)) paste0(line, "."),
    if (file.exists(file.path(journal$root, graph_file(p$id)))) sprintf("![%s](%s)", graph_alt(p$id), basename(graph_file(p$id))),
    if (nrow(days)) c(
      paste("##", days_heading),
      if (any(days$status %in% c("edited", "revised"))) sprintf(
        "\u270e: edited by %s. \u270e*: since revised by an agent.", journal$config$author$short_name
      ),
      paste(day_lines(days), collapse = "\n")
    )
  ), collapse = "\n\n")
  if (journal$config$editorial$status_line) text <- mark_drafted(journal, text, "the journal", agent = "a script")
  text
}

graph_alt <- function(month) paste("Repositories with journal entries in", period_title(month))

# Adds to the page of a month the line of each entry that it has no link to yet. The lines that it has stay as they are.
complete_days <- function(journal, month, text) {
  days <- gather_month(journal, month)$days
  days <- days[days$exists, ]
  linked <- function(lines, path) grepl(paste0("](", basename(path), ")"), lines, fixed = TRUE)
  missing <- days[!vapply(days$path, function(path) any(linked(strsplit(text, "\n")[[1]], path)), logical(1)), ]
  if (!nrow(missing)) return(text)
  if (nrow(missing) == nrow(days)) {
    line <- status_line(text)
    list <- paste0("## ", days_heading, "\n\n", paste(day_lines(days), collapse = "\n"))
    return(paste0(paste(c(sub("\\s+$", "", drop_status_line(text)), list, line), collapse = "\n\n"), "\n"))
  }
  lines <- strsplit(text, "\n")[[1]]
  for (i in seq_len(nrow(missing))) {
    item <- function(days) unlist(lapply(days$path, function(path) which(grepl("^[-*] ", lines) & linked(lines, path))))
    before <- item(days[days$date < missing$date[i], ])
    if (length(before)) {
      # An item may go on over several lines.
      at <- max(before)
      while (at < length(lines) && grepl("^[ \t]+\\S", lines[at + 1L])) at <- at + 1L
    } else {
      after <- item(days[days$date > missing$date[i], ])
      # Linked from the prose only: there is no list to complete.
      if (!length(after)) next
      at <- min(after) - 1L
    }
    lines <- append(lines, day_lines(missing[i, ]), at)
  }
  paste0(paste(lines, collapse = "\n"), "\n")
}

# ---- what a model is given ----

month_material <- function(journal, p) {
  gathered <- gather_month(journal, p$id)
  written <- gathered$days$path[gathered$days$exists]
  if (!length(written)) cli::cli_abort("{period_title(p$id)} has no entry to write a review from.")
  entries <- vapply(written, function(path) paste0("File: ", path, "\n\n", read_text(file.path(journal$root, path))), "")
  c(
    material("Activity of the month", month_markdown(gathered)),
    material("The entries of the month", paste(entries, collapse = "\n\n---\n\n"))
  )
}

month_markdown <- function(gathered) {
  if (is.null(gathered$checked)) return("(not collected)")
  counts <- gathered$counts
  repos <- gathered$repos
  paste(c(
    sprintf("GitHub was checked from %s to %s.", gathered$checked[1], gathered$checked[2]), "",
    sprintf(
      "Pull requests: %d opened, %d merged. Issues: %d opened, %d closed by the author.",
      counts[["pr_opened"]], counts[["pr_merged"]], counts[["issue_opened"]], counts[["issue_closed"]]
    ), "",
    "| Repository | days with activity | events | commits |", "| --- | ---: | ---: | ---: |",
    sprintf("| %s | %d | %d | %d |", repos$repo, repos$days, repos$events, repos$commits)
  ), collapse = "\n")
}

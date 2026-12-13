# What a month, a quarter or a year is written from: the pages below it, the counts in the activity files, and what
# the author said and cleared. Gathering is done here, without a model.

# The pages an overview is built on: days for a month, months for a quarter or a year.
periods_below <- function(p, until) {
  last <- min(p$last, until)
  if (last < p$first) return(character())
  if (p$kind == "month") format(seq(p$first, last, by = "day")) else format(seq(p$first, last, by = "month"), "%Y-%m")
}

# From the page of `p` to a page below it.
link_below <- function(journal, p, below) {
  path <- page_path(journal, below)
  switch(p$kind,
    month = basename(path),
    quarter = file.path("..", basename(dirname(path)), basename(path)),
    year = file.path(basename(dirname(path)), basename(path))
  )
}

#' Gather what happened in a month, a quarter or a year
#'
#' Puts together what an overview is written from. Nothing is collected from GitHub and no AI is involved: it reads the
#' journal's pages and activity files, and the interview answers marked public.
#'
#' @param journal A [journal()], or its path.
#' @param period A month (`"2026-12"`), a quarter (`"2026-Q4"`) or a year (`"2026"`).
#' @return A list:
#'   - `pages`: a row per page below, days for a month and months otherwise. `period`, `path`, `exists`,
#'     `status` (`"draft"`, `"edited"`, `"revised"` since it was edited, or `NA`), `summary` (one line), `entries`,
#'     `events` and `commits`. Days without an entry or activity are left out.
#'   - `repos`: `repo`, `days` with activity, `events` and `commits`, the busiest first.
#'   - `counts`: the number of pull requests opened and merged, and issues opened and closed.
#'   - `checked`: the first and last day that the activity files cover, or `NULL`.
#'   - `passages`: the interview answers marked public: `date`, `question` and `answer`.
#' @seealso [scaffold_overview()] to start the page from it, [draft_page()] to ask Colette for a draft.
#' @export
gather_period <- function(journal, period) {
  journal <- journal(journal)
  p <- parse_period(period)
  if (p$kind == "day") cli::cli_abort("Choose a month, a quarter or a year. For a day, use {.fn collect_activity}.")
  files <- activity_files(p$first)
  start <- as.Date(paste0(p$year, "-01-01"))
  within <- function(path) {
    rows <- read_counts(journal, path)
    if (is.null(rows)) return(NULL)
    rows$date <- start + rows$day - 1
    rows[rows$date >= p$first & rows$date <= p$last, ]
  }
  daily <- within(files$year)
  by_repo <- within(files$repos) %||%
    data.frame(repo = character(), events = integer(), commits = integer(), date = as.Date(character()))
  by_repo$repo <- canonical_repo(journal, by_repo$repo)

  entries <- list_entries(journal)
  entries <- entries[entries$date >= p$first & entries$date <= p$last, ]
  # An entry dated later than today is odd, not a reason to hide it.
  below <- periods_below(p, max(journal_today(journal), entries$date))
  key <- function(dates) format(dates, if (p$kind == "month") "%Y-%m-%d" else "%Y-%m")
  tally <- function(values, dates) vapply(below, function(b) as.integer(sum(values[key(dates) == b])), 1L, USE.NAMES = FALSE)
  pages <- data.frame(
    period = below,
    path = vapply(below, page_path, "", journal = journal, USE.NAMES = FALSE),
    entries = tally(rep(1L, nrow(entries)), entries$date),
    events = tally(by_repo$events, by_repo$date),
    commits = tally(by_repo$commits, by_repo$date)
  )
  pages$exists <- file.exists(file.path(journal$root, pages$path))
  pages <- pages[pages$exists | pages$entries > 0 | pages$events > 0 | pages$commits > 0, ]
  rownames(pages) <- NULL
  own <- read_page(journal, p$id)$text
  texts <- lapply(seq_len(nrow(pages)), function(i) if (pages$exists[i]) read_text(file.path(journal$root, pages$path[i])))
  pages$status <- vapply(texts, page_status, "")
  pages$summary <- vapply(seq_along(texts), function(i) {
    if (is.null(texts[[i]])) return("")
    line_about(own, link_below(journal, p, pages$period[i])) %||%
      first_sentence(texts[[i]], if (p$kind == "month") journal$config$entries$summary_heading)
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
    period = p$id, pages = pages, repos = repos,
    counts = stats::setNames(vapply(counted_types, function(type) as.integer(sum(daily[[type]])), 1L), counted_types),
    checked = if (!is.null(daily) && nrow(daily)) range(daily$date),
    passages = passages_between(journal, p$first, p$last)
  )
}

page_status <- function(text) {
  line <- if (!is.null(text)) status_line(text)
  if (is.null(line)) return(NA_character_)
  if (grepl("since revised by", line)) "revised" else if (grepl("dited by", line)) "edited" else "draft"
}

# What an overview already says about a page below it, in its list of summaries.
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

#' Start an overview from what was gathered
#'
#' Writes a plain first version of the overview of a month, a quarter or a year, without AI: its counts, its graphs
#' when they have been drawn, and a linked line for each page below. The story is left to write.
#'
#' @inheritParams gather_period
#' @param gathered What [gather_period()] returned.
#' @return The overview, as one string. Nothing is written.
#' @export
scaffold_overview <- function(journal, period, gathered = gather_period(journal, period)) {
  journal <- journal(journal)
  p <- parse_period(period)
  counts <- gathered$counts
  line <- and_list(c(
    count_phrase(counts[["pr_opened"]], "pull request opened", "pull requests opened"),
    count_phrase(counts[["pr_merged"]], "pull request merged", "pull requests merged"),
    count_phrase(counts[["issue_opened"]], "issue opened", "issues opened"),
    count_phrase(counts[["issue_closed"]], "issue closed", "issues closed")
  ))
  graphs <- graph_files(p$id)
  drawn <- all(file.exists(file.path(journal$root, graphs)))
  pages <- gathered$pages[gathered$pages$exists, ]
  label <- if (p$kind == "month") substr(pages$period, 9, 10) else month.name[as.integer(substr(pages$period, 6, 7))]
  mark <- c(edited = " \u270e", revised = " \u270e*")[pages$status]
  mark[is.na(mark)] <- ""
  links <- vapply(pages$period, link_below, "", journal = journal, p = p)
  lines <- sprintf("- [%s](%s)%s \u2014 %s", label, links, mark, pages$summary)
  text <- paste(c(
    paste("#", period_title(p$id)),
    "## Activity",
    if (nzchar(line)) paste0(line, "."),
    if (drawn) sprintf("![%s](%s)", graph_alt(p$id), basename(graphs)),
    if (nrow(pages)) c(
      if (p$kind == "month") "## Daily summaries" else "## Monthly summaries",
      if (any(nzchar(mark))) sprintf(
        "\u270e: edited by %s. \u270e*: since revised by an agent.", journal$config$author$short_name
      ),
      paste(lines, collapse = "\n")
    )
  ), collapse = "\n\n")
  if (journal$config$editorial$status_line) text <- mark_drafted(journal, text, "the journal", agent = "a script")
  text
}

graph_alt <- function(period) c(
  paste("Repositories with journal entries in", period_title(period)),
  paste("Number of issue and pull request events in", period_title(period))
)

# ---- what a model is given ----

# The pages to read in full. A quarter or a year is told from its months; a month without an overview, from its days.
# The last entry is always there, for what is still open.
overview_sources <- function(journal, p) {
  entries <- list_entries(journal)
  entries <- entries[entries$date >= p$first & entries$date <= p$last, ]
  if (!nrow(entries)) return(character())
  if (p$kind == "month") return(entries$path)
  months <- split(entries$path, month_of(entries$date))
  paths <- unlist(lapply(names(months), function(month) {
    page <- read_page(journal, month)
    if (nzchar(trimws(page$text))) page$path else months[[month]]
  }))
  unique(c(paths, entries$path[nrow(entries)]))
}

overview_material <- function(journal, p) {
  sources <- overview_sources(journal, p)
  if (!length(sources)) cli::cli_abort("{period_title(p$id)} has no entry to write an overview from.")
  gathered <- gather_period(journal, p$id)
  passages <- gathered$passages
  pages <- vapply(sources, function(path) paste0("File: ", path, "\n\n", read_text(file.path(journal$root, path))), "")
  c(
    material("Activity of the period", gathered_markdown(gathered)),
    material("Interview passages that may be quoted", if (nrow(passages)) {
      paste0(passages$date, "\nQuestion: ", passages$question, "\nAnswer: ", passages$answer, collapse = "\n\n")
    } else "(none)"),
    material("The pages of the period", paste(pages, collapse = "\n\n---\n\n")),
    material("A skeleton, with the graphs and the links to the pages", drop_status_line(scaffold_overview(journal, p$id, gathered)))
  )
}

gathered_markdown <- function(gathered) {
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

# The pages that an overview should link to and does not.
unlinked_pages <- function(journal, p, text) {
  pages <- gather_period(journal, p$id)$pages
  pages <- pages$period[pages$exists]
  links <- vapply(pages, link_below, "", journal = journal, p = p)
  pages[!vapply(links, function(link) grepl(paste0("](", link, ")"), text, fixed = TRUE), logical(1))]
}

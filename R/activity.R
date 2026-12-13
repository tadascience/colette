event_types <- c(
  "pr_opened", "pr_merged", "pr_closed", "issue_opened", "issue_closed",
  "issue_closed_by_other", "commit"
)
# What the activity files and graphs count.
counted_types <- c("pr_opened", "pr_merged", "issue_opened", "issue_closed")

new_activity <- function(day = character(), time = character(), repo = character(), type = character(),
                         number = integer(), title = character(), url = character(), actor = character()) {
  data.frame(
    day = day, time = time, repo = repo, type = type, number = as.integer(number),
    title = title, url = url, actor = actor
  )
}

# Writing the journal is not part of what it tells: its own repository is left out everywhere.
not_the_journal <- function(journal, repo) {
  if (is.null(journal$repo)) return(rep(TRUE, length(repo)))
  tolower(canonical_repo(journal, repo)) != tolower(canonical_repo(journal, journal$repo))
}

covers_repo <- function(sources, repo) {
  tolower(repo) %in% tolower(sources) | paste0(tolower(dirname(repo)), "/*") %in% tolower(sources)
}

#' Collect an author's GitHub activity
#'
#' Lists what the journal's author opened, merged and closed, and their commits, on
#' their own calendar. No AI is involved: it is a fixed set of searches.
#'
#' Only the repositories in `sources.repos` of `colette.yml` are kept. Which of them depends on the journal's own repository, as
#' GitHub describes it at that moment, see [journal_visibility()]:
#' - a public journal keeps the public ones only, even if `owner/*` matches a private one that the user can see;
#' - a private journal keeps the private ones too;
#' - a journal that is not on GitHub is treated as a public one.
#'
#' It is an error when GitHub does not say, for the journal or for one of the repositories. Nothing is collected then.
#'
#' The journal's own repository is left out: writing the journal is not part of the activity that it tells.
#'
#' An issue closed by someone else is listed as `issue_closed_by_other`, and is
#' not counted as the author's. Merge commits are left out.
#'
#' @param journal A [journal()], or its path.
#' @param from,to The first and last day, as dates or `"YYYY-MM-DD"`.
#' @param api A function called like [gh::gh()].
#' @param progress A function called as the work goes on, with how much is done, from 0 to 1, and a short text.
#' @return A data frame with one row per event: `day`, `time` (`"HH:MM"`), `repo`,
#'   `type`, `number` (`NA` for a commit), `title`, `url` and `actor`.
#' @export
collect_activity <- function(journal, from = NULL, to = from, api = gh::gh, progress = function(done, text) NULL) {
  journal <- journal(journal)
  config <- journal$config
  from <- as.Date(from %||% journal_today(journal))
  to <- as.Date(to %||% from)
  if (from > to) cli::cli_abort("{.arg from} must not be after {.arg to}.")
  # Here, so that nothing made from the activity has to ask: a private repository never gets past this function in a public journal.
  private_too <- identical(journal_visibility(journal, api), "private")
  author <- config$author$github
  window <- search_range(from, to, config$timezone)
  # Six searches. What each one finds may need more requests, which are told too.
  at <- 0
  step <- function(text) {
    progress(at / 6, text)
    at <<- at + 1
  }
  visibility <- new.env()
  kept <- function(repo) {
    if (!covers_repo(config$sources$repos, repo) || !not_the_journal(journal, repo)) return(FALSE)
    if (private_too) return(TRUE)
    if (is.null(visibility[[repo]])) {
      progress((at - 1) / 6, "Checking which repositories are public")
      visibility[[repo]] <- !is_private_repo(repo, api)
    }
    visibility[[repo]]
  }
  local <- function(time, format) format(time, format, tz = config$timezone)

  items <- function(query, type, when, text) {
    step(text)
    found <- search_github("issues", paste0("author:", author, " ", query, ":", window), api)
    rows <- lapply(found, function(item) {
      repo <- sub("^https://api[.]github[.]com/repos/", "", item$repository_url)
      if (!kept(repo)) return(NULL)
      time <- parse_github_time(when(item))
      new_activity(
        local(time, "%Y-%m-%d"), local(time, "%H:%M"), repo, type, item$number,
        item$title, item$html_url, author
      )
    })
    do.call(rbind, c(list(new_activity()), rows))
  }
  closed <- items("is:issue is:closed closed", "issue_closed", function(x) x$closed_at, "Issues closed")
  if (nrow(closed)) {
    closed$actor <- vapply(seq_len(nrow(closed)), function(i) {
      progress((at - 1 + i / (nrow(closed) + 1)) / 6, sprintf("Who closed issue %d of %d", i, nrow(closed)))
      closed_by(closed$repo[i], closed$number[i], api)
    }, "")
    closed$type <- ifelse(tolower(closed$actor) %in% tolower(author), "issue_closed", "issue_closed_by_other")
  }
  step("Commits")
  commits <- lapply(
    search_github("commits", paste0("author:", author, " author-date:", window), api),
    function(commit) {
      repo <- commit$repository$full_name
      if (length(commit$parents) > 1L || !kept(repo)) return(NULL)
      time <- parse_commit_time(commit$commit$author$date)
      new_activity(
        local(time, "%Y-%m-%d"), local(time, "%H:%M"), repo, "commit", NA_integer_,
        strsplit(paste0(commit$commit$message, "\n"), "\n")[[1]][1], commit$html_url, author
      )
    }
  )
  activity <- do.call(rbind, c(
    list(
      items("is:pr created", "pr_opened", function(x) x$created_at, "Pull requests opened"),
      items("is:pr is:merged merged", "pr_merged", function(x) x$pull_request$merged_at, "Pull requests merged"),
      items("is:pr is:closed is:unmerged closed", "pr_closed", function(x) x$closed_at, "Pull requests closed"),
      items("is:issue created", "issue_opened", function(x) x$created_at, "Issues opened"),
      closed
    ),
    commits
  ))
  activity <- activity[order(activity$day, activity$repo, match(activity$type, event_types), activity$time), ]
  rownames(activity) <- NULL
  structure(activity, private_too = private_too)
}

# Collecting takes a while, and the journal may have become public meanwhile. GitHub is asked again, and what was read as for a private one is
# dropped if so, before anything is written.
check_still_private <- function(journal, activity, api) {
  if (isTRUE(attr(activity, "private_too")) && !identical(journal_visibility(journal, api), "private")) {
    cli::cli_abort("The journal is not private any more: what was being collected for it is dropped. Collect again.")
  }
}

# How many events of each type, per day and repository.
count_by_repo <- function(activity) {
  keys <- unique(activity[c("day", "repo")])
  keys <- keys[order(keys$day, keys$repo), ]
  for (type in event_types) {
    keys[[type]] <- vapply(seq_len(nrow(keys)), function(i) {
      sum(activity$day == keys$day[i] & activity$repo == keys$repo[i] & activity$type == type)
    }, integer(1))
  }
  rownames(keys) <- NULL
  keys
}

count_totals <- function(activity) {
  stats::setNames(vapply(event_types, function(type) sum(activity$type == type), integer(1)), event_types)
}

# The collected activity of a day is kept outside the journal: the journal holds the
# counts, and the list can be collected again.
# What was collected for a private journal is kept apart: it may name private repositories, and a journal treated as public does not see it.
activity_file <- function(journal, date, private = reads_private(journal)) {
  data_file(journal, if (private) "activity-private" else "activity-public", paste0(format(as.Date(date)), ".json"))
}

read_activity <- function(journal, date) {
  path <- activity_file(journal, date)
  if (!file.exists(path)) return(NULL)
  rows <- jsonlite::fromJSON(read_text(path))
  if (!length(rows)) return(new_activity())
  rows <- rows[not_the_journal(journal, rows$repo), ]
  do.call(new_activity, as.list(rows[names(new_activity())]))
}

# When a day was last collected here, on the journal's calendar. NULL when it was not, or on another computer.
collected_at <- function(journal, date) {
  path <- activity_file(journal, date)
  if (file.exists(path)) as.POSIXlt(file.mtime(path), tz = journal$config$timezone)
}

# Why the activity of a period may be incomplete, in a sentence, or NULL when it is up to date. Everything that happened
# in a day is known only once it is over: a day collected before its end may have had more. Today is never over while it is
# written about, at the end of the day: what was collected in the last two hours is good enough.
activity_gap <- function(journal, period, now = Sys.time()) {
  p <- parse_period(period)
  today <- journal_today(journal)
  wanted <- min(p$last, today)
  if (p$first > today) return(NULL)
  if (p$kind == "day") {
    last <- if (!is.null(collected_at(journal, p$first))) p$first
  } else {
    covered <- as.Date(paste0(p$year, "-01-01")) + read_counts(journal, activity_files(p$first)$year)$day - 1
    # The files start later: they are not extended backwards.
    if (length(covered) && min(covered) > p$last) return(NULL)
    last <- if (length(covered) && max(covered) >= p$first) min(max(covered), p$last)
  }
  if (is.null(last)) return("The activity has not been collected from GitHub yet.")
  if (last < wanted) return(sprintf("The activity stops at %s.", period_title(last)))
  at <- collected_at(journal, wanted)
  if (is.null(at) || as.Date(format(at, "%Y-%m-%d")) > wanted) return(NULL)
  if (wanted == today && difftime(now, at, units = "hours") < 2) return(NULL)
  sprintf(
    "The activity of %s was collected at %s, before the day was over.",
    if (wanted == today) "today" else period_title(wanted), format(at, "%H:%M")
  )
}

keep_activity <- function(journal, activity, from, to) {
  for (day in format(seq(as.Date(from), as.Date(to), by = "day"))) {
    write_text(
      # Where it belongs by how it was collected, whatever was found of the journal since.
      activity_file(journal, day, private = attr(activity, "private_too") %||% reads_private(journal)),
      jsonlite::toJSON(activity[activity$day == day, ], na = "null", pretty = TRUE)
    )
  }
}

#' Update a journal's activity files
#'
#' Collects the activity of a day and writes its counts to the journal:
#'
#' - `YYYY/MM/github-events.csv` and `YYYY/github-events.csv`: one row per day, numbered from the
#'   start of the month or of the year, with `pr_opened`, `pr_merged`, `issue_opened` and
#'   `issue_closed`;
#' - `YYYY/github-events-by-repo.csv`: `day`, `repo`, `events` (the sum of those four) and
#'   `commits`.
#'
#' A row says that the day was checked, so a day is never filled in with zeros without
#' looking: when the files stop before `date`, the days in between are collected too, and the last day they
#' have, which may not have been over when it was collected. Days
#' before the first row of a file are not covered, and stay so.
#'
#' @inheritParams collect_activity
#' @param date The day.
#' @return The activity of `date`, as [collect_activity()] returns it, invisibly. The paths
#'   written are in its `files` attribute.
#' @export
refresh_activity <- function(journal, date = NULL, api = gh::gh, progress = function(done, text) NULL) {
  journal <- journal(journal)
  date <- as.Date(date %||% journal_today(journal))
  if (date > journal_today(journal)) {
    cli::cli_abort("{date} is in the future.")
  }
  files <- activity_files(date)
  month_start <- as.Date(format(date, "%Y-%m-01"))
  year_start <- as.Date(format(date, "%Y-01-01"))
  yearly <- read_counts(journal, files$year)
  monthly <- read_counts(journal, files$month)
  from <- min(
    if (is.null(monthly) && !is.null(yearly) && nrow(yearly)) {
      # The month was passed over: start its file where the year's allows.
      min(date, max(month_start, year_start + min(yearly$day) - 1))
    } else {
      first_missing(monthly, month_start, date)
    },
    first_missing(yearly, year_start, date)
  )
  activity <- collect_activity(journal, from, date, api, progress)
  # Everything is collected before anything is written.
  check_still_private(journal, activity, api)
  days <- seq(from, date, by = "day")
  counts <- data.frame(date = days)
  for (type in counted_types) {
    counts[[type]] <- vapply(format(days), function(d) sum(activity$day == d & activity$type == type), integer(1))
  }
  in_month <- counts[counts$date >= month_start, ]
  write_counts(journal, files$month, merge_days(read_counts(journal, files$month), in_month, month_start))
  write_counts(journal, files$year, merge_days(read_counts(journal, files$year), counts, year_start))

  by_repo <- count_by_repo(activity)
  by_repo <- data.frame(
    day = as.integer(as.Date(by_repo$day) - year_start) + 1L,
    repo = by_repo$repo,
    events = as.integer(rowSums(by_repo[counted_types])),
    commits = by_repo$commit
  )
  by_repo <- by_repo[by_repo$events > 0 | by_repo$commits > 0, ]
  old <- read_counts(journal, files$repos)
  if (!is.null(old)) {
    by_repo <- rbind(old[!old$day %in% (as.integer(days - year_start) + 1L), names(by_repo)], by_repo)
  }
  write_counts(journal, files$repos, by_repo[order(by_repo$day, by_repo$repo), ])
  keep_activity(journal, activity, from, date)
  today <- activity[activity$day == format(date), ]
  rownames(today) <- NULL
  invisible(structure(today, files = unlist(files, use.names = FALSE)))
}

# What is done when a page is looked at, without being asked. A month is completed up to today. For a day, it completes the files of the journal where they stop, as
# refresh_activity() does. A day that they already passed is kept in the private data only: looking at the past does not
# change what the journal says of it.
look_up <- function(journal, period, api = gh::gh, progress = function(done, text) NULL) {
  p <- parse_period(period)
  if (p$kind == "month") return(invisible(refresh_activity(journal, min(p$last, journal_today(journal)), api, progress)))
  date <- p$first
  files <- activity_files(date)
  last <- function(path, start) {
    counts <- read_counts(journal, path)
    if (!is.null(counts) && nrow(counts)) as.Date(start) + max(counts$day) - 1
  }
  ends <- c(last(files$year, format(date, "%Y-01-01")), last(files$month, format(date, "%Y-%m-01")))
  if (!length(ends) || all(ends <= date)) return(invisible(refresh_activity(journal, date, api, progress)))
  activity <- collect_activity(journal, date, date, api, progress)
  check_still_private(journal, activity, api)
  keep_activity(journal, activity, date, date)
  invisible(activity)
}

activity_files <- function(date) {
  year <- format(as.Date(date), "%Y")
  list(
    month = file.path(year, format(as.Date(date), "%m"), "github-events.csv"),
    year = file.path(year, "github-events.csv"),
    repos = file.path(year, "github-events-by-repo.csv")
  )
}

read_counts <- function(journal, path) {
  file <- file.path(journal$root, path)
  if (file.exists(file)) utils::read.csv(file)
}

write_counts <- function(journal, path, counts) {
  lines <- utils::capture.output(utils::write.csv(counts, row.names = FALSE, quote = FALSE))
  write_text(file.path(journal$root, path), paste0(paste(lines, collapse = "\n"), "\n"))
}

# The first day to collect so that a file has no hole up to `date`.
first_missing <- function(counts, start, date) {
  if (is.null(counts) || !nrow(counts)) return(date)
  covered <- start + counts$day - 1
  if (date < min(covered)) {
    cli::cli_abort("The activity files start on {min(covered)}, after {date}.")
  }
  # The last row may have been written before its day was over: collect that day again.
  min(max(covered), date)
}

merge_days <- function(old, new, start) {
  new <- data.frame(day = as.integer(new$date - start) + 1L, new[counted_types])
  merged <- rbind(if (!is.null(old)) old[!old$day %in% new$day, names(new)], new)
  merged[order(merged$day), ]
}

# What a page says that it was written from.
activity_source <- function(journal) if (is_private(journal)) "GitHub activity" else "public GitHub activity"

# The activity as Markdown: what a model is given, and what the author can read.
# Without the hours: somebody's hours are theirs to show.
activity_markdown <- function(journal, activity, date) {
  labels <- c(
    pr_opened = "Pull requests opened", pr_merged = "Pull requests merged",
    pr_closed = "Pull requests closed without merging", issue_opened = "Issues opened",
    issue_closed = "Issues closed by the author",
    issue_closed_by_other = "Issues closed by someone else (not counted)",
    commit = "Commits (without merge commits)"
  )
  counts <- count_by_repo(activity)
  table <- c(
    "| Repository | PRs opened | merged | closed unmerged | issues opened | closed by the author | commits |",
    "| --- | ---: | ---: | ---: | ---: | ---: | ---: |",
    sprintf(
      "| %s | %d | %d | %d | %d | %d | %d |", counts$repo, counts$pr_opened, counts$pr_merged,
      counts$pr_closed, counts$issue_opened, counts$issue_closed, counts$commit
    )
  )
  lists <- unlist(lapply(names(labels), function(type) {
    rows <- activity[activity$type == type, ]
    items <- if (!nrow(rows)) {
      "(none)"
    } else if (type == "commit") {
      sprintf("- %s [%s](%s)", rows$repo, rows$title, rows$url)
    } else {
      by <- if (type == "issue_closed_by_other") sprintf(" (closed by @%s)", rows$actor) else ""
      sprintf("- [%s#%d](%s) %s%s", rows$repo, rows$number, rows$url, rows$title, by)
    }
    c(paste("##", labels[[type]]), "", items, "")
  }))
  paste(c(
    paste("# Activity of", format(as.Date(date))), "",
    sprintf("@%s on GitHub, on the calendar of %s.", journal$config$author$github, journal$config$timezone), "",
    "## By repository", "", table, "", lists
  ), collapse = "\n")
}

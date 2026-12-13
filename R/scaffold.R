count_phrase <- function(n, one, many = paste0(one, "s")) if (n > 0) paste(n, if (n == 1) one else many)

and_list <- function(x) {
  if (length(x) < 2L) return(paste(x, collapse = ""))
  paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
}

item_link <- function(rows) sprintf("[%s#%d](%s)", rows$repo, rows$number, rows$url)

#' Start an entry from the activity of a day
#'
#' Writes a plain first version of an entry, without AI: a section per repository with its
#' counts and links, and what was opened that day and not closed. It is a list
#' to edit, not a summary: the summary section is left empty.
#'
#' When the activity was not collected, only the title and the sections to fill in are written.
#'
#' @param journal A [journal()], or its path.
#' @param date The day.
#' @param activity What [collect_activity()] returned for that day. By default, what was collected before, if anything.
#' @return The entry, as one string. Nothing is written.
#' @export
scaffold_entry <- function(journal, date, activity = read_activity(journal(journal), date)) {
  journal <- journal(journal)
  config <- journal$config
  if (is.null(activity)) {
    # Nobody wrote anything yet, and it is not known what is open: no status line, and no claim.
    return(paste0(paste(
      c(paste("#", period_title(date)), paste("##", c(config$entries$summary_heading, config$entries$open_heading))),
      collapse = "\n\n"
    ), "\n"))
  }
  activity <- activity[activity$day == format(as.Date(date)), ]
  counts <- count_by_repo(activity)
  total <- rowSums(counts[event_types])
  counts <- counts[order(-total, counts$repo), ]
  names <- basename(counts$repo)
  # Two repositories with the same name need their owner in the heading.
  twice <- names %in% names[duplicated(names)]
  names[twice] <- counts$repo[twice]

  sections <- vapply(seq_len(nrow(counts)), function(i) {
    n <- counts[i, ]
    rows <- activity[activity$repo == n$repo, ]
    line <- and_list(c(
      count_phrase(n$pr_opened, "pull request opened", "pull requests opened"),
      count_phrase(n$pr_merged, "pull request merged", "pull requests merged"),
      count_phrase(n$issue_opened, "issue opened", "issues opened"),
      # As "I", there is nobody else to name: what others closed is said below.
      if (in_first_person(journal)) count_phrase(n$issue_closed, "issue closed", "issues closed")
      else count_phrase(n$issue_closed, paste("issue closed by", config$author$short_name), paste("issues closed by", config$author$short_name))
    ))
    items <- rows[rows$type != "commit", ]
    bullets <- vapply(split(items, factor(items$url, unique(items$url))), function(item) {
      did <- c(
        pr_opened = "opened", pr_merged = "merged", pr_closed = "closed without merging",
        issue_opened = "opened", issue_closed = "closed",
        issue_closed_by_other = paste0("closed by @", item$actor[item$type == "issue_closed_by_other"][1])
      )[item$type]
      sprintf("- %s (%s). %s", escape_markdown(item$title[1]), and_list(did), item_link(item[1, ]))
    }, "")
    commits <- rows[rows$type == "commit", ]
    # Commits usually belong to a pull request that is listed: name them only when there is none.
    if (!nrow(items)) bullets <- sprintf("- %s. [Commit](%s)", escape_markdown(commits$title), commits$url)
    paste(c(paste("##", names[i]), "", if (nzchar(line)) c(paste0(line, "."), ""), bullets), collapse = "\n")
  }, "")

  closed <- activity$url[activity$type %in% c("pr_merged", "pr_closed", "issue_closed", "issue_closed_by_other")]
  open <- activity[activity$type %in% c("pr_opened", "issue_opened") & !activity$url %in% closed, ]
  open <- if (nrow(open)) sprintf("- %s. %s", escape_markdown(open$title), item_link(open)) else "Nothing opened that day was left open."

  text <- paste(c(
    paste("#", period_title(date)),
    paste("##", config$entries$summary_heading),
    sections,
    paste0("## ", config$entries$open_heading, "\n\n", paste(open, collapse = "\n"))
  ), collapse = "\n\n")
  if (config$editorial$status_line) {
    text <- mark_drafted(journal, text, agent = "a script")
  }
  text
}

# Titles are written by anybody who opens an issue: show them, do not let them be markup.
escape_markdown <- function(text) gsub("([\\\\`*_\\[\\]<>])", "\\\\\\1", text, perl = TRUE)

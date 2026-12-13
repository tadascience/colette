# How work went within a day: which repositories, when. It is drawn from the collected activity, not from the entry.
#
# It shows somebody's hours, so it stays in the application: nothing writes it to the journal.

#' Draw how a day went
#'
#' Draws a row per repository, in the order they were started, and a dot for each half hour with activity, from midnight to midnight: pull
#' requests, issues and commits. Ribbons join dots at most an hour apart. It shows when things reached GitHub, which is
#' not how long anybody worked.
#'
#' @param journal A [journal()], or its path.
#' @param date The day. Its activity must have been collected, see [refresh_activity()].
#' @return A ggplot. It is an error of class `colette_no_activity` when there is nothing to draw.
#' @seealso [plot_activity()] for a month.
#' @export
plot_day <- function(journal, date) {
  journal <- journal(journal)
  date <- as.Date(date)
  day <- day_timeline(journal, date)
  if (is.null(day)) {
    no_activity(c("There is no activity to draw for {date}.", i = "Collect it first with {.fn refresh_activity}."))
  }
  draw_timeline(journal, day)
}

draw_timeline <- function(journal, day) {
  dots <- day$dots
  rows <- seq_along(day$repos)
  limits <- c(0.55, length(rows) + 0.45)
  # The whole day, so that one day compares with another.
  hours <- c(0, 24)
  colours <- day$colours
  # Without workstreams, everything would be "Other", in grey.
  named <- any(dots$workstream != "Other")
  if (!named) colours["Other"] <- journal$config$graphs$line
  owners <- rev(dirname(day$repos))
  largest <- max(dots$events)

  ggplot2::ggplot() +
    ggplot2::annotate(
      "rect", xmin = hours[1], xmax = hours[2], ymin = limits[1], ymax = limits[2], fill = journal$config$graphs$bands[2]
    ) +
    ggplot2::annotate("segment", x = hours[1], xend = hours[2], y = rows, yend = rows, colour = "#A5BACB", linewidth = 0.23) +
    ggplot2::geom_vline(xintercept = seq(hours[1], hours[2]), colour = "white", linewidth = 0.4) +
    ggplot2::geom_vline(xintercept = 12, colour = "#8298AD", linewidth = 0.45) +
    ggplot2::geom_segment(
      data = day$runs[day$runs$end > day$runs$start, ],
      ggplot2::aes(x = .data$start + 0.25, xend = .data$end + 0.25, y = .data$row, yend = .data$row, colour = .data$workstream),
      linewidth = 5.5, alpha = 0.3, lineend = "round"
    ) +
    ggplot2::geom_point(
      data = dots, ggplot2::aes(.data$slot + 0.25, .data$row, fill = .data$workstream, size = .data$events),
      shape = 21, colour = "white", stroke = 0.45
    ) +
    # The same sizes every day, unless a day is out of the ordinary.
    ggplot2::scale_size(
      name = "Events in half an hour", range = c(2, 6.5), limits = c(1, max(10, largest)), breaks = c(1, 5, 10)
    ) +
    ggplot2::scale_colour_manual(values = colours, guide = "none") +
    ggplot2::scale_fill_manual(name = NULL, values = colours) +
    ggplot2::guides(
      fill = if (named) ggplot2::guide_legend(override.aes = list(size = 3.2), order = 1) else "none",
      size = ggplot2::guide_legend(override.aes = list(fill = "#727A84"), order = 2)
    ) +
    ggplot2::scale_x_continuous(
      breaks = seq(0, 24, by = 2), labels = sprintf("%02d:00", seq(0, 24, by = 2)),
      limits = hours, expand = ggplot2::expansion(0), position = "top"
    ) +
    ggplot2::scale_y_continuous(
      breaks = rows, limits = limits, expand = ggplot2::expansion(0),
      labels = sprintf('<span style="color: #727A84;">%s/</span>**%s**', owners, rev(basename(day$repos)))
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(), axis.title = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(colour = "#172A3C"),
      axis.text.x = ggplot2::element_text(face = "bold", size = 9),
      axis.text.y.left = ggtext::element_markdown(hjust = 0, margin = ggplot2::margin(r = 8)),
      legend.position = "bottom", legend.title = ggplot2::element_text(size = 10),
      plot.margin = ggplot2::margin(6, 24, 6, 8),
      plot.caption = ggplot2::element_text(hjust = 0.5, colour = "#727A84", size = 10, margin = ggplot2::margin(t = 8))
    ) +
    ggplot2::labs(caption = "When pull requests, issues and commits reached GitHub. Repositories in the order they were started.")
}

# A temporary image of the day.
#
# `compact` is for next to a question: wide and low, without its legend, so that it stays readable when it is small.
draw_day <- function(journal, date, compact = FALSE) {
  day <- day_timeline(journal, date)
  plot <- draw_timeline(journal, day)
  file <- tempfile(fileext = ".png")
  height <- 1.5 + length(day$repos) * 0.32
  if (compact) {
    plot <- plot + ggplot2::labs(caption = NULL) + ggplot2::theme(legend.position = "none", plot.margin = ggplot2::margin(2, 24, 2, 8))
    height <- 0.4 + length(day$repos) * 0.23
  }
  ggplot2::ggsave(file, plot, width = if (compact) 14 else 12.7, height = height, dpi = 170, bg = "white")
  file
}

# The dots of a day, per repository and half hour, and the runs they make. NULL when nothing is known or happened.
day_timeline <- function(journal, date) {
  activity <- read_activity(journal, date)
  # What somebody else closed says nothing about the author's day.
  activity <- activity[activity$type != "issue_closed_by_other", ]
  if (is.null(activity) || !nrow(activity)) return(NULL)
  activity$repo <- canonical_repo(journal, activity$repo)
  colours <- workstream_colours(journal)
  time <- as.integer(substr(activity$time, 1, 2)) + as.integer(substr(activity$time, 4, 5)) / 60
  repo <- activity$repo
  repos <- names(sort(tapply(time, repo, min)))
  dots <- stats::aggregate(events ~ slot + repo, data.frame(slot = floor(time * 2) / 2, repo = repo, events = 1L), sum)
  dots$row <- length(repos) + 1L - match(dots$repo, repos)
  dots$workstream <- workstream_of(journal, dots$repo)
  dots <- dots[order(-dots$row, dots$slot), ]
  n <- nrow(dots)
  starts <- c(TRUE, dots$row[-1] != dots$row[-n] | diff(dots$slot) > 1)
  runs <- do.call(rbind, lapply(split(dots, cumsum(starts)), function(r) data.frame(
    repo = r$repo[1], row = r$row[1], workstream = r$workstream[1], start = min(r$slot), end = max(r$slot), events = sum(r$events)
  )))
  list(dots = dots, runs = runs, repos = repos, colours = colours, activity = activity)
}

# The day in one sentence, under its graph.
day_totals <- function(day) {
  n <- function(type, one, many = paste0(one, "s")) {
    n <- sum(day$activity$type == type)
    if (n) paste(n, if (n == 1) one else many)
  }
  did <- c(
    n("pr_opened", "PR opened", "PRs opened"), n("pr_merged", "PR merged", "PRs merged"),
    n("pr_closed", "PR closed unmerged", "PRs closed unmerged"), n("issue_opened", "issue opened", "issues opened"),
    n("issue_closed", "issue closed", "issues closed"), n("commit", "commit")
  )
  where <- length(day$repos)
  paste0(and_list(did), ", in ", where, if (where == 1) " repository." else " repositories.")
}

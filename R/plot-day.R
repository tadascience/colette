# How work went within a day: which repositories, when. It is drawn from the collected activity, not from the entry.
#
# It shows somebody's hours. So it stays in the application, and reaches the journal only when the author adds it to a
# page: a page shows it when it has a line for its image, and `keep_day_graph()` makes the file follow the line.

#' Draw how a day went
#'
#' `plot_day()` draws a row per repository, in the order they were started, and a dot for each half hour with activity: pull
#' requests, issues and commits. Ribbons join dots at most an hour apart. It shows when things reached GitHub, which is
#' not how long anybody worked.
#'
#' `write_day_graph()` saves it next to the day's entry, as `YYYY-MM-DD-activity.png`. It makes the hours of the day's activity
#' public when the journal is. [publish_journal()] leaves the file out unless the entry shows it.
#'
#' @param journal A [journal()], or its path.
#' @param date The day. Its activity must have been collected, see [refresh_activity()].
#' @return `plot_day()` returns a ggplot. `write_day_graph()` returns the path written, relative to the journal,
#'   invisibly. Both raise an error of class `colette_no_activity` when there is nothing to draw.
#' @seealso [plot_activity()] for a month or longer.
#' @export
plot_day <- function(journal, date) {
  journal <- journal(journal)
  date <- as.Date(date)
  day <- day_timeline(journal, date)
  if (is.null(day)) {
    no_activity(c("There is no activity to draw for {date}.", i = "Collect it first with {.fn refresh_activity}."))
  }
  dots <- day$dots
  rows <- seq_along(day$repos)
  limits <- c(0.55, length(rows) + 0.45)
  hours <- day_hours(dots$slot)
  colours <- workstream_colours(journal)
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
    ggplot2::geom_vline(xintercept = intersect(12, seq(hours[1], hours[2])), colour = "#8298AD", linewidth = 0.45) +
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
      breaks = seq(hours[1], hours[2]), labels = sprintf("%02d:00", seq(hours[1], hours[2])),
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

#' @rdname plot_day
#' @export
write_day_graph <- function(journal, date) {
  journal <- journal(journal)
  path <- day_graph_file(date)
  file <- file.path(journal$root, path)
  temporary <- draw_day(journal, date)
  on.exit(unlink(temporary))
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  if (!file.copy(temporary, file, overwrite = TRUE)) cli::cli_abort("Could not write {.file {file}}.")
  invisible(path)
}

# A temporary image of the day.
draw_day <- function(journal, date) {
  plot <- plot_day(journal, date)
  file <- tempfile(fileext = ".png")
  height <- 1.5 + length(day_timeline(journal, date)$repos) * 0.32
  ggplot2::ggsave(file, plot, width = 12.7, height = height, dpi = 170, bg = "white")
  file
}

# The dots of a day, per repository and half hour, and the runs they make. NULL when nothing is known or happened.
day_timeline <- function(journal, date) {
  activity <- read_activity(journal, date)
  # What somebody else closed says nothing about the author's day.
  activity <- activity[activity$type != "issue_closed_by_other", ]
  if (is.null(activity) || !nrow(activity)) return(NULL)
  time <- as.integer(substr(activity$time, 1, 2)) + as.integer(substr(activity$time, 4, 5)) / 60
  repo <- canonical_repo(journal, activity$repo)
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
  list(dots = dots, runs = runs, repos = repos)
}

# The hours to show: those with activity, and eight at least, so that a short day does not look like a long one.
day_hours <- function(slots, least = 8) {
  from <- floor(min(slots))
  to <- floor(max(slots)) + 1
  missing <- max(0, least - (to - from))
  from <- max(0, from - missing %/% 2)
  to <- min(24, max(to, from + least))
  c(min(from, to - min(least, to)), to)
}

# The same, for Colette to read before an interview.
timeline_markdown <- function(journal, date) {
  day <- day_timeline(journal, date)
  if (is.null(day)) return("(not known)")
  clock <- function(hour) sprintf("%02d:%02d", as.integer(hour), as.integer((hour %% 1) * 60))
  runs <- day$runs
  spans <- sprintf("%s to %s (%d)", clock(runs$start), clock(runs$end + 0.5), runs$events)
  paste(vapply(day$repos, function(repo) {
    paste0("- ", repo, ": ", paste(spans[runs$repo == repo], collapse = ", "))
  }, ""), collapse = "\n")
}

# ---- the graph in a page ----

day_graph_file <- function(date) file.path(format(as.Date(date), "%Y/%m"), paste0(format(as.Date(date)), "-activity.png"))

shows_day_graph <- function(text, date) grepl(paste0("](", basename(day_graph_file(date)), ")"), text, fixed = TRUE)

# After the summary, or at the end: the author can move it.
add_day_graph <- function(text, date) {
  if (shows_day_graph(text, date)) return(text)
  image <- sprintf("![Activity during %s, by repository and hour](%s)", period_title(date), basename(day_graph_file(date)))
  line <- status_line(text)
  lines <- strsplit(sub("\\s+$", "", drop_status_line(text)), "\n")[[1]]
  fence <- cumsum(grepl("^\\s*(```|~~~)", lines)) %% 2 == 1
  sections <- which(!fence & grepl("^## ", lines))
  at <- if (length(sections) > 1) sections[2] - 1L else length(lines)
  before <- sub("\\s+$", "", paste(lines[seq_len(at)], collapse = "\n"))
  after <- paste(lines[seq_along(lines) > at], collapse = "\n")
  paste0(paste(c(before, image, if (nzchar(after)) after, line), collapse = "\n\n"), "\n")
}

remove_day_graph <- function(text, date) {
  lines <- strsplit(text, "\n")[[1]]
  image <- startsWith(trimws(lines), "![") & shows_day_graph(lines, date)
  gsub("\n{3,}", "\n\n", paste0(paste(lines[!image], collapse = "\n"), "\n"))
}

# Makes the image follow the saved page: drawn when the page shows it, deleted when it does not.
keep_day_graph <- function(journal, date) {
  file <- file.path(journal$root, day_graph_file(date))
  if (!shows_day_graph(read_page(journal, date)$text, date)) {
    unlink(file)
  } else if (!is.null(day_timeline(journal, date))) {
    write_day_graph(journal, date)
  }
  # Otherwise the activity was collected on another computer: the image stays as it is.
}

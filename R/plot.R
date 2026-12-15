# The graphs of a month and of a day, drawn with rhythm: which repositories were worked on, and when.
#
# They are made from the collected activity, not from what the entries say.

#' Draw the activity of a month or of a day
#'
#' `plot_activity()` draws a month: a row per repository, and a dot for each day with activity. `plot_day()` draws a day from
#' 06:00 to 22:00, or from the whole hours around the first and last half hours with activity when they are outside that, with a dot for each
#' half hour. Ribbons join the dots, and are darker where there was more. They show when things
#' reached GitHub, which is not how long anybody worked.
#'
#' A month is drawn from the activity files of the journal, so it can be drawn on any computer. It counts pull requests opened and merged, issues
#' opened and closed, and commits. A day needs the activity that was collected on this computer, see [refresh_activity()].
#'
#' `write_activity_graph()` saves a month as `activity.png` in its directory. [publish_journal()] does it for the months that changed.
#'
#' The graph of a day shows somebody's hours. It stays in the application, unless `colette.yml` has `graphs: {days: true}`: then
#' [publish_journal()] also saves it next to each entry that it publishes, as `2026-12-11.png`, and the website shows it.
#'
#' @param journal A [journal()], or its path.
#' @param month A month (`"2026-12"`).
#' @param date A day.
#' @return `plot_activity()` and `plot_day()` return a ggplot. `write_activity_graph()` returns the path written, relative to the journal,
#'   invisibly. It is an error of class `colette_no_activity` when there is nothing to draw.
#' @export
plot_activity <- function(journal, month) {
  journal <- journal(journal)
  draw_rhythm(journal, month_rhythm(journal, month))
}

#' @rdname plot_activity
#' @export
plot_day <- function(journal, date) {
  journal <- journal(journal)
  rhythm <- day_rhythm(journal, date)
  plot <- draw_rhythm(journal, rhythm)
  # Zoomed in by the coordinates rather than by the scale: the background of rhythm is drawn by its own coordinates, and the
  # scale's axis drops the hours that are out of view.
  # A copy, as ggplot2 makes when it adds coordinates: a ggproto object made from rhythm's would call itself when drawn.
  coordinates <- rlang::env_clone(plot$coordinates)
  class(coordinates) <- class(plot$coordinates)
  coordinates$limits <- list(x = 2 * day_hours(rhythm) + 0.5, y = NULL)
  plot$coordinates <- coordinates
  plot
}

# The hours a day is drawn between: most days, from 06:00 to 22:00, and wider when there was activity outside them.
day_hours <- function(rhythm, usual = c(6, 22)) {
  # The half hour at position `at` starts at (at - 1) / 2 hours.
  at <- rhythm$dots$at
  if (!length(at)) return(usual)
  c(min(usual[1], floor((min(at) - 1) / 2)), max(usual[2], ceiling(max(at) / 2)))
}

#' @rdname plot_activity
#' @export
write_activity_graph <- function(journal, month) {
  journal <- journal(journal)
  save_graph(journal, plot_activity(journal, month), graph_file(month))
}

graph_file <- function(period) {
  name <- if (parse_period(period)$kind == "day") paste0(format(as.Date(period)), ".png") else "activity.png"
  file.path(period_folder(period), name)
}

save_graph <- function(journal, plot, path) {
  # Drawn elsewhere first, so that a graph that fails leaves the one that was there.
  temporary <- graph_image(plot)
  on.exit(unlink(temporary))
  file <- file.path(journal$root, path)
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  if (!file.copy(temporary, file, overwrite = TRUE)) cli::cli_abort("Could not write {.file {file}}.")
  invisible(path)
}

graph_image <- function(plot) rhythm::save_rhythm(plot, tempfile(fileext = ".png"))

# Draws again the graphs that changed files belong to. Returns the files written, and why others could not be.
redraw_graphs <- function(journal, paths) {
  months <- unique(gsub("/", "-", substr(grep("^[0-9]{4}/[0-9]{2}/", paths, value = TRUE), 1, 7)))
  files <- problems <- character()
  draw <- function(expr) tryCatch(files <<- c(files, expr), error = function(e) problems <<- union(problems, error_text(e)))
  for (month in months) draw(write_activity_graph(journal, month))
  if (journal$config$graphs$days) {
    pages <- paths[file.exists(file.path(journal$root, paths))]
    for (day in grep("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", unlist(lapply(pages, path_period)), value = TRUE)) {
      # Collected on another computer, or a day without activity: what is there stays.
      if (nrow(day_activity(journal, day))) draw(save_graph(journal, plot_day(journal, day), graph_file(day)))
    }
  }
  list(files = files, problems = problems)
}

no_activity <- function(message) {
  cli::cli_abort(message, class = "colette_no_activity", call = NULL, .envir = parent.frame())
}

# The name a repository has now.
canonical_repo <- function(journal, repo) {
  renamed <- journal$config$sources$renamed
  if (!length(renamed)) return(repo)
  ifelse(repo %in% names(renamed), unname(renamed[repo]), repo)
}

month_rhythm <- function(journal, month) {
  p <- parse_period(month)
  if (p$kind != "month") cli::cli_abort("This graph is for a month. For a day, use {.fn plot_day}.")
  path <- activity_files(p$first)$month
  known <- max(check_counts(read_counts(journal, path), path)$day)
  by_repo <- read_counts(journal, activity_files(p$first)$repos)
  activity <- data.frame(
    time = as.Date(sprintf("%s-01-01", p$year)) + by_repo$day - 1, activity = canonical_repo(journal, by_repo$repo),
    count = by_repo$events + by_repo$commits
  )
  known_until <- p$first + known - 1
  activity <- activity[activity$time >= p$first & activity$time <= min(p$last, known_until) & not_the_journal(journal, activity$activity), ]
  if (!nrow(activity)) no_activity("There is no activity to draw for {period_title(p$id)}.")
  rhythm::rhythm(activity, p$id, known_until = known_until, groups = workstreams(journal), tz = journal$config$timezone)
}

day_rhythm <- function(journal, date) {
  date <- as.Date(date)
  activity <- day_activity(journal, date)
  if (!nrow(activity)) {
    no_activity(c("There is no activity to draw for {date}.", i = "Collect it first with {.fn refresh_activity}."))
  }
  timezone <- journal$config$timezone
  time <- as.POSIXct(paste(format(date), activity$time), tz = timezone, format = "%Y-%m-%d %H:%M")
  # A day collected before its end is known until then.
  known_until <- as.POSIXct(collected_at(journal, date))
  if (as.Date(known_until, tz = timezone) > date) known_until <- date else known_until <- max(known_until, time)
  rhythm::rhythm(
    data.frame(time = time, activity = activity$repo, count = 1), date,
    known_until = known_until, groups = workstreams(journal), tz = timezone
  )
}

# What the author did in a day. It has no rows when nothing is known or happened.
day_activity <- function(journal, date) {
  activity <- read_activity(journal, date) %||% new_activity()
  # What somebody else closed says nothing about the author's day.
  activity <- activity[activity$type != "issue_closed_by_other", ]
  activity$repo <- canonical_repo(journal, activity$repo)
  activity
}

check_counts <- function(counts, path) {
  if (is.null(counts)) {
    no_activity(c("There is no {.file {path}}.", i = "Refresh the activity of a day of that period first."))
  }
  required <- c("day", counted_types)
  if (!all(required %in% names(counts)) || !nrow(counts)) {
    cli::cli_abort("{.file {path}} must have the columns {.field {required}}, and a row.")
  }
  values <- as.matrix(counts[required])
  if (!is.numeric(values) || any(!is.finite(values)) || any(values < 0 | values != floor(values))) {
    cli::cli_abort("{.file {path}} must hold whole numbers, zero or more.")
  }
  counts <- counts[order(counts$day), ]
  if (!identical(as.integer(counts$day), seq(min(counts$day), length.out = nrow(counts)))) {
    cli::cli_abort("{.file {path}} must have one row per day, without a gap.")
  }
  counts
}

# The repositories of each workstream, or NULL without any.
workstreams <- function(journal) {
  streams <- journal$config$graphs$workstreams
  if (length(streams)) {
    stats::setNames(lapply(streams, function(w) as.character(unlist(w$repos))), vapply(streams, function(w) w$name, ""))
  }
}

draw_rhythm <- function(journal, rhythm) {
  graphs <- journal$config$graphs
  streams <- graphs$workstreams
  colours <- if (length(streams)) {
    c(stats::setNames(vapply(streams, function(w) w$colour, ""), vapply(streams, function(w) w$name, "")), Other = graphs$other)
  } else {
    graphs$line
  }
  band <- function(i) ggplot2::element_rect(fill = graphs$bands[i])
  plot(rhythm, colours = colours) + ggplot2::theme(
    rhythm.band = band(1), rhythm.band.alternate = band(2), rhythm.band.unknown = band(3), rhythm.band.unknown.alternate = band(4)
  )
}

# For next to a question: low, without a legend, so that it stays readable when it is small.
compact_image <- function(plot, rows) {
  file <- tempfile(fileext = ".png")
  plot <- plot + ggplot2::labs(caption = NULL) + ggplot2::theme(legend.position = "none", plot.margin = ggplot2::margin(2, 24, 2, 8))
  ggplot2::ggsave(file, plot, width = 14, height = 0.4 + rows * 0.26, dpi = 170, bg = "white")
  file
}

# The day in one sentence, under its graph.
day_totals <- function(activity) {
  n <- function(type, one, many = paste0(one, "s")) {
    n <- sum(activity$type == type)
    if (n) paste(n, if (n == 1) one else many)
  }
  did <- c(
    n("pr_opened", "PR opened", "PRs opened"), n("pr_merged", "PR merged", "PRs merged"),
    n("pr_closed", "PR closed unmerged", "PRs closed unmerged"), n("issue_opened", "issue opened", "issues opened"),
    n("issue_closed", "issue closed", "issues closed"), n("commit", "commit")
  )
  where <- length(unique(activity$repo))
  paste0(and_list(did), ", in ", where, if (where == 1) " repository." else " repositories.")
}

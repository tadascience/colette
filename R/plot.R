# The graph of a month: which repositories were worked on, and when.

#' Draw the activity graph of a month
#'
#' `plot_activity()` draws a row per repository and a dot for each day with an entry about it. Ribbons join
#' consecutive days.
#'
#' The graph reads the entries: a repository is on it when an entry has a `##` heading
#' with its name and links to it. Entries with the line
#' `<!-- Omit from activity graphs -->` are skipped. `github-events.csv` says until
#' when the activity is known, see [refresh_activity()].
#'
#' `write_activity_graph()` saves it as `activity.png` in the directory of the month. [publish_journal()] does it for the months that changed.
#'
#' @param journal A [journal()], or its path.
#' @param month A month (`"2026-12"`).
#' @return `plot_activity()` returns a ggplot. `write_activity_graph()` returns the path written, relative to the journal, invisibly.
#'   Without an entry to draw or without counts, both raise an error of class `colette_no_activity`.
#' @seealso [plot_day()] for a day.
#' @export
plot_activity <- function(journal, month) {
  journal <- journal(journal)
  streak_plot(journal, graph_data(journal, month))
}

#' @rdname plot_activity
#' @export
write_activity_graph <- function(journal, month) {
  journal <- journal(journal)
  path <- graph_file(month)
  file <- file.path(journal$root, path)
  temporary <- draw_month(journal, month)
  on.exit(unlink(temporary))
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  if (!file.copy(temporary, file, overwrite = TRUE)) cli::cli_abort("Could not write {.file {file}}.")
  invisible(path)
}

# A temporary image of the month.
draw_month <- function(journal, month) {
  data <- graph_data(journal, month)
  file <- tempfile(fileext = ".png")
  height <- 1.2 + length(data$projects) * 0.317
  ggplot2::ggsave(file, streak_plot(journal, data), width = 12.7, height = height, dpi = 170, bg = "white")
  file
}

# Draws again the graphs of the months that changed files belong to. Returns the files written, and why others could not be.
redraw_graphs <- function(journal, paths) {
  months <- unique(gsub("/", "-", substr(grep("^[0-9]{4}/[0-9]{2}/", paths, value = TRUE), 1, 7)))
  files <- problems <- character()
  for (month in months) {
    tryCatch(
      files <- c(files, write_activity_graph(journal, month)),
      error = function(e) problems <<- union(problems, error_text(e))
    )
  }
  list(files = files, problems = problems)
}

graph_file <- function(period) file.path(period_folder(period), "activity.png")

no_activity <- function(message) {
  cli::cli_abort(message, class = "colette_no_activity", call = NULL, .envir = parent.frame())
}

# The name a repository has now.
canonical_repo <- function(journal, repo) {
  renamed <- journal$config$sources$renamed
  if (!length(renamed)) return(repo)
  ifelse(repo %in% names(renamed), unname(renamed[repo]), repo)
}

# Which repositories each entry is about: its `##` headings that name a repository it links to.
entry_repos <- function(journal, entries) {
  texts <- lapply(file.path(journal$root, entries$path), function(file) strsplit(read_text(file), "\n")[[1]])
  keep <- !vapply(texts, function(lines) "<!-- Omit from activity graphs -->" %in% lines, logical(1))
  texts <- texts[keep]
  entries <- entries[keep, ]
  links <- unlist(lapply(texts, function(lines) {
    regmatches(lines, gregexpr("https://github[.]com/[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+/", lines))
  }))
  repos <- unique(canonical_repo(journal, sub("^https://github[.]com/(.*)/$", "\\1", links)))
  rows <- Map(function(date, path, lines) {
    headings <- sub("^## ", "", grep("^## ", lines, value = TRUE))
    ambiguous <- Filter(function(name) sum(basename(repos) == name) > 1, intersect(headings, basename(repos)))
    if (length(ambiguous)) {
      cli::cli_abort("{.file {path}}: several repositories are called {.val {ambiguous}}. Use {.val owner/name} as the heading.")
    }
    found <- repos[(basename(repos) %in% headings | repos %in% headings) & not_the_journal(journal, repos)]
    data.frame(date = rep(date, length(found)), repo = found)
  }, entries$date, entries$path, texts)
  do.call(rbind, c(list(data.frame(date = as.Date(character()), repo = character())), unname(rows)))
}

graph_data <- function(journal, month) {
  p <- parse_period(month)
  if (p$kind != "month") cli::cli_abort("This graph is for a month. For a day, use {.fn plot_day}.")
  dates <- seq(p$first, p$last, by = "day")
  path <- activity_files(p$first)$month
  counts <- check_counts(read_counts(journal, path), path)
  known <- max(counts$day)

  entries <- list_entries(journal)
  found <- entry_repos(journal, entries[entries$date >= p$first & entries$date <= p$last, ])
  activity <- data.frame(day = as.integer(found$date - p$first) + 1L, repo = found$repo)
  if (!nrow(activity)) {
    no_activity("No entry of {period_title(p$id)} has a heading for a repository that it links to.")
  }
  if (any(activity$day > known)) {
    no_activity(c("{.file {path}} stops before the latest entry.", i = "Collect the activity of that day first."))
  }
  projects <- order_projects(journal, activity)
  activity$row <- length(projects) + 1 - match(activity$repo, projects)
  activity$workstream <- workstream_of(journal, activity$repo)
  activity <- activity[order(activity$repo, activity$day), ]
  list(
    dates = dates, calendar = data.frame(day = seq_along(dates), weekday = as.POSIXlt(dates)$wday), cutoff = known + 0.5,
    activity = activity, runs = activity_runs(activity, dates), projects = projects
  )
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

workstream_colours <- function(journal) {
  streams <- journal$config$graphs$workstreams
  c(
    stats::setNames(vapply(streams, function(w) w$colour, ""), vapply(streams, function(w) w$name, "")),
    Other = journal$config$graphs$other
  )
}

workstream_of <- function(journal, repo) {
  streams <- journal$config$graphs$workstreams
  of <- rep("Other", length(repo))
  for (stream in streams) of[repo %in% unlist(stream$repos)] <- stream$name
  factor(of, levels = names(workstream_colours(journal)))
}

# Rows are grouped by workstream, then ordered by first activity.
order_projects <- function(journal, activity) {
  projects <- unique(activity$repo)
  first <- tapply(activity$day, activity$repo, min)[projects]
  projects[order(workstream_of(journal, projects), first, tolower(projects))]
}

# Runs of consecutive active days, drawn as ribbons. A weekend without an entry does not end one.
activity_runs <- function(activity, dates) {
  joined <- function(a, b) {
    b - a == 1 || (b - a > 1 && all(as.POSIXlt(dates[seq(a + 1, b - 1)])$wday %in% c(0, 6)))
  }
  n <- nrow(activity)
  starts <- TRUE
  if (n > 1L) {
    starts <- c(TRUE, !mapply(joined, activity$day[-n], activity$day[-1]) | activity$repo[-1] != activity$repo[-n])
  }
  runs <- do.call(rbind, lapply(split(activity, cumsum(starts)), function(r) {
    data.frame(row = r$row[1], workstream = r$workstream[1], start = min(r$day), end = max(r$day))
  }))
  runs[runs$end > runs$start, ]
}

streak_plot <- function(journal, data) {
  bands <- journal$config$graphs$bands
  cutoff <- data$cutoff
  calendar <- data$calendar
  last_edge <- nrow(calendar) + 0.5
  future <- calendar$day > cutoff
  weekend <- calendar$weekday %in% c(0, 6)
  fill <- ifelse(future, ifelse(weekend, bands[4], bands[3]), ifelse(weekend, bands[2], bands[1]))
  weeks <- calendar$day[calendar$weekday == 1] - 0.5
  vline <- function(x, ...) ggplot2::geom_vline(xintercept = x, ...)
  colours <- workstream_colours(journal)
  projects <- rev(data$projects)
  rows <- seq_along(projects)
  limits <- c(0.55, length(projects) + 0.45)

  ggplot2::ggplot() +
    ggplot2::annotate("rect", xmin = calendar$day - 0.5, xmax = calendar$day + 0.5, ymin = limits[1], ymax = limits[2], fill = fill) +
    ggplot2::annotate("segment", x = 0.5, xend = cutoff, y = rows, yend = rows, colour = "#A5BACB", linewidth = 0.23) +
    ggplot2::annotate("segment", x = cutoff, xend = last_edge, y = rows, yend = rows, colour = "#DDE5ED", linewidth = 0.23) +
    vline(calendar$day[-1] - 0.5, colour = "white", linewidth = 0.28) +
    vline(weeks[weeks < cutoff], colour = "#8298AD", linewidth = 0.45) +
    vline(weeks[weeks >= cutoff], colour = "#C4D1DD", linewidth = 0.35) +
    vline(if (any(future)) cutoff else numeric(), colour = "#65788B", linetype = "dashed", linewidth = 0.35) +
    ggplot2::geom_segment(
      data = data$runs,
      ggplot2::aes(x = .data$start, xend = .data$end, y = .data$row, yend = .data$row, colour = .data$workstream),
      linewidth = 5.5, alpha = 0.3, lineend = "round"
    ) +
    ggplot2::geom_point(
      data = data$activity, ggplot2::aes(.data$day, .data$row, fill = .data$workstream),
      shape = 21, size = 3.2, colour = "white", stroke = 0.45
    ) +
    ggplot2::scale_x_continuous(
      breaks = calendar$day, labels = format(data$dates, "%d"), limits = c(0.5, last_edge),
      expand = ggplot2::expansion(0), position = "top"
    ) +
    ggplot2::scale_y_continuous(
      breaks = rows, limits = limits, expand = ggplot2::expansion(0),
      labels = sprintf('<span style="color: #727A84;">%s/</span>**%s**', dirname(projects), basename(projects))
    ) +
    ggplot2::scale_colour_manual(values = colours, guide = "none") +
    ggplot2::scale_fill_manual(name = NULL, values = colours) +
    ggplot2::guides(fill = ggplot2::guide_legend(override.aes = list(size = 3.2))) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(), axis.title = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(colour = "#172A3C"),
      axis.text.x = ggplot2::element_text(face = "bold", size = 9),
      axis.text.y.left = ggtext::element_markdown(hjust = 0, margin = ggplot2::margin(r = 8)),
      legend.position = "bottom", plot.margin = ggplot2::margin(6, 8, 6, 8),
      plot.caption = ggplot2::element_text(hjust = 0.5, colour = "#727A84", size = 10, margin = ggplot2::margin(t = 8))
    ) +
    ggplot2::labs(caption = paste(
      "A dot marks a day with a journal entry for the repository.",
      "Ribbons join consecutive days, bridging weekends without entries."
    ))
}

# The two graphs of a period: which repositories were worked on (the streak graph), and how
# many issues and pull requests that was (the volume graph).
#
# A month is drawn by day. A quarter and a year are drawn in Monday-start weeks, from the
# yearly files.

#' Draw the activity graphs of a period
#'
#' `plot_activity()` draws two graphs aligned on the same time axis. The *streak* graph
#' has a row per repository and a dot for each day (or week) with an entry about it. The
#' *volume* graph counts the author's issue and pull request events.
#'
#' The streak graph reads the entries: a repository is on it when an entry has a `##` heading
#' with its name and links to it. Entries with the line
#' `<!-- Omit from activity graphs -->` are skipped. The volume graph reads
#' `github-events.csv`, see [refresh_activity()].
#'
#' `write_activity_graphs()` saves them as `activity.png` and `github-volume.png` in the
#' directory of the period.
#'
#' @param journal A [journal()], or its path.
#' @param period A month (`"2026-12"`), a quarter (`"2026-Q4"`) or a year (`"2026"`).
#' @return `plot_activity()` returns a list of two [grid::grob()]s, `streak` and `volume`,
#'   and the `height` in inches of the first. `write_activity_graphs()` returns the paths written,
#'   relative to the journal, invisibly. Without an entry to draw or without counts, both raise an error of
#'   class `colette_no_activity`.
#' @seealso [plot_day()] for a day.
#' @export
plot_activity <- function(journal, period) {
  journal <- journal(journal)
  data <- graph_data(journal, period)
  streak <- streak_plot(journal, data)
  volume <- volume_plot(journal, data)

  # Same widths for both, so that their time axes line up. Building a grob opens a
  # graphics device: give it one that writes nowhere.
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  streak <- ggplot2::ggplotGrob(streak)
  volume <- ggplot2::ggplotGrob(volume)
  widths <- grid::unit.pmax(streak$widths, volume$widths)
  streak$widths <- widths
  volume$widths <- widths
  height <- 0.65 + length(data$projects) * 0.317 + if (data$weekly) 1.05 else 0.55
  list(streak = streak, volume = volume, height = height)
}

#' @rdname plot_activity
#' @export
write_activity_graphs <- function(journal, period) {
  journal <- journal(journal)
  graphs <- plot_activity(journal, period)
  files <- graph_files(period)
  save <- function(path, graph, height) {
    file <- file.path(journal$root, path)
    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
    temporary <- tempfile(".colette-", dirname(file), ".png")
    on.exit(unlink(temporary))
    ggplot2::ggsave(temporary, graph, width = 12.7, height = height, dpi = 170, bg = "white")
    file.rename(temporary, file)
  }
  save(files[1], graphs$streak, graphs$height)
  save(files[2], graphs$volume, 2.35)
  invisible(files)
}

# Draws again the graphs that depend on changed files: the month's, and the quarter's and the year's when they
# have some already. Returns the files written, and why others could not be.
redraw_graphs <- function(journal, paths) {
  periods <- character()
  for (path in paths) {
    folder <- regmatches(path, regexec("^([0-9]{4})/([0-9]{2})/", path))[[1]]
    if (!length(folder)) next
    month <- paste0(folder[2], "-", folder[3])
    wider <- c(quarter_of(paste0(month, "-01")), folder[2])
    drawn <- vapply(wider, function(p) any(file.exists(file.path(journal$root, graph_files(p)))), logical(1))
    periods <- union(periods, c(month, wider[drawn]))
  }
  # Without activity there is nothing to draw, which is not a problem.
  if (!follows_repos(journal)) periods <- character()
  files <- problems <- character()
  for (day in unlist(lapply(paths, path_period))) {
    if (parse_period(day)$kind != "day" || !shows_day_graph(read_page(journal, day)$text, day)) next
    if (!is.null(day_timeline(journal, day))) files <- c(files, write_day_graph(journal, day))
  }
  for (period in periods) {
    tryCatch(
      files <- c(files, write_activity_graphs(journal, period)),
      error = function(e) problems <<- union(problems, cli::ansi_strip(rlang::cnd_message(e)))
    )
  }
  list(files = files, problems = problems)
}

graph_files <- function(period) file.path(period_folder(period), c("activity.png", "github-volume.png"))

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
  canonical <- function(repo) canonical_repo(journal, repo)
  texts <- lapply(file.path(journal$root, entries$path), function(file) strsplit(read_text(file), "\n")[[1]])
  keep <- !vapply(texts, function(lines) "<!-- Omit from activity graphs -->" %in% lines, logical(1))
  texts <- texts[keep]
  entries <- entries[keep, ]
  links <- unlist(lapply(texts, function(lines) {
    regmatches(lines, gregexpr("https://github[.]com/[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+/", lines))
  }))
  repos <- unique(canonical(sub("^https://github[.]com/(.*)/$", "\\1", links)))
  rows <- Map(function(date, path, lines) {
    headings <- sub("^## ", "", grep("^## ", lines, value = TRUE))
    ambiguous <- Filter(function(name) sum(basename(repos) == name) > 1, intersect(headings, basename(repos)))
    if (length(ambiguous)) {
      cli::cli_abort("{.file {path}}: several repositories are called {.val {ambiguous}}. Use {.val owner/name} as the heading.")
    }
    found <- repos[(basename(repos) %in% headings | repos %in% headings) & not_the_journal(journal, repos)]
    data.frame(date = rep(date, length(found)), repo = found)
  }, entries$date, entries$path, texts)
  list(
    repos = do.call(rbind, c(list(data.frame(date = as.Date(character()), repo = character())), unname(rows))),
    canonical = canonical
  )
}

graph_data <- function(journal, period) {
  p <- parse_period(period)
  if (p$kind == "day") cli::cli_abort("Graphs are for a month, a quarter or a year, not a day.")
  weekly <- p$kind != "month"
  dates <- seq(p$first, p$last, by = "day")
  calendar <- data.frame(day = seq_along(dates), weekday = as.POSIXlt(dates)$wday)
  # Day numbers count from the first day of the period; the yearly files count from January 1.
  offset <- if (weekly) as.integer(p$first - as.Date(paste0(p$year, "-01-01"))) else 0L

  files <- activity_files(p$first)
  path <- if (weekly) files$year else files$month
  counts <- check_counts(read_counts(journal, path), path)
  counts$day <- counts$day - offset
  counts <- counts[counts$day >= 1 & counts$day <= nrow(calendar), ]
  if (!nrow(counts)) no_activity("{.file {path}} has no day in {period}.")
  counts$events <- rowSums(counts[counted_types])
  cutoff <- max(counts$day) + 0.5

  entries <- list_entries(journal)
  entries <- entries[entries$date >= p$first & entries$date <= p$last, ]
  found <- entry_repos(journal, entries)
  activity <- data.frame(day = as.integer(found$repos$date - p$first) + 1L, repo = found$repos$repo)
  if (!nrow(activity)) {
    no_activity("No entry of {period} has a heading for a repository that it links to.")
  }
  if (any(activity$day > max(counts$day))) {
    no_activity(c(
      "{.file {path}} stops before the latest entry.",
      i = "Refresh the activity of that day first."
    ))
  }
  projects <- order_projects(journal, activity)

  if (weekly) {
    week_offset <- (calendar$weekday[1] + 6L) %% 7L
    week <- (calendar$day + week_offset - 1L) %/% 7L + 1L
    counts <- stats::aggregate(events ~ day, data = transform(counts, day = week[counts$day]), sum)
    activity$day <- week[activity$day]
    activity <- unique(activity)
    activity$volume <- weekly_volume(journal, files$repos, found$canonical, activity, offset, week)
    calendar <- data.frame(day = seq_len(max(week)))
    cutoff <- max(counts$day) + 0.5
  }
  activity$row <- length(projects) + 1 - match(activity$repo, projects)
  activity$workstream <- workstream_of(journal, activity$repo)
  activity <- activity[order(activity$repo, activity$day), ]

  list(
    weekly = weekly, dates = dates, calendar = calendar, cutoff = cutoff,
    last_edge = nrow(calendar) + 0.5, week_offset = if (weekly) week_offset,
    counts = counts, activity = activity, runs = activity_runs(activity, weekly, dates),
    projects = projects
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

# The size of a weekly dot: its events, plus one when there were commits.
weekly_volume <- function(journal, path, canonical, activity, offset, week) {
  volume <- integer(nrow(activity))
  events <- read_counts(journal, path)
  if (is.null(events)) return(volume)
  events$repo <- canonical(events$repo)
  events$day <- events$day - offset
  events <- events[events$day >= 1 & events$day <= length(week), ]
  if (!nrow(events)) return(volume)
  events$day <- week[events$day]
  weeks <- stats::aggregate(cbind(events, commits) ~ day + repo, events, sum)
  at <- match(paste(activity$day, activity$repo), paste(weeks$day, weeks$repo))
  found <- !is.na(at)
  volume[found] <- as.integer(weeks$events[at[found]] + (weeks$commits[at[found]] > 0))
  volume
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

# Runs of consecutive active days or weeks, drawn as ribbons. A weekend without an entry does
# not end a daily run.
activity_runs <- function(activity, weekly, dates) {
  joined <- function(a, b) {
    b - a == 1 || (!weekly && b - a > 1 && all(as.POSIXlt(dates[seq(a + 1, b - 1)])$wday %in% c(0, 6)))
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

# The background both graphs share: bands for months or weekends, guides, and the time axis.
activity_panel <- function(journal, data, bottom, top, guides, axis_position) {
  colours <- journal$config$graphs$bands
  band <- function(alternate, future) {
    ifelse(future, ifelse(alternate, colours[4], colours[3]), ifelse(alternate, colours[2], colours[1]))
  }
  cutoff <- data$cutoff
  last_edge <- data$last_edge
  calendar <- data$calendar
  future <- calendar$day > cutoff
  if (data$weekly) {
    first_of_month <- which(format(data$dates, "%d") == "01")
    axis_days <- (first_of_month + data$week_offset - 1L) / 7 + 0.5
    axis_labels <- month.abb[as.integer(format(data$dates[first_of_month], "%m"))]
    day_edges <- week_edges <- numeric()
    edges <- sort(unique(c(0.5, axis_days[-1], last_edge, cutoff)))
    bands <- data.frame(left = utils::head(edges, -1), right = utils::tail(edges, -1))
    bands$fill <- band(TRUE, bands$left >= cutoff)
  } else {
    axis_days <- calendar$day
    axis_labels <- format(data$dates, "%d")
    day_edges <- calendar$day[-1] - 0.5
    week_edges <- calendar$day[calendar$weekday == 1] - 0.5
    bands <- data.frame(left = calendar$day - 0.5, right = calendar$day + 0.5)
    bands$fill <- band(calendar$weekday %in% c(0, 6), future)
  }
  month_guides <- if (data$weekly && axis_position == "top") axis_days else numeric()
  vline <- function(x, ...) ggplot2::geom_vline(xintercept = x, ...)

  ggplot2::ggplot() +
    ggplot2::annotate("rect", xmin = bands$left, xmax = bands$right, ymin = bottom, ymax = top, fill = bands$fill) +
    ggplot2::annotate("segment", x = 0.5, xend = cutoff, y = guides, yend = guides, colour = "#A5BACB", linewidth = 0.23) +
    ggplot2::annotate("segment", x = cutoff, xend = last_edge, y = guides, yend = guides, colour = "#DDE5ED", linewidth = 0.23) +
    vline(day_edges, colour = "white", linewidth = 0.28) +
    vline(week_edges[week_edges < cutoff], colour = "#8298AD", linewidth = 0.45) +
    vline(week_edges[week_edges >= cutoff], colour = "#C4D1DD", linewidth = 0.35) +
    vline(if (any(future)) cutoff else numeric(), colour = "#65788B", linetype = "dashed", linewidth = 0.35) +
    vline(month_guides, colour = "#8298AD", linewidth = 0.3) +
    ggplot2::scale_x_continuous(
      breaks = axis_days, labels = axis_labels, limits = c(0.5, last_edge),
      expand = ggplot2::expansion(0), position = axis_position
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(), axis.title = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(colour = "#172A3C"),
      axis.text.x = ggplot2::element_text(face = "bold", size = 9, hjust = if (data$weekly) 0 else 0.5),
      plot.margin = ggplot2::margin(6, 8, 6, 8),
      plot.title = ggplot2::element_text(face = "bold", colour = "#172A3C", size = 12)
    )
}

streak_plot <- function(journal, data) {
  colours <- workstream_colours(journal)
  projects <- rev(data$projects)
  rows <- seq_along(projects)
  limits <- c(0.55, length(projects) + 0.45)
  unit <- if (data$weekly) "week" else "day"
  caption <- paste0(
    "A dot marks a ", unit, " with a journal entry for the repository. ",
    if (data$weekly) "Ribbons join consecutive weeks."
    else "Ribbons join consecutive days, bridging weekends without entries."
  )
  plot <- activity_panel(journal, data, limits[1], limits[2], rows, "top") +
    ggplot2::scale_y_continuous(
      breaks = rows, limits = limits, expand = ggplot2::expansion(0),
      labels = sprintf('<span style="color: #727A84;">%s/</span>**%s**', dirname(projects), basename(projects))
    ) +
    ggplot2::scale_colour_manual(values = colours, guide = "none") +
    ggplot2::scale_fill_manual(name = NULL, values = colours) +
    ggplot2::guides(fill = ggplot2::guide_legend(override.aes = list(size = 3.2), order = 1)) +
    ggplot2::theme(
      axis.text.y.left = ggtext::element_markdown(hjust = 0, margin = ggplot2::margin(r = 8)),
      legend.position = "bottom", legend.box = "vertical",
      legend.spacing.y = grid::unit(2, "pt"), legend.title = ggtext::element_markdown()
    ) +
    ggplot2::labs(caption = caption) +
    ggplot2::theme(plot.caption = ggplot2::element_text(
      hjust = 0.5, colour = "#727A84", size = 10, margin = ggplot2::margin(t = 8)
    )) +
    ggplot2::geom_segment(
      data = data$runs,
      ggplot2::aes(x = .data$start, xend = .data$end, y = .data$row, yend = .data$row, colour = .data$workstream),
      linewidth = 5.5, alpha = 0.3, lineend = "round"
    )
  if (!data$weekly) {
    return(plot + ggplot2::geom_point(
      data = data$activity, ggplot2::aes(.data$day, .data$row, fill = .data$workstream),
      shape = 21, size = 3.2, colour = "white", stroke = 0.45
    ))
  }
  largest <- max(data$activity$volume)
  breaks <- c(1, 10, 50, 200)
  breaks <- breaks[seq_len(min(4L, max(2L, findInterval(largest - 1, breaks) + 1L)))]
  plot +
    ggplot2::geom_point(
      data = data$activity,
      ggplot2::aes(.data$day, .data$row, fill = .data$workstream, size = .data$volume),
      shape = 21, colour = "white", stroke = 0.45
    ) +
    ggplot2::scale_size(
      name = paste0(
        if (is_private(journal)) "GitHub" else "Public GitHub", ' events per week<br><span style="color: #727A84;">',
        "PRs opened or merged \u00b7 issues opened \u00b7 issues ", journal$config$author$short_name,
        " closed \u00b7 +1 for commits</span>"
      ),
      range = c(1.8, 6), breaks = breaks, limits = c(0, max(breaks, largest))
    ) +
    ggplot2::guides(size = ggplot2::guide_legend(override.aes = list(fill = "#727A84"), order = 2))
}

volume_plot <- function(journal, data) {
  counts <- data$counts
  line <- journal$config$graphs$line
  ticks <- unique(round(pretty(c(0, max(1, counts$events)), n = 4)))
  limits <- c(-0.02 * max(ticks), max(ticks))
  activity_panel(journal, data, limits[1], limits[2], ticks, "bottom") +
    ggplot2::geom_line(
      data = counts[rep(nrow(counts) > 1, nrow(counts)), ],
      ggplot2::aes(.data$day, .data$events), colour = line, linewidth = 0.85
    ) +
    ggplot2::geom_point(
      data = counts, ggplot2::aes(.data$day, .data$events), shape = 21, fill = line,
      colour = "white", stroke = 0.38, size = 2.4
    ) +
    ggplot2::scale_y_continuous(breaks = ticks, limits = limits, expand = ggplot2::expansion(0)) +
    ggplot2::labs(title = paste0(
      if (data$weekly) "Weekly" else "Daily", " activity on ", journal$config$author$short_name,
      "\u2019s GitHub issues and PRs"
    ))
}

day <- "2026-12-10"
# On Paris time: engine from 09:00 to 10:30 and at 15:00, belts at 23:30.
busy_day <- function(..., env = parent.frame()) {
  j <- local_journal(..., env = env)
  item <- function(repo, number, time) gh_item(repo, number, "x", paste0(day, "T", time, "Z"))
  refresh_activity(j, day, fake_github(prs = list(
    item("ada/engine", 1, "08:05:00"), item("ada/engine", 2, "08:10:00"), item("ada/engine", 3, "09:10:00"),
    item("ada/engine", 4, "14:00:00"), item("lab/belts", 5, "22:30:00")
  )))
  j
}
engines <- list(workstreams = list(list(name = "Engines", colour = "#036853", repos = list("ada/engine"))))

test_that("a graph is written for a month, from its activity files", {
  j <- local_journal(config = list(graphs = engines))
  expect_error(write_activity_graph(j, "2026-12"), class = "colette_no_activity")
  j <- busy_day(config = list(graphs = engines))
  # Those files are all that another computer has.
  unlink(activity_file(j, day))
  r <- month_rhythm(j, "2026-12")
  expect_equal(as.character(r$rows$activity), c("ada/engine", "lab/belts"))
  expect_s3_class(plot_activity(j, "2026-12"), "ggplot")
  file <- write_activity_graph(j, "2026-12")
  expect_equal(file, "2026/12/activity.png")
  expect_gt(file.size(file.path(j$root, file)), 1000)
  expect_error(plot_activity(j, day), "for a month")
})

test_that("a repository that moved has one row, and the journal has none", {
  j <- busy_day(config = list(sources = list(repos = list("ada/*", "lab/*"), renamed = list(`ada/engine` = "lab/engine"))))
  git(j$root, "init", "--quiet")
  git(j$root, "remote", "add", "origin", "https://github.com/lab/belts.git")
  j <- journal(j$root)
  expect_equal(as.character(month_rhythm(j, "2026-12")$rows$activity), "lab/engine")
  expect_equal(unique(day_activity(j, day)$repo), "lab/engine")
})

test_that("a day is told by repository and half hour", {
  j <- busy_day()
  expect_equal(day_totals(day_activity(j, day)), "5 PRs opened, in 2 repositories.")
  expect_s3_class(plot_day(j, day), "ggplot")
  expect_error(plot_day(j, "2026-12-11"), class = "colette_no_activity")
  keep_activity(j, new_activity(), "2026-12-12", "2026-12-12")
  expect_error(plot_day(j, "2026-12-12"), class = "colette_no_activity")
})

test_that("a day is drawn from 06:00 to 22:00, unless there was activity outside", {
  # In Paris, the busy day goes from 09:05 to 23:30.
  j <- busy_day()
  expect_equal(day_hours(day_rhythm(j, day)), c(6, 24))
  plot <- plot_day(j, day)
  expect_equal(plot$coordinates$limits$x, c(12.5, 48.5))
  expect_equal(day_hours(list(dots = data.frame(at = c(20, 30)))), c(6, 22))
  # 05:30 and 22:00, in the half hours 12 and 45.
  expect_equal(day_hours(list(dots = data.frame(at = c(12, 45)))), c(5, 23))
  expect_equal(day_hours(list(dots = data.frame(at = integer()))), c(6, 22))
})

test_that("a day collected before its end is known until then", {
  j <- busy_day()
  collected <- as.POSIXct(paste(day, "23:45"), tz = "Europe/Paris")
  Sys.setFileTime(activity_file(j, day), collected)
  expect_equal(as.numeric(day_rhythm(j, day)$known_until), as.numeric(collected))
  expect_s3_class(plot_day(j, day), "ggplot")
})

test_that("the graph of a day is written only when the journal asks for it", {
  pages <- c("2026/12/2026-12-10.md", "2026/12/2026-12-11.md")
  for (days in c(FALSE, TRUE)) {
    j <- busy_day(config = list(graphs = list(days = days)))
    write_page(j, day, entry())
    write_page(j, "2026-12-11", entry("2026-12-11"))
    drawn <- redraw_graphs(j, pages)
    expect_equal(drawn$problems, character())
    expect_equal(drawn$files, c("2026/12/activity.png", if (days) "2026/12/2026-12-10.png"))
    expect_equal(file.exists(file.path(j$root, "2026/12/2026-12-10.png")), days)
  }
  expect_error(local_journal(config = list(graphs = list(days = "yes"))), "graphs.days")
})

test_that("the graph of a day is published only when the journal asks for it", {
  for (days in c(FALSE, TRUE)) {
    j <- local_journal(config = list(graphs = list(days = days)), git = TRUE)
    dir.create(file.path(j$root, "2026/12"), recursive = TRUE)
    files <- paste0("2026/12/", c("2026-12-10.png", "2026-11-10.png", "holiday.png"))
    file.create(file.path(j$root, files))
    plan <- publish_plan(j)$files
    expect_equal(plan$path[plan$publish], if (days) files[1] else character())
  }
})


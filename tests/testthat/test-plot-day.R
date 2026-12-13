day <- "2026-12-10"
# On Paris time: engine from 09:00 to 10:30 and at 15:00, belts at 23:30.
busy_day <- function(..., env = parent.frame()) {
  j <- local_journal(..., env = env)
  item <- function(repo, number, time) gh_item(repo, number, "x", paste0(day, "T", time, "Z"))
  keep_activity(j, collect_activity(j, day, api = fake_github(prs = list(
    item("ada/engine", 1, "08:05:00"), item("ada/engine", 2, "08:10:00"), item("ada/engine", 3, "09:10:00"),
    item("ada/engine", 4, "14:00:00"), item("lab/belts", 5, "22:30:00")
  ))), day, day)
  j
}

test_that("a day is told by repository and half hour", {
  j <- busy_day()
  runs <- day_timeline(j, day)$runs
  expect_equal(runs$start, c(9, 15, 23.5))
  expect_equal(runs$events, c(3L, 1L, 1L))
  expect_equal(day_totals(day_timeline(j, day)), "5 PRs opened, in 2 repositories.")
  expect_s3_class(plot_day(j, day), "ggplot")
  expect_error(plot_day(j, "2026-12-11"), class = "colette_no_activity")
  keep_activity(j, new_activity(), "2026-12-12", "2026-12-12")
  expect_error(plot_day(j, "2026-12-12"), class = "colette_no_activity")
})

test_that("every day is shown from midnight to midnight", {
  j <- busy_day()
  grDevices::pdf(NULL)
  withr::defer(grDevices::dev.off())
  built <- ggplot2::ggplot_build(plot_day(j, day))
  expect_equal(built$layout$panel_params[[1]]$x.range, c(0, 24))
})

test_that("activity that may be incomplete is known", {
  j <- local_journal()
  today <- journal_today(j)
  collected <- function(date, time) Sys.setFileTime(activity_file(j, date), as.POSIXct(paste(date, time), tz = "Europe/Paris"))
  expect_match(activity_gap(j, day), "not been collected")
  expect_match(activity_gap(j, "2026-12"), "not been collected")
  expect_null(activity_gap(j, format(today + 1)))
  refresh_activity(j, day, fake_github())
  # It was collected today, long after that day.
  if (today > as.Date(day)) expect_null(activity_gap(j, day))
  collected(day, "18:05:00")
  expect_equal(activity_gap(j, day), "The activity of 10 December 2026 was collected at 18:05, before the day was over.")
  expect_match(activity_gap(j, "2026-12"), if (today > as.Date(day)) "stops at 10 December 2026" else "18:05")
  # Before the files start: there is nothing to complete.
  expect_null(activity_gap(j, "2026-11"))
  # A month that is over, and that another computer collected.
  other <- local_journal()
  refresh_activity(other, "2026-11-30", fake_github())
  unlink(activity_file(other, "2026-11-30"))
  expect_null(activity_gap(other, "2026-11"))
  refresh_activity(other, today, fake_github())
  expect_null(activity_gap(other, month_of(today)))
  later <- Sys.time() + 121 * 60
  expect_match(activity_gap(other, month_of(today), later), "of today was collected at [0-9:]{5}, before")
})

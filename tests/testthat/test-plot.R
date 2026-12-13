test_that("a graph is written for a month", {
  j <- local_journal(config = list(graphs = list(workstreams = list(list(name = "Engines", colour = "#036853", repos = list("ada/engine"))))))
  expect_error(write_activity_graph(j, "2026-12"), class = "colette_no_activity")
  refresh_activity(j, "2026-12-10", fake_github(prs = list(gh_item("ada/engine", 1, "Gears", "2026-12-10T09:00:00Z"))))
  expect_error(write_activity_graph(j, "2026-12"), class = "colette_no_activity")
  write_page(j, "2026-12-10", entry())
  expect_s3_class(plot_activity(j, "2026-12"), "ggplot")
  file <- write_activity_graph(j, "2026-12")
  expect_equal(file, "2026/12/activity.png")
  expect_gt(file.size(file.path(j$root, file)), 1000)
  expect_error(plot_activity(j, "2026-12-10"), "for a month")
  write_page(j, "2026-12-11", entry("2026-12-11"))
  expect_error(write_activity_graph(j, "2026-12"), "stops before the latest entry")
})

test_that("repositories come from headings that are linked", {
  j <- local_journal(config = list(sources = list(repos = list("ada/engine"), renamed = list(`ada/old` = "ada/engine"))))
  write_page(j, "2026-12-10", "## old\n\n## engine\n\nhttps://github.com/ada/old/pull/1 https://github.com/ada/unused/pull/1")
  write_page(j, "2026-12-11", "## engine\n\n<!-- Omit from activity graphs -->")
  found <- entry_repos(j, list_entries(j))
  expect_equal(found$repo, "ada/engine")
})

test_that("a weekend does not end a daily run", {
  dates <- seq(as.Date("2026-12-01"), by = "day", length.out = 31)
  activity <- data.frame(day = c(4, 7, 9), repo = "r", row = 1, workstream = "Other")
  expect_equal(activity_runs(activity, dates)[c("start", "end")], data.frame(start = 4, end = 7), ignore_attr = TRUE)
})

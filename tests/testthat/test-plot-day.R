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
  expect_equal(
    timeline_markdown(j, day),
    "- ada/engine: 09:00 to 10:30 (3), 15:00 to 15:30 (1)\n- lab/belts: 23:30 to 24:00 (1)"
  )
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

test_that("a graph collects what is missing before it is drawn", {
  j <- busy_day()
  the_day <- format(journal_today(j))
  write_page(j, the_day, entry(the_day))
  github <- fake_github(prs = list(gh_item("ada/engine", 1, "Gears", paste0(the_day, "T08:00:00Z"))))
  shiny::testServer(app_server(j, NULL, github), {
    month <- month_of(the_day)
    session$setInputs(graph_period = month)
    expect_match(output$graph_action$html, "Collect and draw again", fixed = TRUE)
    session$setInputs(update_activity = month)
    expect_match(output$graphs$html, "data:image/png", fixed = TRUE)
    expect_false(is.null(read_activity(j, the_day)))
    session$setInputs(graph_period = the_day)
    expect_no_match(output$graph_action$html, "Collect|disabled")
    Sys.setFileTime(activity_file(j, the_day), Sys.time() - 121 * 60)
    changed()
    session$flushReact()
    expect_match(output$graph_action$html, "disabled.*Add to the page.*Collect from GitHub")
    expect_match(output$interview_graph$html, "Collect from GitHub", fixed = TRUE)
    session$setInputs(graph_add = 1)
    expect_false(file.exists(file.path(j$root, day_graph_file(the_day))))
  })
})

test_that("the hours are for the interview, and not for a draft", {
  j <- busy_day()
  expect_match(question_request(j, start_interview(j, day))$prompt, "15:00 to 15:30", fixed = TRUE)
  keep_activity(j, new_activity(day, "23:58", "ada/engine", "commit", NA, "Late", "https://github.com/x", "ada"), day, day)
  expect_no_match(draft_request(j, day, "page", "")$prompt, "23:58", fixed = TRUE)
})

test_that("the graph is added after the summary and removed without a trace", {
  text <- paste0(entry(), "\n")
  with_graph <- add_day_graph(text, day)
  expect_match(with_graph, "Worked on the engine.\n\n![Activity during 10 December 2026, by repository and hour](2026-12-10-activity.png)\n\n## engine", fixed = TRUE)
  expect_equal(add_day_graph(with_graph, day), with_graph)
  expect_equal(remove_day_graph(with_graph, day), text)
  expect_equal(status_line(add_day_graph("# T\n\nx\n\n*Draft by me.*", day)), "*Draft by me.*")
})

test_that("the image follows the page, and is published only when the page shows it", {
  j <- busy_day(git = TRUE)
  path <- "2026/12/2026-12-10-activity.png"
  published <- function() { plan <- publish_plan(j); plan$files$path[plan$files$publish] }
  page <- write_page(j, day, entry())
  write_day_graph(j, day)
  expect_false(path %in% published())
  page <- write_page(j, day, add_day_graph(page$text, day), page$hash)
  keep_day_graph(j, day)
  expect_true(path %in% published())
  publish_journal(j)
  expect_true(path %in% git_lines(j$root, "ls-files"))
  write_page(j, day, remove_day_graph(page$text, day), page$hash)
  keep_day_graph(j, day)
  expect_true(path %in% published())
  publish_journal(j)
  expect_false(path %in% git_lines(j$root, "ls-files"))
})

test_that("the application shows the graph, and adds it to the page when asked", {
  j <- busy_day()
  write_page(j, day, entry())
  file <- file.path(j$root, day_graph_file(day))
  shiny::testServer(app_server(j, NULL, fake_github()), {
    session$setInputs(go = day)
    session$setInputs(graph_period = day)
    expect_match(output$interview_graph$html, "data:image/png", fixed = TRUE)
    expect_match(output$graphs$html, "data:image/png", fixed = TRUE)
    expect_match(output$graph_action$html, "Add to the page")
    expect_false(file.exists(file))
    session$setInputs(graph_add = 1)
    expect_match(output$graph_action$html, "Remove from the page")
    # Discarded, then added again and saved, then removed.
    session$setInputs(revert_now = 1)
    expect_false(file.exists(file))
    session$setInputs(graph_add = 2)
    session$setInputs(save = 1)
    expect_true(file.exists(file))
    expect_true(shows_day_graph(read_page(j, day)$text, day))
    session$setInputs(graph_remove = 1)
    session$setInputs(save = 2)
    expect_false(file.exists(file))
  })
})

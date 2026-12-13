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

test_that("a short day is shown among eight hours, within the day", {
  expect_equal(day_hours(c(9, 10.5)), c(6, 14))
  expect_equal(day_hours(c(0, 23.5)), c(0, 24))
  expect_equal(day_hours(23.5), c(16, 24))
  expect_equal(day_hours(0), c(0, 8))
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

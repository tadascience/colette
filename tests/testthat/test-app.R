# Waits for the model and for GitHub, which are fakes that answer at once.
settle <- function(session, state) {
  for (i in 1:60) {
    later::run_now(0.1)
    session$flushReact()
    if (!nzchar(state$busy) && is.null(state$looking)) break
  }
  expect_equal(state$busy, "")
  expect_null(state$looking)
  session$flushReact()
}
author <- function(...) custom_ai(function(system, prompt, fields) {
  if ("text" %in% names(fields)) writes("Better.") else asks("Why?", if ("needed" %in% names(fields)) FALSE)
})

# In a real browser, on a journal with a remote. The model and GitHub are fakes.
test_that("a day goes from GitHub to publication", {
  skip_on_cran()
  skip_if_not_installed("shinytest2")
  skip_if(is.null(tryCatch(chromote::find_chrome(), error = function(e) NULL)))
  today <- format(Sys.time(), tz = "Europe/Paris", "%Y-%m-%d")
  yesterday <- format(as.Date(today) - 1)
  j <- local_journal(git = TRUE)
  remote <- local_remote(j)
  write_page(j, yesterday, entry(yesterday, "Old summary."))

  # The application runs in another process, with the same fakes: see app/app.R.
  source <- if (requireNamespace("pkgload", quietly = TRUE) && pkgload::is_dev_package("colette")) pkgload::pkg_path()
  withr::local_envvar(TEST_JOURNAL = j$root, TEST_DAY = today, TEST_SOURCE = source %||% "")
  app <- shinytest2::AppDriver$new(test_path("app"), load_timeout = 60000, timeout = 20000)
  withr::defer(app$stop())
  app$set_window_size(1280, 720)
  go <- function(day) {
    app$run_js(sprintf("Shiny.setInputValue('go', '%s', {priority: 'event'})", day))
    app$wait_for_idle()
  }
  step <- function() app$get_value(input = "step")
  editor <- function() app$get_js("document.querySelector('.colette-editor textarea').value")
  type <- function(text) app$run_js(sprintf(
    "var t = document.querySelector('.colette-editor textarea'); t.value = %s; t.dispatchEvent(new Event('input', {bubbles: true}));",
    jsonlite::toJSON(text, auto_unbox = TRUE)
  ))
  fits <- function(id) app$get_js(sprintf(
    "(() => { const box = document.getElementById('%s').getBoundingClientRect(); return box.height > 0 && box.top >= 0 && box.bottom <= window.innerHeight; })()", id
  ))

  # A first visit starts with the tour. Each scene shows next to what it tells about, and the last one ends it.
  n <- length(colette_tour())
  for (i in seq_len(n)) {
    app$wait_for_js(sprintf("trailer.showing('tour', %d) === true", i))
    app$run_js("document.querySelector('.driver-popover-next-btn').click()")
  }
  app$wait_for_js("trailer.state('tour').active === false")
  app$wait_for_idle()
  expect_equal(app$get_value(input = "tour_ended"), "done")

  # Today, and what happened, without being asked.
  app$wait_for_js("document.querySelector('#look img') !== null")
  app$wait_for_idle()
  expect_equal(step(), "look")
  expect_match(app$get_text("#look"), "1 PR opened, in 1 repository.", fixed = TRUE)
  expect_true(fits("interview_start"))

  # Typed on another page, and left at once: the text is found again, and the file is as it was.
  go(yesterday)
  expect_equal(step(), "write")
  # The text and its preview go down to the bottom of a tall window, whatever the length of the text.
  app$set_window_size(1280, 1400)
  for (pane in c(".colette-editor textarea", ".colette-preview")) {
    expect_lt(app$get_js(sprintf("window.innerHeight - document.querySelector('%s').getBoundingClientRect().bottom", pane)), 80)
  }
  app$set_window_size(1280, 720)
  mine <- entry(yesterday, "Old summary.\n\nI was tired.")
  type(mine)
  go(today)
  expect_equal(step(), "look")
  go(yesterday)
  expect_equal(trimws(editor()), mine)
  expect_no_match(read_page(j, yesterday)$text, "tired")
  app$click("save")
  app$wait_for_idle()
  expect_match(read_page(j, yesterday)$text, "tired")

  go(today)
  app$click("interview_start")
  for (i in 1:3) {
    app$wait_for_js(sprintf("document.getElementById('talk').textContent.includes('Question %d?')", i))
    app$wait_for_idle()
    expect_true(fits("interview_answer"))
    expect_equal(app$get_js("document.activeElement.id"), "answer")
    # Typed, and sent from the keyboard at once.
    app$run_js(paste(
      "var a = document.getElementById('answer'); a.focus(); document.execCommand('insertText', false, 'They were loose.');",
      "a.dispatchEvent(new KeyboardEvent('keydown', {key: 'Enter', ctrlKey: true, bubbles: true}));"
    ))
  }
  # The draft follows, in the editor, and nothing is saved.
  app$wait_for_js("(document.querySelector('.colette-editor textarea') || {value: ''}).value.includes('Tightened the gears')")
  app$wait_for_idle()
  expect_equal(step(), "write")
  expect_match(editor(), "## engine\n\n1 pull request opened.", fixed = TRUE)
  expect_false(read_page(j, today)$exists)
  expect_equal(answers(j, today), rep("They were loose.", 3))

  type(sub("Tightened the gears", "I tightened the gears", editor()))
  app$click("publish")
  app$wait_for_js("document.getElementById('publish_now') !== null")
  app$wait_for_idle()
  app$set_inputs(publish_edited = today)
  app$click("publish_now")
  app$wait_for_idle(duration = 1500)
  git(remote$other, "pull", "--quiet")
  path <- page_path(j, today)
  published <- read_text(file.path(remote$other, path))
  expect_match(published, "I tightened the gears", fixed = TRUE)
  expect_match(published, "edited by [Ada](https://github.com/ada)", fixed = TRUE)
  expect_true(file.exists(file.path(remote$other, dirname(path), "activity.png")))
  expect_equal(nrow(git_changes(j$root)), 0L)
})

test_that("saving never replaces a file that changed, and says so", {
  j <- local_journal()
  the_day <- format(journal_today(j))
  write_page(j, the_day, "# one")
  shiny::testServer(app_server(j, NULL, fake_github()), {
    load <- state$load
    session$setInputs(typed = list(load = load, text = "# mine"))
    expect_true(is_dirty())
    expect_equal(read_unsaved(j, the_day)$text, "# mine")
    # A change sent by the text box of another page is not for this one.
    session$setInputs(typed = list(load = load - 1L, text = "# other page"))
    expect_equal(state$text, "# mine")

    cat("# theirs\n", file = file.path(j$root, page_path(j, the_day)))
    session$setInputs(save = 1)
    expect_equal(read_page(j, the_day)$text, "# theirs\n")
    expect_equal(state$text, "# mine")
    session$setInputs(take_mine = 1)
    expect_equal(read_page(j, the_day)$text, "# mine\n")
    expect_false(is_dirty())
    expect_null(read_unsaved(j, the_day))
  })
})

test_that("a restart finds unsaved text, and still notices that the file changed", {
  j <- local_journal()
  the_day <- format(journal_today(j))
  page <- write_page(j, the_day, "# one")
  keep_unsaved(j, the_day, "# mine", page$hash)
  write_page(j, the_day, "# theirs", page$hash)
  shiny::testServer(app_server(j, NULL, fake_github()), {
    expect_equal(state$text, "# mine")
    expect_equal(state$step, "write")
    session$setInputs(save = 1)
    expect_equal(read_page(j, the_day)$text, "# theirs\n")
  })
})

test_that("an interview leads to the draft, and one that was left is found where it was", {
  j <- local_journal()
  the_day <- format(journal_today(j))
  shiny::testServer(app_server(j, author(), fake_github()), {
    settle(session, state)
    session$setInputs(interview_start = 1)
    settle(session, state)
    expect_equal(state$step, "look")
    expect_match(output$talk$html, "Question 1 of 3", fixed = TRUE)
    session$setInputs(interview_answer = 1)
    expect_equal(questions_asked(state$interview), 1L)
    session$setInputs(answer = "Half an")
  })
  shiny::testServer(app_server(j, author(), fake_github()), {
    settle(session, state)
    expect_equal(state$step, "look")
    session$setInputs(answer = "Because.", interview_answer = 1)
    settle(session, state)
    session$setInputs(answer = "So.", interview_end = 1)
    settle(session, state)
    expect_equal(answers(j, the_day), c("Because.", "So."))
    expect_equal(state$step, "write")
    # Back on the overview, what was said is there to read.
    expect_match(output$talk$html, "Because.", fixed = TRUE)
    expect_match(output$talk$html, 'data-turn="2"', fixed = TRUE)
    # The last question first.
    expect_lt(regexpr("So.", output$talk$html, fixed = TRUE), regexpr("Because.", output$talk$html, fixed = TRUE))
    expect_match(output$talk$html, "One more question", fixed = TRUE)
    # Changed in its box, an answer is kept, and the interview is not drawn again under the person typing.
    drawn <- output$talk$html
    session$setInputs(change_answer = list(turn = 4L, text = "So it goes."))
    expect_equal(answers(j, the_day)[2], "So it goes.")
    expect_identical(output$talk$html, drawn)
    expect_match(state$text, "Better.", fixed = TRUE)
    expect_null(state$draft)
    expect_false(read_page(j, the_day)$exists)
    session$setInputs(change_answer = list(turn = 2L, text = "No."))
    expect_equal(answers(j, the_day)[1], "No.")
  })
})

test_that("a model that fails loses nothing", {
  j <- local_journal()
  broken <- TRUE
  ai <- custom_ai(function(system, prompt, fields) {
    if (broken) stop("no more credit")
    if ("text" %in% names(fields)) writes("Better.") else asks("Why?", if ("needed" %in% names(fields)) FALSE)
  })
  shiny::testServer(app_server(j, ai, fake_github()), {
    settle(session, state)
    session$setInputs(interview_start = 1)
    settle(session, state)
    expect_match(output$talk$html, "Shall we go on", fixed = TRUE)
    broken <<- FALSE
    session$setInputs(interview_continue = 1)
    settle(session, state)
    expect_true(waiting_for_answer(state$interview))
    broken <<- TRUE
    session$setInputs(answer = "Because.", interview_end = 1)
    settle(session, state)
    expect_match(output$talk$html, "Draft from your answers", fixed = TRUE)
    broken <<- FALSE
    session$setInputs(draft_again = 1)
    settle(session, state)
    expect_match(state$text, "Better.", fixed = TRUE)
  })
})

test_that("a draft never replaces a text by itself", {
  j <- local_journal()
  the_day <- format(journal_today(j))
  write_page(j, the_day, entry(the_day))
  shiny::testServer(app_server(j, author(), fake_github()), {
    settle(session, state)
    session$setInputs(ask_draft = 1)
    settle(session, state)
    expect_true(state$draft$usable)
    expect_no_match(state$text, "Better")
    session$setInputs(typed = list(load = state$load, text = paste0(state$text, "\nMore")))
    session$setInputs(draft_use = 1)
    expect_match(state$text, "More")
    expect_no_match(state$text, "Better")

    session$setInputs(ask_draft = 2)
    settle(session, state)
    session$setInputs(draft_use = 2)
    expect_match(state$text, "Better")
    expect_no_match(read_page(j, the_day)$text, "Better")
    # Discarded, then saved with other changes: no credit.
    session$setInputs(revert_now = 1)
    session$setInputs(typed = list(load = state$load, text = paste0(state$text, "\nMine.")))
    session$setInputs(save = 1)
    expect_false(was_drafted(j, the_day))
    session$setInputs(ask_draft = 3)
    settle(session, state)
    session$setInputs(draft_use = 3)
  })
  # Used, and left unsaved until the application is opened again.
  shiny::testServer(app_server(j, author(), fake_github()), {
    session$setInputs(save = 1)
    expect_true(was_drafted(j, the_day))
  })
})

test_that("a page is written when GitHub cannot be reached, and without AI", {
  j <- local_journal()
  shiny::testServer(app_server(j, NULL, function(...) stop("offline")), {
    settle(session, state)
    expect_match(output$notice$html, "could not be read.*offline")
    expect_no_match(output$look$html, "interview_start")
    session$setInputs(start_writing = 1)
    expect_match(state$text, "## summary", fixed = TRUE)
    session$setInputs(save = 1)
    expect_true(read_page(j, state$period)$exists)
  })
})

test_that("only the page one stays on is read from GitHub", {
  j <- local_journal()
  the_day <- format(journal_today(j))
  before <- format(journal_today(j) - 1)
  shiny::testServer(app_server(j, NULL, fake_github()), {
    session$setInputs(go = before)
    settle(session, state)
    expect_false(is.null(read_activity(j, before)))
    expect_null(read_activity(j, the_day))
    # A day that has not come is refused, and the page stays.
    session$setInputs(go = format(journal_today(j) + 1))
    expect_equal(state$period, before)
  })
})

test_that("a month goes through the same steps, and back to its day", {
  j <- local_journal()
  the_day <- format(journal_today(j))
  month <- month_of(the_day)
  write_page(j, the_day, entry(the_day))
  github <- fake_github(prs = list(gh_item("ada/engine", 1, "Gears", paste0(the_day, "T00:30:00Z"))))
  refresh_activity(j, the_day, github)
  shiny::testServer(app_server(j, author(), github), {
    session$setInputs(go = month)
    settle(session, state)
    expect_equal(state$step, "look")
    expect_match(output$look$html, "Worked on the engine.", fixed = TRUE)
    expect_match(output$look$html, "data:image/png", fixed = TRUE)
    expect_match(output$page_header$html, the_day, fixed = TRUE)
    session$setInputs(interview_start = 1)
    settle(session, state)
    session$setInputs(answer = "One idea.", interview_end = 1)
    settle(session, state)
    expect_match(state$text, "Better.\n\n## Activity", fixed = TRUE)
    expect_match(state$text, "Worked on the engine.", fixed = TRUE)
    expect_false(read_page(j, month)$exists)
  })
})

test_that("a journal that became public is told at once, even when nothing is to be collected", {
  j <- local_journal(git = TRUE)
  local_remote(j)
  today <- format(journal_today(j))
  refresh_activity(j, today, fake_github(private = "ada/log"))
  shiny::testServer(app_server(j, NULL, fake_github()), {
    settle(session, state)
    expect_match(output$exposed$html, "whole history")
    expect_match(output$journal_name$html, "Public")
    session$setInputs(accept_public = 1)
    settle(session, state)
    expect_false(is_exposed(j))
  })
})

test_that("a journal that becomes public while it is open stops the interview, and says so", {
  j <- local_journal(git = TRUE)
  local_remote(j)
  private <- fake_github(private = "ada/log")
  public <- fake_github()
  open <- FALSE
  api <- function(...) if (open) public(...) else private(...)
  shiny::testServer(app_server(j, author(), api), {
    settle(session, state)
    open <<- TRUE
    session$setInputs(interview_start = 1)
    settle(session, state)
    expect_equal(questions_asked(state$interview), 0L)
    expect_match(output$exposed$html, "whole history")
    session$setInputs(accept_public = 1)
    settle(session, state)
    session$setInputs(interview_continue = 1)
    settle(session, state)
    expect_equal(questions_asked(state$interview), 1L)
  })
})

test_that("the ad that Colette chose is kept with the draft, when the page is saved", {
  j <- local_journal(list(ads = list(file = "ads.yml")))
  writeLines(c("ads:", "  - id: engine", "    title: The engine"), file.path(j$root, "ads.yml"))
  the_day <- format(journal_today(j))
  ai <- custom_ai(function(system, prompt, fields) {
    if ("text" %in% names(fields)) c(writes("Better."), list(ad = "engine")) else asks("Why?", if ("needed" %in% names(fields)) FALSE)
  })
  shiny::testServer(app_server(j, ai, fake_github()), {
    settle(session, state)
    session$setInputs(ask_draft = 1)
    settle(session, state)
    expect_match(state$text, "Better")
    expect_null(yaml::read_yaml(file.path(j$root, "ads.yml"))$pages)
    session$setInputs(save = 1)
    expect_equal(yaml::read_yaml(file.path(j$root, "ads.yml"))$pages[[the_day]], "engine")
  })
})

test_that("a month open shows the months of its year, and the days otherwise", {
  html <- as.character(calendar_ui("2026-11", "2026-11", c("2026-10", "2026-11"), "2026-09", as.Date("2026-12-18")))
  expect_match(html, "November 2026, has a page", fixed = TRUE)
  expect_match(html, "September 2026, not saved", fixed = TRUE)
  expect_match(html, "Next year", fixed = TRUE)
  expect_match(html, "2025-11", fixed = TRUE)
  expect_no_match(html, "Mo</span>", fixed = TRUE)
  expect_match(html, 'aria-current="date"[^>]*>Nov<')
  expect_equal(lengths(regmatches(html, gregexpr("disabled", html))), 0)
  later <- as.character(calendar_ui("2027-01", "2027-01", character(), character(), as.Date("2026-12-18")))
  expect_equal(lengths(regmatches(later, gregexpr("disabled", later))), 12)
  days <- as.character(calendar_ui("2026-11", "2026-11-03", character(), character(), as.Date("2026-12-18")))
  expect_match(days, "Mo</span>", fixed = TRUE)
})

test_that("the Publish button says what waits to be published", {
  expect_equal(pending_publication(NULL)$count, 0L)
  plan <- list(files = data.frame(publish = c(TRUE, TRUE, FALSE)), commits = c("abc"))
  expect_equal(pending_publication(plan), list(count = 3L, text = "2 files to publish, 1 commit not pushed"))
  quiet <- pending_publication(list(files = data.frame(publish = FALSE), commits = character()))
  expect_equal(quiet, list(count = 0L, text = "Nothing is waiting to be published."))
  html <- as.character(publish_button(pending_publication(plan), "btn-sm"))
  expect_match(html, "badge", fixed = TRUE)
  expect_match(html, 'title="2 files to publish, 1 commit not pushed"', fixed = TRUE)
})

test_that("what was said stays in sight while Colette thinks, to read only", {
  interview <- list(period = "2026-12-10", finished = FALSE, turns = list(
    list(speaker = "colette", text = "Why gears?"), list(speaker = "author", text = "They were loose.", on = "2026-12-10")
  ))
  html <- as.character(talk_view(interview, TRUE, "Colette is thinking\u2026"))
  expect_match(html, "Colette is thinking", fixed = TRUE)
  expect_match(html, "They were loose.", fixed = TRUE)
  expect_match(html, "readonly", fixed = TRUE)
  expect_no_match(as.character(talk_view(interview, TRUE, "")), "readonly", fixed = TRUE)
  interview$turns <- c(interview$turns, list(list(speaker = "colette", text = "What next?"), list(speaker = "author", text = "", on = "2026-12-10")))
  expect_no_match(as.character(talk_view(interview, TRUE, "")), "What next?", fixed = TRUE)
})

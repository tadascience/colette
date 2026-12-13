# In a real browser, on a journal with a remote. The model and GitHub are fakes.
test_that("a day is written, left, found again, interviewed, drafted and published", {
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
  withr::local_envvar(TEST_JOURNAL = j$root, TEST_DAY = yesterday, TEST_SOURCE = source %||% "")
  app <- shinytest2::AppDriver$new(test_path("app"), load_timeout = 60000, timeout = 20000)

  # A first visit starts with the tour, which goes through its steps, and back to where one was.
  app$wait_for_js("document.getElementById('tour').open")
  for (step in tour_steps()) {
    expect_equal(app$get_js("document.querySelector('#tour .step:not([hidden]) h2').textContent"), step$title)
    expect_equal(app$get_js("document.getElementById('tour').classList.contains('centred')"), is.null(step$at))
    app$run_js("document.querySelector('#tour [data-move=\"1\"]').click()")
    app$wait_for_idle()
  }
  expect_false(app$get_js("document.getElementById('tour').open"))
  expect_equal(app$get_value(input = "tab"), "interview")
  withr::defer(app$stop())
  go <- function(day, tab = "write") {
    app$run_js(sprintf("Shiny.setInputValue('go', '%s', {priority: 'event'})", day))
    app$wait_for_idle()
    # A day opens on what happened in it.
    expect_equal(app$get_value(input = "tab"), "interview")
    app$set_inputs(tab = tab)
    app$wait_for_idle()
  }
  editor <- function() app$get_js("document.querySelector('.colette-editor textarea').value")
  type <- function(text) {
    app$run_js(sprintf(
      "var t = document.querySelector('.colette-editor textarea'); t.value = %s; t.dispatchEvent(new Event('input', {bubbles: true}));",
      jsonlite::toJSON(text, auto_unbox = TRUE)
    ))
  }

  go(yesterday)
  expect_match(editor(), "Old summary.", fixed = TRUE)
  # Typed, and left at once: the text is found again, and the file is as it was.
  mine <- entry(yesterday, "Old summary.\n\nI was tired.")
  type(mine)
  go(today)
  expect_equal(editor(), "")
  go(yesterday)
  expect_equal(trimws(editor()), mine)
  expect_no_match(read_page(j, yesterday)$text, "tired")
  app$click("save")
  app$wait_for_idle()
  expect_match(read_page(j, yesterday)$text, "tired")

  # Nobody asked: choosing the day was enough.
  go(yesterday, "activity")
  app$wait_for_js("document.getElementById('activity').textContent.includes('Gears')")

  app$set_inputs(tab = "interview")
  app$wait_for_js("document.querySelector('#interview_graph img') !== null")
  app$set_window_size(1280, 720)
  # Everything is on the screen, from the first question to the summary.
  fits <- function(id) app$get_js(sprintf(
    "(() => { const box = document.getElementById('%s').getBoundingClientRect(); return box.height > 0 && box.top >= 0 && box.bottom <= window.innerHeight; })()", id
  ))
  app$wait_for_idle()
  expect_true(fits("interview_start"))
  app$click("interview_start")
  app$wait_for_js("document.getElementById('answer') !== null")
  app$wait_for_idle()
  expect_match(app$get_text("#interview"), "Why gears?", fixed = TRUE)
  # The day stays in sight.
  expect_true(app$get_js("document.querySelector('#interview_graph img').getBoundingClientRect().height >= 100"))
  expect_true(fits("interview_answer"))
  expect_equal(app$get_js("document.activeElement.id"), "answer")
  app$set_inputs(answer_mark = "public")
  # Typed, and sent from the keyboard at once.
  app$run_js(paste(
    "var a = document.getElementById('answer'); a.focus(); document.execCommand('insertText', false, 'They were loose.');",
    "a.dispatchEvent(new KeyboardEvent('keydown', {key: 'Enter', ctrlKey: true, bubbles: true}));"
  ))
  app$wait_for_js("document.getElementById('summary') !== null")
  app$wait_for_idle()
  expect_equal(app$get_value(input = "summary"), "You tightened the gears.")
  expect_true(fits("summary_agree"))
  app$set_inputs(summary = "You tightened the gears, which were loose.")
  app$click("summary_agree")
  app$wait_for_js("document.getElementById('draft_entry') !== null")
  expect_equal(public_passages(j, yesterday)$answer, "They were loose.")
  expect_match(app$get_text("#interview"), "which were loose", fixed = TRUE)
  expect_match(app$get_text("body"), "No entry is written or published yet", fixed = TRUE)

  # This draft drops a paragraph of the author's: it is shown, and cannot be used.
  app$set_inputs(tab = "write")
  app$click("ask_summary")
  app$wait_for_idle()
  expect_match(app$get_text("#draft"), "own words")
  expect_null(app$get_html("#draft_use"))

  app$click("publish")
  app$wait_for_idle()
  path <- paste0(format(as.Date(yesterday), "%Y/%m/"), yesterday, ".md")
  app$set_inputs(publish_edited = path)
  app$click("publish_now")
  app$wait_for_idle(duration = 1500)
  git(remote$other, "pull", "--quiet")
  published <- read_text(file.path(remote$other, path))
  expect_match(published, "edited by [Ada](https://github.com/ada)", fixed = TRUE)
  expect_true(file.exists(file.path(remote$other, dirname(path), "activity.png")))
  expect_equal(nrow(git_changes(j$root)), 0L)
})

test_that("saving never replaces a file that changed, and says so", {
  j <- local_journal()
  the_day <- format(journal_today(j))
  write_page(j, the_day, "# one")
  shiny::testServer(app_server(j, NULL, fake_github()), {
    session$setInputs(tab = "write")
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
    session$setInputs(save = 1)
    expect_equal(read_page(j, the_day)$text, "# theirs\n")
  })
})

test_that("a draft is dropped when the text changed or the page is another", {
  j <- local_journal()
  the_day <- format(journal_today(j))
  write_page(j, the_day, entry(the_day))
  keep_activity(j, new_activity(), the_day, the_day)
  ai <- custom_ai(function(...) list(text = "Better.", note = "x"))
  shiny::testServer(app_server(j, ai, fake_github()), {
    session$setInputs(ask_summary = 1)
    for (i in 1:20) if (is.null(state$draft)) { later::run_now(0.1); session$flushReact() }
    expect_true(state$draft$usable)
    session$setInputs(typed = list(load = state$load, text = paste0(state$text, "\nMore")))
    session$setInputs(draft_use = 1)
    expect_match(state$text, "More")
    expect_no_match(state$text, "Better")
    expect_no_match(read_page(j, the_day)$text, "Better")
  })
})

test_that("a day is started when GitHub cannot be reached", {
  j <- local_journal()
  shiny::testServer(app_server(j, NULL, function(...) stop("offline")), {
    session$setInputs(refresh = 1)
    expect_null(read_activity(j, state$period))
    session$setInputs(scaffold = 1)
    expect_match(state$text, "## summary", fixed = TRUE)
    session$setInputs(save = 1)
    expect_true(read_page(j, state$period)$exists)
  })
})

test_that("a month is gathered, started, and left for the day it came from", {
  j <- local_journal()
  the_day <- format(journal_today(j))
  month <- month_of(the_day)
  write_page(j, the_day, entry(the_day))
  shiny::testServer(app_server(j, NULL, fake_github()), {
    session$setInputs(go = month)
    expect_match(output$activity$html, "Worked on the engine.", fixed = TRUE)
    expect_match(output$page_header$html, the_day, fixed = TRUE)
    session$setInputs(refresh = 1)
    expect_match(output$activity$html, "GitHub checked from", fixed = TRUE)
    session$setInputs(scaffold = 1)
    expect_match(state$text, "Worked on the engine.", fixed = TRUE)
    expect_false(read_page(j, month)$exists)
    text <- state$text
    session$setInputs(scaffold = 2)
    expect_equal(state$text, text)
  })
})

test_that("Colette is credited in the commit of a page that used a draft, and only there", {
  credit <- "Colette <colette@example.org>"
  j <- local_journal(list(editorial = list(co_author = credit)), git = TRUE)
  local_remote(j)
  the_day <- format(journal_today(j))
  write_page(j, the_day, entry(the_day))
  keep_activity(j, new_activity(), the_day, the_day)
  message <- function() paste(git_lines(j$root, "log", "-1", "--format=%B"), collapse = "\n")
  publish_journal(j)
  expect_no_match(message(), "Co-authored-by")
  ai <- custom_ai(function(...) list(text = "Better.", note = "x"))
  use_draft <- function(state, session) {
    for (i in 1:20) if (is.null(state$draft)) { later::run_now(0.1); session$flushReact() }
    session$setInputs(draft_use = stats::runif(1))
  }
  # Used, then discarded.
  shiny::testServer(app_server(j, ai, fake_github()), {
    session$setInputs(ask_summary = 1)
    use_draft(state, session)
    expect_match(state$text, "Better.", fixed = TRUE)
    session$setInputs(revert_now = 1)
    session$setInputs(typed = list(load = state$load, text = paste0(state$text, "\nMine.")))
    session$setInputs(save = 1)
    expect_false(was_drafted(j, the_day))
  })
  # Used, and left unsaved until the application is opened again.
  shiny::testServer(app_server(j, ai, fake_github()), {
    session$setInputs(ask_summary = 1)
    use_draft(state, session)
  })
  shiny::testServer(app_server(j, ai, fake_github()), {
    session$setInputs(save = 1)
    expect_true(was_drafted(j, the_day))
  })
  publish_journal(j)
  expect_match(message(), paste0("Co-authored-by: ", credit), fixed = TRUE)
  page <- read_page(j, the_day)
  write_page(j, the_day, paste0(page$text, "\nMore."), page$hash)
  publish_journal(j)
  expect_no_match(message(), "Co-authored-by")
})

test_that("a journal that follows no repository misses no activity", {
  j <- create_journal(file.path(local_journal()$root, "notes"), "ada", character(), timezone = "UTC", git = FALSE)
  today <- format(journal_today(j))
  expect_null(activity_gap(j, today))
  expect_null(activity_gap(j, substr(today, 1, 7)))
  page <- write_page(j, today, entry(today))
  expect_equal(redraw_graphs(j, page$path), list(files = character(), problems = character()))
  expect_no_match(as.character(htmltools::renderTags(app_ui(j))$html), 'id="refresh"')
  expect_match(as.character(activity_view(j, NULL)), "follows no repository")
  # Asked by name, it still says why.
  expect_error(collect_activity(j, today, api = fake_github()), "lists no repository")
})

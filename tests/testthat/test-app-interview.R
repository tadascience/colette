settle <- function(session, state, done = function() !state$thinking) {
  for (i in 1:60) {
    if (done()) break
    later::run_now(0.1)
    session$flushReact()
  }
  expect_true(done())
  # What is shown follows a moment later.
  for (i in 1:3) {
    later::run_now(0.02)
    session$flushReact()
  }
}

# Colette asks, closes, sums up, and writes notes. `seen` has the prompts, by what was asked for.
colette_for <- function(questions = 1L) {
  seen <- new.env()
  asked <- 0L
  ai <- custom_ai(function(system, prompt, fields) {
    what <- names(fields)[1]
    seen[[what]] <- c(seen[[what]], prompt)
    if (what == "message") asked <<- asked + 1L
    switch(what,
      message = list(message = paste0("Question ", asked, "?"), finished = asked > questions),
      summary = list(summary = "You fixed the gears."), list(interpretation = "Care.", later = "- Gears")
    )
  })
  list(ai = ai, seen = seen)
}

test_that("choosing a day is enough to see what happened in it", {
  j <- local_journal()
  the_day <- format(journal_today(j))
  before <- format(journal_today(j) - 1)
  calls <- 0L
  github <- fake_github(prs = list(
    gh_item("ada/engine", 1, "Gears", paste0(before, "T09:00:00Z")), gh_item("lab/x", 2, "Late", paste0(the_day, "T00:10:00Z"))
  ))
  # Time goes on when the test says so.
  waiting <- list()
  local_mocked_bindings(later = function(func, delay = 0, loop = NULL) waiting <<- c(waiting, func), .package = "later")
  pass <- function(session) {
    now <- waiting
    waiting <<- list()
    for (f in now) f()
    session$flushReact()
  }
  shiny::testServer(app_server(j, NULL, function(...) { calls <<- calls + 1L; github(...) }), {
    # The page is shown first. Only the day one stays on is read.
    expect_equal(calls, 0L)
    expect_match(output$interview_gaps$html, "looking at what you did")
    session$setInputs(go = before)
    for (i in 1:5) pass(session)
    expect_null(state$looking)
    expect_null(read_activity(j, the_day))
    expect_match(output$interview_graph$html, "data:image/png.*1 PR opened, in 1 repository.")
    expect_null(output$interview_gaps)
    # Known by now.
    n <- calls
    session$setInputs(go = before)
    expect_null(state$looking)
    expect_equal(calls, n)
  })
})

test_that("a day that cannot be read is told all the same", {
  j <- local_journal()
  shiny::testServer(app_server(j, colette_for()$ai, function(...) stop("offline")), {
    expect_match(output$interview$html, "disabled.*interview_start|interview_start.*disabled")
    settle(session, state, function() is.null(state$looking))
    expect_match(output$interview_gaps$html, "offline")
    expect_match(output$interview_gaps$html, "Try again")
    session$setInputs(interview_start = 1)
    settle(session, state)
    expect_match(output$interview$html, "Question 1?", fixed = TRUE)
  })
})

test_that("looking at a past day does not change what the journal says of it", {
  j <- local_journal()
  github <- fake_github(prs = list(gh_item("ada/engine", 1, "Gears", "2026-12-08T09:00:00Z")))
  refresh_activity(j, "2026-12-10", fake_github())
  files <- file.path(j$root, unlist(activity_files("2026-12-10")))
  as_they_were <- lapply(files, read_text)
  # In the middle of the files, and before they start.
  for (date in c("2026-12-10", "2026-12-08")) if (date != "2026-12-10") look_up_day(j, date, github)
  expect_equal(lapply(files, read_text), as_they_were)
  expect_equal(nrow(read_activity(j, "2026-12-08")), 1L)
  # Where they stop, they go on.
  look_up_day(j, "2026-12-11", github)
  expect_equal(read_counts(j, "2026/12/github-events.csv")$day, 10:11)
})

test_that("the question is alone, then Colette tells back what they understood", {
  j <- local_journal()
  colette <- colette_for(2L)
  shiny::testServer(app_server(j, colette$ai, fake_github()), {
    settle(session, state, function() is.null(state$looking))
    session$setInputs(interview_start = 1)
    settle(session, state)
    expect_null(output$interview_graph)
    expect_match(output$interview$html, "Question 1, of 8 at most", fixed = TRUE)
    session$setInputs(answer = "They were loose.", answer_mark = "public", interview_answer = 1)
    settle(session, state)
    # Neither the first question nor its answer is left on the screen.
    expect_match(output$interview$html, "Question 2?", fixed = TRUE)
    expect_no_match(output$interview$html, "Question 1|loose")
    expect_match(paste(output$conversation$html), "loose")

    # Typed, then left for another day, and found again.
    session$setInputs(answer = "It was lo")
    here <- state$period
    session$setInputs(go = format(as.Date(here) - 1))
    session$setInputs(go = here)
    expect_match(output$interview$html, "It was lo", fixed = TRUE)

    # Ended in the middle of an answer: it is kept.
    session$setInputs(answer = "It was long.", answer_mark = "me", interview_end = 1)
    settle(session, state)
    expect_match(output$interview$html, "You fixed the gears.", fixed = TRUE)
    expect_match(output$interview$html, "You gave 2 answers: 1 public and 1 for you only.", fixed = TRUE)
    expect_match(colette$seen$summary, "It was long.", fixed = TRUE)
    expect_null(colette$seen$interpretation)

    session$setInputs(summary = "You tightened the gears.", summary_agree = 1)
    settle(session, state)
    expect_true(state$interview$recorded)
    expect_match(output$interview$html, "You tightened the gears.", fixed = TRUE)
    expect_match(output$interview$html, "Draft the entry", fixed = TRUE)
    expect_equal(public_passages(j, here)$answer, "They were loose.")
  })
})

test_that("an answer taken off the record at the end takes the summary with it", {
  j <- local_journal()
  shiny::testServer(app_server(j, colette_for()$ai, fake_github()), {
    settle(session, state, function() is.null(state$looking))
    session$setInputs(interview_start = 1)
    settle(session, state)
    session$setInputs(answer = "They were loose.", answer_mark = "public", interview_answer = 1)
    settle(session, state)
    session$setInputs(summary = "You fixed the loose gears.")
    session$setInputs(remark = list(turn = 2L, mark = "off-record"))
    expect_no_match(output$interview$html, "fixed")
    session$setInputs(summary_agree = 1)
    expect_false(state$interview$recorded)
    session$setInputs(remark = list(turn = 2L, mark = "public"))
    session$setInputs(interview_summary = 1)
    settle(session, state)
    # Not what was typed over the one before.
    expect_no_match(output$interview$html, "loose")
  })
})

test_that("a summary that fails does not hold the interview back", {
  j <- local_journal()
  ai <- custom_ai(function(system, prompt, fields) {
    if ("summary" %in% names(fields)) stop("no more credit")
    if ("later" %in% names(fields)) list(interpretation = "Care.", later = "- x") else list(message = "Why?", finished = FALSE)
  })
  shiny::testServer(app_server(j, ai, fake_github()), {
    settle(session, state, function() is.null(state$looking))
    session$setInputs(interview_start = 1)
    settle(session, state)
    session$setInputs(answer = "Because.", answer_mark = "public", interview_end = 1)
    settle(session, state)
    expect_match(output$interview$html, "Summarise it first", fixed = TRUE)
    session$setInputs(interview_record = 1)
    settle(session, state)
    expect_true(state$interview$recorded)
  })
})

test_that("the day is shown in all the journals of the interview, and each is written from itself", {
  day <- "2026-12-10"
  open <- local_journal(config = list(visibility = "public", graphs = list(workstreams = list(
    list(name = "Engines", colour = "#036853", repos = list("ada/engine"))
  ))))
  home <- Sys.getenv("COLETTE_HOME")
  mine <- local_journal(config = list(visibility = "private"))
  withr::local_envvar(COLETTE_HOME = home)
  event <- function(repo, number) new_activity(day, "10:00", repo, "pr_opened", number, "x", paste0("https://github.com/", repo, number), "ada")
  keep_activity(open, event("ada/engine", 1L), day, day)
  keep_activity(mine, rbind(event("ada/engine", 1L), event("lab/secret", 2L)), day, day)
  whole <- day_timeline(mine, day, list(open))
  expect_setequal(whole$repos, c("ada/engine", "lab/secret"))
  # Followed by both, counted once, in the colour of the one that has one.
  expect_equal(nrow(whole$activity), 2L)
  expect_equal(as.character(whole$dots$workstream[whole$dots$repo == "ada/engine"]), "Engines")
  expect_equal(day_totals(whole), "2 PRs opened, in 2 repositories.")
  expect_equal(day_timeline(open, day)$repos, "ada/engine")
})

test_that("several journals ask GitHub each thing once, and keep only what is theirs", {
  closed <- local_journal(config = list(visibility = "private"))
  open <- local_journal(config = list(visibility = "public"))
  calls <- character()
  github <- fake_github(prs = list(gh_item("lab/secret", 1, "Plans", "2026-12-10T09:00:00Z")), private = "lab/secret")
  once <- asking_once(function(endpoint, ...) { calls <<- c(calls, endpoint); github(endpoint, ...) })
  expect_equal(nrow(look_up_day(closed, "2026-12-10", once)), 1L)
  n <- length(calls)
  expect_equal(nrow(look_up_day(open, "2026-12-10", once)), 0L)
  # Only whether the repository is private, which the other had no need to ask.
  expect_equal(calls[-seq_len(n)], "GET /repos/lab/secret")
})

test_that("an address may name the day, and only one that came", {
  expect_equal(asked_day("?journal=x&day=2026-12-10", "2026-12-13"), "2026-12-10")
  for (search in list("", NULL, "?day=2026-12-14", "?day=2026-12", "?day=x")) expect_equal(asked_day(search, "2026-12-13"), "2026-12-13")
})

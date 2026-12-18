day <- "2026-12-10"
with_activity <- function(journal) {
  refresh_activity(journal, day, fake_github(prs = list(gh_item("ada/engine", 1, "Gears", "2026-12-10T09:00:00Z"))))
  journal
}

test_that("an interview is saved after each turn, and resumed from its file", {
  j <- with_activity(local_journal())
  ai <- scripted_ai(asks("Why gears?"), asks("What was hard?"), asks("What next?"), asks("none", FALSE))
  expect_null(read_interview(j, day))
  iv <- ask_question(j, start_interview(j, day), ai)
  expect_error(ask_question(j, iv, ai), "no answer yet")
  iv <- give_answer(j, iv, " They were loose. ")
  expect_equal(read_interview(j, day), iv)
  iv <- ask_question(j, read_interview(j, day), ai)
  expect_match(ai$seen$requests[[2]]$prompt, "**Ada** (said on", fixed = TRUE)
  expect_match(ai$seen$requests[[2]]$prompt, "They were loose.", fixed = TRUE)
  expect_match(ai$seen$requests[[2]]$prompt, "Gears", fixed = TRUE)
  # Skipped, which is not an answer, and closes its subject.
  iv <- ask_question(j, give_answer(j, iv), ai)
  expect_match(ai$seen$requests[[3]]$prompt, "(skipped: leave this subject alone)", fixed = TRUE)
  expect_match(ai$seen$requests[[3]]$system, "Never come back to it, neither in other words nor from another angle", fixed = TRUE)
  iv <- give_answer(j, iv, "Belts.")
  expect_false(iv$finished)
  expect_equal(answers(j, day), c("They were loose.", "Belts."))
  # A fourth only when it is needed. No closing words are kept.
  iv <- ask_question(j, iv, ai)
  expect_true(iv$finished)
  expect_equal(questions_asked(iv), 3L)
  expect_equal(names(ai$seen$requests[[4]]$fields), c("question", "needed"))
})

test_that("an interview ends with its fourth answer, without asking a model", {
  j <- local_journal()
  iv <- start_interview(j, day)
  ai <- custom_ai(function(...) asks("And then?", TRUE))
  for (i in 1:4) {
    expect_false(iv$finished)
    iv <- give_answer(j, ask_question(j, iv, ai), "Yes.")
  }
  expect_true(iv$finished)
  expect_error(question_request(j, iv), "finished")
})

test_that("one more question is asked when asked for, and the interview ends again after its answer", {
  j <- local_journal()
  ai <- custom_ai(function(...) asks("And then?", TRUE))
  iv <- start_interview(j, day)
  for (i in 1:4) iv <- give_answer(j, ask_question(j, iv, ai), "Yes.")
  expect_true(iv$finished)
  expect_error(one_more_question(j, start_interview(j, "2026-12-11")), "not over")
  iv <- one_more_question(j, iv)
  expect_false(iv$finished)
  expect_equal(read_interview(j, day)$wanted, 5L)
  request <- question_request(j, iv)
  # Asked for: the model asks it, and is not asked whether it is needed.
  expect_equal(names(request$fields), "question")
  expect_match(request$prompt, "Ask question 5, the one more they asked for.", fixed = TRUE)
  expect_match(request$system, "asked you for one more question", fixed = TRUE)
  iv <- give_answer(j, ask_question(j, iv, ai), "Still yes.")
  expect_true(iv$finished)
  expect_equal(questions_asked(iv), 5L)
})

test_that("questions are about what GitHub does not say, and never general", {
  j <- with_activity(local_journal())
  system <- question_request(j, start_interview(j, day))$system
  expect_match(system, "what GitHub cannot tell: why, what was decided", fixed = TRUE)
  expect_match(system, "Never ask a general question, such as whether they want to add something", fixed = TRUE)
  expect_match(system, "come before anything said above", fixed = TRUE)
  expect_match(system, "look back at a day", fixed = TRUE)
  today <- format(journal_today(j))
  now <- start_interview(j, today)
  expect_no_match(question_request(j, now)$system, "look back")
})

test_that("an answer is changed, or taken back", {
  j <- local_journal()
  iv <- give_answer(j, ask_question(j, start_interview(j, day), scripted_ai(asks("Why?"))), "Bob is leaving.")
  iv <- change_answer(j, iv, 2, "A change of plan.")
  expect_equal(answers(j, day), "A change of plan.")
  expect_no_match(transcript(j, iv), "Bob")
  iv <- change_answer(j, iv, 2, "")
  expect_length(answers(j, day), 0L)
  expect_error(change_answer(j, iv, 1, "x"), "not an answer")
})

test_that("starting over keeps the one before, and does not use it", {
  j <- local_journal()
  give_answer(j, ask_question(j, start_interview(j, day), scripted_ai(asks("Why?"))), "Because.")
  expect_error(start_interview(j, day), "already")
  start_interview(j, day, again = TRUE)
  expect_length(answers(j, day), 0L)
  expect_length(list.files(file.path(j$data, "interviews")), 2L)
})

test_that("an interview stays out of the journal", {
  j <- local_journal(git = TRUE)
  end_interview(j, give_answer(j, ask_question(j, start_interview(j, day), scripted_ai(asks("Why?"))), "Because."))
  expect_equal(nrow(git_changes(j$root)), 0L)
})

test_that("Colette reads the last entries, and the last one about each repository of the day", {
  j <- with_activity(local_journal())
  for (d in c("2026-11-02", "2026-11-03", "2026-12-08", "2026-12-09")) write_page(j, d, "# x\n\nNothing about it.")
  write_page(j, "2026-11-04", "# x\n\nhttps://github.com/ada/engine/pull/1")
  write_page(j, "2026-12-11", "# later")
  expect_equal(related_entries(j, as.Date(day), "ada/engine"), c("2026/11/2026-11-04.md", "2026/12/2026-12-08.md", "2026/12/2026-12-09.md"))
  expect_length(related_entries(j, as.Date("2026-01-01"), "ada/engine"), 0L)
})

test_that("a month is talked about from its entries", {
  j <- local_journal()
  expect_error(question_request(j, start_interview(j, "2026-12")), "no entry")
  write_page(j, day, entry())
  request <- question_request(j, read_interview(j, "2026-12"))
  expect_match(request$prompt, "Fixed the gears", fixed = TRUE)
  expect_match(request$system, "what runs through the month", fixed = TRUE)
})

test_that("without a model, asking for one explains what to do", {
  j <- local_journal()
  expect_null(ai_provider(j))
  expect_error(ask_question(j, start_interview(j, day)), "No AI model")
  expect_error(check_reply(list(question = ""), list(fields = c(question = "string"))), "no usable")
})

test_that("ellmer is given what it needs", {
  skip_if_not_installed("ellmer")
  j <- local_journal(private = list(ai = list(model = "ollama/nothing")))
  expect_equal(ai_provider(j)$name, "ollama/nothing")
  expect_named(ellmer_type(c(question = "string", needed = "boolean"))@properties, c("question", "needed"))
})

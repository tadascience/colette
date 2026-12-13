day <- "2026-12-10"

ended <- function(j, ...) {
  interview <- start_interview(j, day)
  for (answer in list(...)) {
    interview$turns <- c(interview$turns, list(list(speaker = "colette", text = "Why?")))
    interview <- give_answer(j, interview, answer[1], answer[2])
  }
  end_interview(j, interview)
}

telling <- function(text) custom_ai(function(system, prompt, fields) {
  if (!identical(names(fields), "summary")) return(list(interpretation = "Care.", later = "- Gears"))
  list(summary = text)
})

test_that("a summary is agreed to or corrected, and the record says which", {
  here <- environment()
  record <- function(change) {
    j <- local_journal(env = here)
    interview <- summarise_interview(j, ended(j, c("They were loose.", "public")), telling("You fixed the gears."))
    expect_false(read_interview(j, interview$id)$summary$agreed)
    list(j = j, text = read_text(record_interview(j, change(j, interview), NULL)$path))
  }
  expect_match(record(function(j, i) i)$text, "Ada Lovelace, who has not agreed to it.*\n\nYou fixed the gears.", fixed = TRUE)
  expect_match(record(function(j, i) agree_summary(j, i))$text, "who agreed to it", fixed = TRUE)
  corrected <- record(function(j, i) agree_summary(j, i, "You tightened the gears."))
  expect_match(corrected$text, "who corrected it.*\n\nYou tightened the gears.", fixed = TRUE)
  # Colette's words are not the author's: no draft gets them as a passage, nor otherwise.
  expect_equal(public_passages(corrected$j, day)$answer, "They were loose.")
  expect_no_match(draft_request(corrected$j, day, "page", "Notes.")$prompt, "tightened")

  j <- local_journal()
  interview <- ended(j, c("They were loose.", "public"))
  expect_error(agree_summary(j, interview), "no summary")
  expect_error(agree_summary(j, summarise_interview(j, interview, telling("x")), " "), "empty")
})

test_that("the summary never tells what is off the record", {
  j <- local_journal()
  interview <- ended(j, c("It works.", "public"), c("Bob was rude.", "off-record"), c("I will rest.", "me"))
  request <- summary_request(j, interview)
  expect_no_match(request$prompt, "Bob")
  expect_match(request$prompt, "I will rest.", fixed = TRUE)
  interview <- summarise_interview(j, interview, telling("You said it works, and that you will rest."))
  expect_false(is.null(current_summary(read_interview(j, interview$id))))

  # Taken off the record afterwards: the summary told it.
  interview <- mark_answer(j, interview, 6L, "off-record")
  expect_null(current_summary(interview))
  expect_error(agree_summary(j, interview), "no summary")
  expect_no_match(record_request(j, interview)$prompt, "rest")
  text <- read_text(record_interview(j, interview, NULL)$path)
  expect_no_match(text, "rest|Bob|Summary")
  expect_no_match(read_text(interview_path(j, interview$id)), "rest|Bob")

  silent <- ended(j, c("Bob was rude.", "off-record"))
  expect_error(summary_request(j, silent), "off the record")
})

test_that("Colette's notes start from the summary that was agreed to", {
  j <- local_journal()
  interview <- summarise_interview(j, ended(j, c("They were loose.", "public")), telling("You fixed the gears."))
  expect_no_match(record_request(j, interview)$prompt, "fixed the gears")
  expect_match(record_request(j, agree_summary(j, interview, "You tightened them."))$prompt, "You tightened them.", fixed = TRUE)
})

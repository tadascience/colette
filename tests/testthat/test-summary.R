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
  # Colette's words are not the author's: they are not a passage.
  expect_equal(public_passages(corrected$j, day)$answer, "They were loose.")
  # The draft starts from what was agreed to, and from nothing else.
  request <- draft_request(corrected$j, day, "page", "")
  expect_match(request$prompt, "You tightened the gears.", fixed = TRUE)
  expect_match(request$system, "Never quote it", fixed = TRUE)
  draft <- receive_draft(corrected$j, day, "page", "", list(text = entry(), note = "x"))
  expect_match(draft$text, "an interview", fixed = TRUE)
  expect_false(receive_draft(corrected$j, day, "page", "", list(text = paste0(entry(), "\n\n> You tightened the gears."), note = "x"))$usable)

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

test_that("a summary reaches the draft only when it was agreed to, recorded, and held here", {
  here <- local_journal(config = list(visibility = "private"))
  home <- Sys.getenv("COLETTE_HOME")
  open <- local_journal(config = list(visibility = "public"))
  withr::local_envvar(COLETTE_HOME = home)
  yaml_path <- private_config_path(here$root)
  dir.create(dirname(yaml_path), recursive = TRUE, showWarnings = FALSE)
  yaml::write_yaml(list(interview = list(dispatch_to = list(open$root))), yaml_path)
  here <- journal(here$root)
  interview <- summarise_interview(here, ended(here, c("They were loose.", "me")), telling("You fixed the gears."))
  expect_length(agreed_summaries(here, day), 0L)
  interview <- agree_summary(here, interview)
  expect_length(agreed_summaries(here, day), 0L)
  record_interview(here, interview, NULL)
  expect_equal(agreed_summaries(here, day), "You fixed the gears.")
  expect_no_match(draft_request(open, day, "page", "# T\n\nNotes.")$prompt, "fixed the gears|loose")

  ignored <- local_journal()
  record_interview(ignored, summarise_interview(ignored, ended(ignored, c("Loose.", "public")), telling("You slept.")), NULL)
  expect_no_match(draft_request(ignored, day, "page", "")$prompt, "slept")
})

test_that("Colette's notes start from the summary that was agreed to", {
  j <- local_journal()
  interview <- summarise_interview(j, ended(j, c("They were loose.", "public")), telling("You fixed the gears."))
  expect_no_match(record_request(j, interview)$prompt, "fixed the gears")
  expect_match(record_request(j, agree_summary(j, interview, "You tightened them."))$prompt, "You tightened them.", fixed = TRUE)
})

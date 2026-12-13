day <- "2026-12-10"

# A model that says what it is told to, and remembers what it was asked.
scripted_ai <- function(...) {
  replies <- list(...)
  seen <- new.env()
  seen$requests <- list()
  ai <- custom_ai(function(system, prompt, fields) {
    seen$requests <- c(seen$requests, list(list(system = system, prompt = prompt)))
    replies[[length(seen$requests)]]
  }, "scripted")
  ai$seen <- seen
  ai
}
says <- function(message, finished = FALSE) list(message = message, finished = finished)

with_activity <- function(journal) {
  refresh_activity(journal, day, fake_github(prs = list(gh_item("ada/engine", 1, "Gears", "2026-12-10T09:00:00Z"))))
  journal
}

test_that("an interview is saved after each turn and resumed from its file", {
  j <- with_activity(local_journal())
  ai <- scripted_ai(says("Why gears?"), says("Anything else?"), says("Thanks.", TRUE))
  iv <- ask_question(j, start_interview(j, day), ai)
  expect_error(ask_question(j, iv, ai), "no answer yet")
  iv <- give_answer(j, iv, "They were loose.", "public")

  iv <- ask_question(j, read_interview(j, iv$id), ai)
  expect_match(ai$seen$requests[[2]]$prompt, "They were loose.", fixed = TRUE)
  expect_match(ai$seen$requests[[2]]$prompt, "Gears", fixed = TRUE)
  iv <- ask_question(j, give_answer(j, iv, "No."), ai)
  expect_true(iv$finished)
  expect_equal(iv$turns[[4]]$mark, "me")
  expect_equal(read_interview(j, iv$id), iv)
  expect_equal(list_interviews(j, day)$answers, 2L)
  expect_equal(start_interview(j, day)$id, "2026-12-10-daily-2")
})

test_that("an interview stops after a number of questions", {
  j <- local_journal()
  iv <- start_interview(j, day)
  ai <- custom_ai(function(...) says("And?"))
  for (i in seq_len(max_questions)) iv <- give_answer(j, ask_question(j, iv, ai), "Yes.")
  expect_match(question_request(j, iv)$prompt, "Close the interview now")
  expect_true(ask_question(j, iv, ai)$finished)
})

test_that("what is said off the record is nowhere afterwards", {
  j <- local_journal()
  ai <- scripted_ai(
    says("Why?"), says("So Bob is leaving. What next?"), says("Thanks.", TRUE),
    list(interpretation = "A change.", later = "- The change")
  )
  iv <- give_answer(j, ask_question(j, start_interview(j, day), ai), "Bob is leaving.", "off-record")
  iv <- give_answer(j, ask_question(j, iv, ai), "A new engine.", "public")
  iv <- ask_question(j, iv, ai)
  record <- record_interview(j, iv, ai)

  expect_no_match(ai$seen$requests[[4]]$prompt, "Bob")
  files <- list.files(j$data, recursive = TRUE, full.names = TRUE)
  expect_length(files, 3L)
  for (file in files) expect_no_match(read_text(file), "Bob")
  expect_match(read_text(record$path), "> A new engine.", fixed = TRUE)
  expect_equal(public_passages(j, day)$answer, "A new engine.")
  expect_error(record_interview(j, read_interview(j, iv$id), ai), "already has a record")
})

test_that("an interview can be recorded without a model", {
  j <- local_journal()
  iv <- give_answer(j, ask_question(j, start_interview(j, day), custom_ai(function(...) says("Why?"))), "Because.")
  expect_error(record_interview(j, iv, NULL), "not finished")
  record <- record_interview(j, end_interview(j, iv), NULL)
  expect_no_match(read_text(record$path), "interpretation")
  expect_equal(nrow(public_passages(j, day)), 0L)
})

test_that("the memory is pushed only when GitHub says that it is private", {
  memory <- withr::local_tempdir()
  j <- local_journal(private = list(memory = list(path = memory, commit = TRUE, push = TRUE)))
  git(memory, "init", "--quiet")
  bare <- withr::local_tempdir()
  git(bare, "init", "--quiet", "--bare")
  git(memory, "remote", "add", "origin", "https://github.com/ada/memory.git")
  git(memory, "config", paste0("url.", bare, ".pushInsteadOf"), "https://github.com/ada/memory.git")
  record <- function(api) {
    iv <- give_answer(j, ask_question(j, start_interview(j, day), custom_ai(function(...) says("Why?"))), "Because.")
    record_interview(j, end_interview(j, iv), NULL, api)$kept
  }
  expect_match(record(fake_github()), "Not pushed")
  expect_match(record(function(...) stop("offline")), "Not pushed")
  expect_length(git_lines(bare, "branch", "--list"), 0L)
})

test_that("a summary replaces its section only", {
  j <- with_activity(local_journal())
  current <- mark_edited(j, entry(summary = "Old summary.\n\nI liked it."))
  ai <- scripted_ai(list(text = "Tightened the gears.\n\nI liked it.", note = "Shorter."))
  draft <- draft_page(j, day, "summary", current, ai)
  expect_true(draft$usable)
  expect_no_match(draft$text, "Old summary")
  expect_match(draft$text, "## engine\n\n- Fixed the gears.", fixed = TRUE)
  expect_match(status_line(draft$text), "edited by .*; since revised by Colette")
  expect_false(read_page(j, day)$exists)
})

test_that("a draft that changes the author's words or invents a quotation is not usable", {
  j <- with_activity(local_journal())
  current <- entry(summary = "Old.\n\nI liked it.")
  draft <- draft_page(j, day, "summary", current, scripted_ai(list(text = "New.", note = "x")))
  expect_false(draft$usable)
  expect_match(draft$problems$problem, "own words")
  draft <- draft_page(j, day, "summary", entry(), scripted_ai(list(text = "New.\n\n> I never said this", note = "x")))
  expect_false(draft$usable)
  expect_match(draft$problems$problem, "not in what was said")
})

test_that("a question that repeats a private answer stays private", {
  j <- local_journal()
  turn <- function(speaker, text, mark = NULL) list(speaker = speaker, text = text, mark = mark)
  interview <- start_interview(j, day)
  interview$turns <- list(
    turn("colette", "What was hard?"), turn("interviewee", "ACME was late.", "internal"),
    turn("colette", "ACME was late: how did you cope?"), turn("interviewee", "I went for a walk.", "public")
  )
  save_record(j, end_interview(j, interview))
  expect_equal(public_passages(j, day)$answer, "I went for a walk.")
  file <- file.path(memory_path(j), "interviews", paste0(interview$id, ".public.json"))
  expect_false(grepl("ACME", read_text(file)))
  # A file from before, with its questions.
  write_text(file, '[{"question": "ACME was late: how did you cope?", "answer": "I went for a walk."}]')
  prompt <- draft_request(j, day, "page", "")$prompt
  expect_match(prompt, "I went for a walk.", fixed = TRUE)
  expect_false(grepl("ACME", prompt))
})

test_that("what was said later is not told as known that day", {
  j <- with_activity(local_journal())
  today <- format(journal_today(j))
  ai <- custom_ai(function(...) says("Why?"))
  iv <- ask_question(j, start_interview(j, day), ai)
  expect_match(question_request(j, start_interview(j, day))$system, paste0("Today is ", today, ".\n- They look back"), fixed = TRUE)
  expect_no_match(question_request(j, start_interview(j, today))$system, "look back")
  iv <- give_answer(j, iv, "It broke a week later.", "public")
  record <- record_interview(j, end_interview(j, iv), NULL)
  expect_match(read_text(record$path), paste0("held: '?", today))
  expect_equal(public_passages(j, day)$said, today)
  request <- draft_request(j, day, "page", "")
  expect_match(request$prompt, paste0("About 2026-12-10, said on ", today, " (afterwards, looking back):\nIt broke"), fixed = TRUE)
  expect_match(request$system, "Never present later knowledge")
  expect_no_match(passages_markdown(data.frame(date = day, answer = "x", said = day), as.Date(day)), "afterwards")
  expect_match(passages_markdown(data.frame(date = day, answer = "x", said = NA_character_), as.Date(day)), "not kept")
})

test_that("a page can be started and drafted without activity", {
  j <- local_journal()
  blank <- scaffold_entry(j, day)
  expect_equal(blank, "# 10 December 2026\n\n## summary\n\n## Still open\n")
  expect_error(draft_request(j, day, "page", blank), "nothing to write from")
  notes <- sub("## summary\n", "## summary\n\nI fixed the gears on paper.\n", blank)
  request <- draft_request(j, day, "summary", notes)
  expect_match(request$prompt, "I fixed the gears on paper.", fixed = TRUE)
  expect_match(request$prompt, "not collected: it is not known", fixed = TRUE)
  draft <- receive_draft(j, day, "summary", notes, list(text = "Work away from GitHub.\n\nI fixed the gears on paper.", note = "x"))
  expect_true(draft$usable)
  expect_equal(status_line(draft$text), "*Draft by Colette (AI) from Ada\u2019s notes.*")
})

test_that("drafts are given public passages only", {
  j <- with_activity(local_journal())
  ai <- custom_ai(function(...) says("Why?"))
  iv <- give_answer(j, ask_question(j, start_interview(j, day), ai), "Private reason.", "internal")
  iv <- give_answer(j, ask_question(j, iv, ai), "Public reason.", "public")
  record_interview(j, end_interview(j, iv), NULL)
  request <- draft_request(j, day, "page", "")
  expect_match(request$prompt, "Public reason.", fixed = TRUE)
  expect_no_match(request$prompt, "Private reason")
  draft <- receive_draft(j, day, "page", "", list(text = "# 10 December 2026\n\n## summary\n\n> Public reason.\n\n*Edited by me.*", note = "x"))
  expect_true(draft$usable)
  expect_equal(status_line(draft$text), "*Draft by Colette (AI) from public GitHub activity and an interview.*")
})

test_that("sections are found, added, and not confused with code", {
  expect_equal(replace_section("# T\n\n## a\n\nx\n\n## b\n\ny", "a", "new"), "# T\n\n## a\n\nnew\n\n## b\n\ny")
  expect_equal(replace_section("# T\n\n## b\n\ny", "a", "new"), "# T\n\n## a\n\nnew\n\n## b\n\ny")
  expect_equal(replace_section("## a\n\n```\n## b\n```\n\n## c", "a", "new"), "## a\n\nnew\n\n## c")
})

test_that("an overview is drafted from its entries", {
  j <- local_journal()
  expect_error(draft_request(j, "2026-12", "page", ""), "no entry")
  write_page(j, day, entry(summary = "> said that day"))
  expect_match(draft_request(j, "2026-12", "page", "")$prompt, "Fixed the gears", fixed = TRUE)
  draft <- receive_draft(j, "2026-12", "page", "", list(text = "# December 2026\n\n> said that day", note = "x"))
  expect_true(draft$usable)
})

test_that("without a model, asking for one explains what to do", {
  j <- local_journal()
  expect_null(ai_provider(j))
  expect_error(ask_question(j, start_interview(j, day)), "No AI model")
  expect_error(check_reply(list(message = ""), list(fields = c(message = "string"))), "no usable")
})

test_that("ellmer is given what it needs", {
  skip_if_not_installed("ellmer")
  j <- local_journal(private = list(ai = list(model = "ollama/nothing")))
  expect_equal(ai_provider(j)$name, "ollama/nothing")
  type <- ellmer_type(c(message = "string", finished = "boolean"))
  expect_named(type@properties, c("message", "finished"))
})

test_that("a quarter is drafted from its months, what was said in public, and the last entry", {
  j <- with_activity(local_journal())
  write_page(j, "2026-11-03", entry("2026-11-03", "November detail."))
  write_page(j, "2026-11", "# November 2026\n\nThe month of belts.")
  write_page(j, "2026-12-09", entry("2026-12-09", "December detail."))
  write_page(j, day, entry())
  iv <- give_answer(j, ask_question(j, start_interview(j, day), scripted_ai(says("Why?"))), "They were loose.", "public")
  ai <- scripted_ai(says("And?"), says("Bye.", TRUE), list(interpretation = "x", later = "- y"))
  iv <- give_answer(j, ask_question(j, iv, ai), "Bob is leaving.", "internal")
  record_interview(j, ask_question(j, iv, ai), ai)

  prompt <- draft_request(j, "2026-Q4", "page", "")$prompt
  expect_match(prompt, "The month of belts", fixed = TRUE)
  expect_no_match(prompt, "November detail")
  expect_match(prompt, "December detail", fixed = TRUE)
  expect_match(prompt, "They were loose.", fixed = TRUE)
  expect_no_match(prompt, "Bob")
  expect_match(prompt, "1 opened, 0 merged", fixed = TRUE)

  text <- "# 2026 Q4\n\n> They were loose.\n\n- [November](../11/index.md) — Belts."
  draft <- receive_draft(j, "2026-Q4", "page", "", list(text = text, note = "x"))
  expect_true(draft$usable)
  expect_match(draft$text, "and interviews", fixed = TRUE)
  expect_false(receive_draft(j, "2026-Q4", "page", "", list(text = "# 2026 Q4\n\n> Made up.", note = "x"))$usable)
  expect_match(receive_draft(j, "2026-Q4", "page", "", list(text = "# 2026 Q4", note = "x"))$problems$problem, "November 2026")
})

test_that("a journal in the first person is drafted as I, and the author's paragraphs are still theirs", {
  j <- with_activity(local_journal(config = list(editorial = list(voice = "first"))))
  expect_match(draft_request(j, day, "page", "")$system, "first person, as Ada", fixed = TRUE)
  draft <- function(current, text) draft_page(j, day, "summary", current, scripted_ai(list(text = text, note = "x")))

  one <- draft(entry(summary = "I was tired."), "I tightened the gears.\n\nI was tired.")
  expect_true(one$usable)
  # Another draft may replace what Colette wrote, and not what Ada did.
  expect_true(draft(one$text, "I fixed the engine.\n\nI was tired.")$usable)
  expect_false(draft(one$text, "I tightened the gears.")$usable)
  # Changed by Ada, or read and marked as edited: it is the author's.
  changed <- sub("tightened the gears", "tightened all the gears", one$text)
  expect_false(draft(changed, "I fixed the engine.\n\nI was tired.")$usable)
  expect_false(draft(mark_edited(j, one$text), "I fixed the engine.\n\nI was tired.")$usable)
})

test_that("a passage of an interview stays the author's in a draft as I", {
  j <- with_activity(local_journal(config = list(editorial = list(voice = "first"))))
  iv <- give_answer(j, ask_question(j, start_interview(j, day), custom_ai(function(...) says("Why?"))), "I like gears.", "public")
  record_interview(j, end_interview(j, iv), NULL)
  one <- draft_page(j, day, "summary", entry(), scripted_ai(list(text = "I like gears.", note = "x")))
  expect_false(draft_page(j, day, "summary", one$text, scripted_ai(list(text = "I fixed it.", note = "x")))$usable)
})

test_that("other journals say who did what", {
  j <- with_activity(local_journal())
  system <- draft_request(j, day, "page", "")$system
  expect_match(system, "Ada merged...", fixed = TRUE)
  expect_match(system, "never write \"I\"", fixed = TRUE)
  expect_error(local_journal(config = list(editorial = list(voice = "we"))), "editorial.voice")
})

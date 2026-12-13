day <- "2026-12-10"
with_activity <- function(journal) {
  refresh_activity(journal, day, fake_github(prs = list(gh_item("ada/engine", 1, "Gears", "2026-12-10T09:00:00Z"))))
  journal
}
interviewed <- function(journal, answer, period = day) {
  end_interview(journal, give_answer(journal, ask_question(journal, start_interview(journal, period), scripted_ai(asks("Why gears?"))), answer))
}

test_that("a draft of a page that does not exist goes in one made from the activity", {
  j <- with_activity(local_journal())
  interviewed(j, "They were loose.")
  ai <- scripted_ai(writes("The gears were loose.\n\n> They were loose."))
  draft <- draft_page(j, day, ai = ai)
  expect_true(draft$usable)
  expect_match(draft$text, "## summary\n\nThe gears were loose.\n\n> They were loose.\n\n## engine\n\n1 pull request opened.", fixed = TRUE)
  expect_equal(status_line(draft$text), "*Draft by Colette (AI) from public GitHub activity and an interview.*")
  expect_false(read_page(j, day)$exists)
  prompt <- ai$seen$requests[[1]]$prompt
  expect_match(prompt, "**Colette:** Why gears?\n\n**Ada**", fixed = TRUE)
  # Saved as it was started, then drafted: a script wrote nothing that needs its name.
  draft <- draft_page(j, day, scaffold_entry(j, day), scripted_ai(writes("Gears.")))
  expect_match(status_line(draft$text), "Draft by Colette (AI) from", fixed = TRUE)
})

test_that("a draft replaces the summary only", {
  j <- with_activity(local_journal())
  current <- mark_edited(j, entry(summary = "Old summary.\n\nI liked it."))
  draft <- draft_page(j, day, current, scripted_ai(writes("## summary\n\nTightened the gears.\n\nI liked it.")))
  expect_true(draft$usable)
  expect_no_match(draft$text, "Old summary")
  expect_match(draft$text, "## engine\n\n- Fixed the gears.", fixed = TRUE)
  expect_match(status_line(draft$text), "edited by .*; since revised by Colette")
})

test_that("a draft that changes the author's words or invents a quotation is not usable", {
  j <- with_activity(local_journal())
  draft <- draft_page(j, day, entry(summary = "Old.\n\nI liked it."), scripted_ai(writes("New.")))
  expect_false(draft$usable)
  expect_match(draft$problems$problem, "own words")
  interviewed(j, "They were loose.")
  draft <- draft_page(j, day, entry(), scripted_ai(writes("New.\n\n> Why gears?")))
  expect_false(draft$usable)
  expect_match(draft$problems$problem, "not in what was said")
})

test_that("what was said later is not told as known that day", {
  j <- with_activity(local_journal())
  interviewed(j, "It broke a week later.")
  request <- draft_request(j, day, entry())
  expect_match(request$prompt, "\\(said on 20[0-9-]{8}, looking back\\): It broke")
  expect_match(request$system, "Never present later knowledge")
  expect_match(request$system, paste0("Today is ", journal_today(j)), fixed = TRUE)
  today <- format(journal_today(j))
  now <- interviewed(j, "Now.", today)
  expect_no_match(transcript(j, now), "looking back")
})

test_that("a page can be started and drafted without activity, and without hours", {
  j <- local_journal()
  blank <- scaffold_entry(j, day)
  expect_equal(blank, "# 10 December 2026\n\n## summary\n\n## Still open\n")
  expect_error(draft_request(j, day, blank), "nothing to write from")
  notes <- sub("## summary\n", "## summary\n\nI fixed the gears on paper.\n", blank)
  request <- draft_request(j, day, notes)
  expect_match(request$prompt, "I fixed the gears on paper.", fixed = TRUE)
  expect_match(request$prompt, "not collected: it is not known", fixed = TRUE)
  draft <- receive_draft(j, day, notes, writes("Work away from GitHub.\n\nI fixed the gears on paper."))
  expect_true(draft$usable)
  expect_equal(status_line(draft$text), "*Draft by Colette (AI) from Ada’s notes.*")

  keep_activity(j, new_activity(day, "23:58", "ada/engine", "commit", NA, "Late", "https://github.com/x", "ada"), day, day)
  expect_no_match(draft_request(j, day, notes)$prompt, "23:58", fixed = TRUE)
  interview <- start_interview(j, day)
  expect_no_match(question_request(j, interview)$prompt, "23:58", fixed = TRUE)
})

test_that("the part that tells the story is found, replaced, and not confused with code", {
  j <- local_journal()
  put <- function(text, period = day) replace_narrative(j, period, text, "new")
  expect_equal(put("# T\n\n## summary\n\nx\n\n## b\n\ny"), "# T\n\n## summary\n\nnew\n\n## b\n\ny\n")
  expect_equal(put("# T\n\n## b\n\ny"), "# T\n\n## summary\n\nnew\n\n## b\n\ny\n")
  expect_equal(put("# T\n\n## Summary\n\n```\n## b\n```\n\n## c"), "# T\n\n## Summary\n\nnew\n\n## c\n")
  expect_equal(put("# T\n\nold\n\nolder\n\n## b\n\ny\n\n*Draft by me.*", "2026-12"), "# T\n\nnew\n\n## b\n\ny\n\n*Draft by me.*\n")
  expect_equal(put("# T\n\nold\n\n*Draft by me.*", "2026-12"), "# T\n\nnew\n\n*Draft by me.*\n")
  expect_equal(put("no title", "2026-12"), "# December 2026\n\nnew\n\nno title\n")
  expect_equal(narrative(j, "2026-12", "# T\n\nold\n\n## b"), "old")
  expect_equal(narrative(j, day, scaffold_entry(j, day)), "")
})

test_that("a month is drafted from its entries, above a list that is not a model's", {
  j <- with_activity(local_journal())
  expect_error(draft_request(j, "2026-12", "# December 2026"), "no entry")
  write_page(j, day, entry(summary = "> said that day"))
  interviewed(j, "It was all one idea.", "2026-12")
  ai <- scripted_ai(writes("# December 2026\n\n> said that day\n\n## Gears\n\n> It was all one idea."))
  draft <- draft_page(j, "2026-12", ai = ai)
  expect_true(draft$usable)
  expect_match(draft$text, "^# December 2026\n\n> said that day\n\n### Gears\n\n> It was all one idea.\n\n## Activity\n\n1 pull request opened.\n\n## Daily summaries\n\n- \\[10\\]")
  expect_equal(status_line(draft$text), "*Draft by Colette (AI) from the daily entries and an interview.*")
  expect_match(ai$seen$requests[[1]]$prompt, "Fixed the gears", fixed = TRUE)
  expect_match(ai$seen$requests[[1]]$system, "Never go through the days one by one", fixed = TRUE)
  expect_false(draft_page(j, "2026-12", ai = scripted_ai(writes("> Made up.")))$usable)
  # The entries written since are added to the list.
  write_page(j, "2026-12-11", entry("2026-12-11", "Belts."))
  expect_match(draft_page(j, "2026-12", draft$text, scripted_ai(writes("Better."))
  )$text, "Better.\n\n## Activity.*\n- \\[11\\]\\(2026-12-11.md\\) — Belts.")
})

test_that("a journal in the first person is drafted as I, and the author's paragraphs are still theirs", {
  j <- with_activity(local_journal(config = list(editorial = list(voice = "first"))))
  expect_match(draft_request(j, day, entry())$system, "first person, as Ada", fixed = TRUE)
  draft <- function(current, text) draft_page(j, day, current, scripted_ai(writes(text)))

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

test_that("an answer stays the author's in a draft as I", {
  j <- with_activity(local_journal(config = list(editorial = list(voice = "first"))))
  interviewed(j, "I like gears.")
  one <- draft_page(j, day, entry(), scripted_ai(writes("I like gears.")))
  expect_false(draft_page(j, day, one$text, scripted_ai(writes("I fixed it.")))$usable)
})

test_that("other journals say who did what", {
  system <- draft_request(with_activity(local_journal()), day, entry())$system
  expect_match(system, "Ada merged...", fixed = TRUE)
  expect_match(system, "never write \"I\"", fixed = TRUE)
  expect_error(local_journal(config = list(editorial = list(voice = "we"))), "editorial.voice")
})

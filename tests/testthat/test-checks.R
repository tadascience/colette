day <- "2026-12-10"

test_that("a good page has no problem, and each mistake is named", {
  j <- local_journal()
  expect_equal(nrow(check_page(j, day, entry())), 0L)
  expect_match(check_page(j, "2026-12-11", entry())$problem, "11 December 2026")
  expect_match(check_page(j, day, sub("\\*Draft.*", "", entry()))$problem, "status line")
  expect_match(check_page(j, day, entry(summary = "See ada/engine#3."))$problem, "ada/engine#3 is not a link")
  expect_true(check_page(j, day, entry(summary = "<<<<<<< HEAD"))$blocking)
})

test_that("the author's own words are protected", {
  j <- local_journal()
  old <- entry(summary = "Summary.\n\nI was tired,\nand happy.\n\n> a quotation")
  moved <- entry(summary = "Better summary.\n\n> a quotation\n\nI was tired, and happy.")
  expect_equal(nrow(check_page(j, day, moved, old)), 0L)
  expect_match(check_page(j, day, entry(summary = "I was happy.\n\n> a quotation"), old)$problem, "own words")
  expect_match(check_page(j, day, entry(summary = "I was tired, and happy."), old)$problem, "a quotation")
})

test_that("status lines keep who did what", {
  j <- local_journal()
  by <- "[Ada](https://github.com/ada)"
  last <- function(text) status_line(text)
  drafted <- mark_drafted(j, "# T")
  expect_equal(last(drafted), "*Draft by Colette (AI) from public GitHub activity.*")
  expect_equal(mark_drafted(j, drafted), drafted)
  edited <- mark_edited(j, drafted)
  expect_equal(last(edited), paste0("*Drafted by Colette (AI); edited by ", by, ".*"))
  revised <- mark_drafted(j, edited)
  expect_equal(last(revised), paste0("*Drafted by Colette (AI); edited by ", by, "; since revised by Colette (AI).*"))
  expect_equal(mark_drafted(j, revised), revised)
  expect_match(last(mark_drafted(j, revised, agent = "Bot")), "since revised by Colette (AI) and Bot.*", fixed = TRUE)
  expect_equal(mark_edited(j, revised), edited)
  expect_equal(last(mark_edited(j, "# T")), paste0("*Edited by ", by, ".*"))
  expect_match(last(mark_drafted(j, "# T\n\n*Draft by Bot from x.*")), "Draft by Bot and Colette (AI) from x", fixed = TRUE)

  expect_true(check_page(j, day, entry(), mark_edited(j, entry()))$blocking)
  expect_true(check_page(j, day, mark_edited(j, entry()), entry())$blocking)
})

test_that("a preview embeds the journal's images, and no others", {
  j <- local_journal()
  write_page(j, "2026-12", "x")
  writeBin(as.raw(1:3), file.path(j$root, "2026/12/activity.png"))
  html <- preview_html(j, "2026-12", "---\na: b\n---\n![g](activity.png) ![h](../../../etc/x.png)")
  expect_match(html, "data:image/png;base64,AQID", fixed = TRUE)
  expect_match(html, "../../../etc/x.png", fixed = TRUE)
  expect_no_match(html, "a: b")
})

counts <- function(j, rows) {
  write_counts(j, "2026/github-events.csv", data.frame(day = 335:344, pr_opened = 1L, pr_merged = 0L, issue_opened = 0L, issue_closed = 0L))
  write_counts(j, "2026/github-events-by-repo.csv", rows)
}

test_that("a month is gathered from its entries and activity", {
  j <- local_journal(list(sources = list(renamed = list("ada/old" = "ada/engine"))))
  counts(j, data.frame(day = c(300L, 335L, 336L, 336L), repo = c("ada/engine", "ada/old", "ada/engine", "lab/x"), events = c(9L, 1L, 2L, 1L), commits = c(0L, 0L, 3L, 0L)))
  write_page(j, "2026-12-01", entry("2026-12-01", "Fixed [a gear](https://example.org/a.b). Then slept."))
  found <- gather_period(j, "2026-12")
  expect_equal(found$pages$period, c("2026-12-01", "2026-12-02"))
  expect_equal(found$pages$exists, c(TRUE, FALSE))
  expect_equal(found$pages$status, c("draft", NA))
  expect_equal(found$pages$summary, c("Fixed a gear.", ""))
  expect_equal(found$repos, data.frame(repo = c("ada/engine", "lab/x"), days = 2:1, events = c(3L, 1L), commits = c(3L, 0L)))
  expect_equal(found$counts[["pr_opened"]], 10L)
  expect_equal(format(found$checked), c("2026-12-01", "2026-12-10"))
  expect_equal(gather_period(j, "2026-Q4")$pages$events, c(9L, 4L))
  expect_error(gather_period(j, "2026-12-01"), "Choose a month")
})

test_that("an overview starts with a line per page, and keeps the lines it had", {
  j <- local_journal()
  write_page(j, "2026-11-03", entry("2026-11-03", "Belts."))
  write_page(j, "2026-12-01", mark_edited(j, entry("2026-12-01", "Gears.")))
  month <- scaffold_overview(j, "2026-12")
  expect_match(month, "- [01](2026-12-01.md) ✎ — Gears.", fixed = TRUE)
  expect_equal(nrow(check_page(j, "2026-12", month)), 0L)
  write_page(j, "2026-12", "# December 2026\n\nThe month of gears.\n\n- [01](2026-12-01.md) ✎ — A better\n  line.\n- [02](x.md) — Other.")
  expect_equal(gather_period(j, "2026-12")$pages$summary, "A better line.")
  expect_match(scaffold_overview(j, "2026-Q4"), "- [December](../12/index.md) — The month of gears.", fixed = TRUE)
  expect_match(scaffold_overview(j, "2026"), "- [December](12/index.md)", fixed = TRUE)
  expect_equal(gather_period(j, "2026")$pages$exists, c(FALSE, TRUE))
})

test_that("periods step", {
  expect_equal(step_period("2026-01", -1), "2025-12")
  expect_equal(step_period("2026-Q4", 1), "2027-Q1")
  expect_equal(step_period("2026", -1), "2025")
  expect_equal(step_period("2026-03-01", -1), "2026-02-28")
})

counts <- function(j, rows) {
  write_counts(j, "2026/github-events.csv", data.frame(day = 335:344, pr_opened = 1L, pr_merged = 0L, issue_opened = 0L, issue_closed = 0L))
  write_counts(j, "2026/github-events-by-repo.csv", rows)
}

test_that("a month is gathered from its entries and activity", {
  j <- local_journal(list(sources = list(renamed = list("ada/old" = "ada/engine"))))
  counts(j, data.frame(day = c(300L, 335L, 336L, 336L), repo = c("ada/engine", "ada/old", "ada/engine", "lab/x"), events = c(9L, 1L, 2L, 1L), commits = c(0L, 0L, 3L, 0L)))
  write_page(j, "2026-12-01", entry("2026-12-01", "Fixed [a gear](https://example.org/a.b). Then slept."))
  found <- gather_month(j, "2026-12")
  expect_equal(found$days$date, c("2026-12-01", "2026-12-02"))
  expect_equal(found$days$exists, c(TRUE, FALSE))
  expect_equal(found$days$status, c("draft", NA))
  expect_equal(found$days$summary, c("Fixed a gear.", ""))
  expect_equal(found$days$events, c(1L, 3L))
  expect_equal(found$repos, data.frame(repo = c("ada/engine", "lab/x"), days = 2:1, events = c(3L, 1L), commits = c(3L, 0L)))
  expect_equal(found$counts[["pr_opened"]], 10L)
  expect_equal(format(found$checked), c("2026-12-01", "2026-12-10"))
  expect_error(gather_month(j, "2026-12-01"), "not a month")
  expect_equal(nrow(gather_month(j, "2026-10")$days), 1L)
  expect_equal(nrow(gather_month(local_journal(), "2026-10")$days), 0L)
})

test_that("a month starts with a line per entry, and keeps the lines it had", {
  j <- local_journal()
  write_page(j, "2026-12-01", mark_edited(j, entry("2026-12-01", "Gears.")))
  month <- scaffold_month(j, "2026-12")
  expect_match(month, "- [01](2026-12-01.md) ✎ — Gears.", fixed = TRUE)
  expect_equal(nrow(check_page(j, "2026-12", month)), 0L)
  write_page(j, "2026-12", "# December 2026\n\nThe month of gears.\n\n- [01](2026-12-01.md) ✎ — A better\n  line.\n- [02](x.md) — Other.")
  expect_equal(gather_month(j, "2026-12")$days$summary, "A better line.")
})

test_that("entries that a month does not list are added in their place", {
  j <- local_journal()
  for (d in c("2026-12-01", "2026-12-03", "2026-12-05")) write_page(j, d, entry(d, paste0("Day ", substr(d, 10, 10), ".")))
  text <- "# December 2026\n\nMine.\n\n## Daily summaries\n\n- [03](2026-12-03.md) — As I\n  wrote it.\n\n*Edited by me.*\n"
  expect_equal(
    complete_days(j, "2026-12", text),
    "# December 2026\n\nMine.\n\n## Daily summaries\n\n- [01](2026-12-01.md) — Day 1.\n- [03](2026-12-03.md) — As I\n  wrote it.\n- [05](2026-12-05.md) — Day 5.\n\n*Edited by me.*\n"
  )
  expect_equal(complete_days(j, "2026-12", complete_days(j, "2026-12", text)), complete_days(j, "2026-12", text))
  bare <- complete_days(j, "2026-12", "# December 2026\n\nMine.\n\n*Edited by me.*\n")
  expect_match(bare, "Mine.\n\n## Daily summaries\n\n- [01](2026-12-01.md) — Day 1.\n- [03]", fixed = TRUE)
  expect_equal(status_line(bare), "*Edited by me.*")
})

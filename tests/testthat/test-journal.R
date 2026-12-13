test_that("a page is written, read back, and not overwritten when it changed", {
  j <- local_journal()
  page <- read_page(j, "2026-12-10")
  expect_false(page$exists)
  expect_equal(page$path, "2026/12/2026-12-10.md")

  saved <- write_page(j, "2026-12-10", "# Café\n\n\n", page$hash)
  expect_equal(saved$text, "# Café\n")
  # It exists now: somebody who saw no page cannot replace it.
  expect_error(write_page(j, "2026-12-10", "other", NULL), class = "colette_changed_on_disk")

  cat("# Changed elsewhere\n", file = file.path(j$root, page$path))
  expect_error(write_page(j, "2026-12-10", "mine", saved$hash), class = "colette_changed_on_disk")
  expect_equal(read_page(j, "2026-12-10")$text, "# Changed elsewhere\n")
  expect_equal(list.files(file.path(j$root, "2026/12"), all.files = TRUE, no.. = TRUE), "2026-12-10.md")
})

test_that("periods name pages", {
  j <- local_journal(config = list(entries = list(format = "qmd")))
  expect_equal(page_path(j, "2026-12"), "2026/12/index.qmd")
  # An existing file wins over the configured format.
  dir.create(file.path(j$root, "2026/12"), recursive = TRUE)
  file.create(file.path(j$root, "2026/12/2026-12-01.md"))
  expect_equal(page_path(j, "2026-12-01"), "2026/12/2026-12-01.md")
  expect_equal(period_title("2026-02-03"), "3 February 2026")
  for (bad in list("2026-02-30", "2026-13", "2026", "2026-Q4", "x", NA, "../2026")) expect_error(parse_period(bad), "not a period")
  expect_null(path_period("2026/index.md"))
  for (path in c("2026/12/2026-12-01.md", "2026/12/index.md")) {
    expect_equal(page_path(local_journal(), path_period(path)), path)
  }
})

test_that("only files where entries belong are entries", {
  j <- local_journal()
  write_page(j, "2026-12-10", "b")
  write_page(j, "2026-12-02", "a")
  write_page(j, "2026-12", "index")
  dir.create(file.path(j$root, "old"))
  file.create(file.path(j$root, "old/2026-12-03.md"))
  expect_equal(list_entries(j)$date, as.Date(c("2026-12-02", "2026-12-10")))
})

test_that("unsaved text is kept outside the journal", {
  j <- local_journal()
  keep_unsaved(j, "2026-12-10", "typé", NULL)
  expect_equal(read_unsaved(j, "2026-12-10")$text, "typé")
  expect_length(list.files(j$root, recursive = TRUE), 1L)
  forget_unsaved(j, "2026-12-10")
  expect_null(read_unsaved(j, "2026-12-10"))
})

test_that("configuration mistakes are errors", {
  expect_error(journal(withr::local_tempdir()), "create_journal")
  expect_error(local_journal(config = list(autor = "x")), "unknown setting")
  expect_error(local_journal(config = list(timezone = "Paris")), "time zone")
  expect_error(local_journal(config = list(sources = list(repos = "*"))), "sources.repos")
  expect_error(local_journal(config = list(sources = list(repos = NULL))), "sources.repos")
  expect_error(local_journal(private = list(privacy = list(forbidden = "("))), "regular expression")
})

test_that("a co-author needs a name and an address", {
  expect_error(local_journal(list(editorial = list(co_author = "Colette"))), "co_author")
})

test_that("a private setting in the public file is an error", {
  expect_error(local_journal(config = list(memory = list(path = "~/secret"))), "private setting")
})

test_that("the settings of an earlier version still open, and do nothing", {
  j <- local_journal(
    config = list(visibility = "public", editorial = list(readers = "the team"), publish = list(render = TRUE)),
    private = list(memory = list(path = "~/x", push = TRUE), interview = list(default_mark = "public", dispatch_to = "~/y"), ai = list(model = "codex"))
  )
  expect_equal(j$private$ai$model, "codex")
  expect_null(j$private$memory)
  expect_null(j$config$publish$render)
})

test_that("periods step", {
  expect_equal(step_period("2026-01", -1), "2025-12")
  expect_equal(step_period("2026-03-01", -1), "2026-02-28")
})

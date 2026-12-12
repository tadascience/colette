test_that("a new journal can be opened, and starting it again changes nothing", {
  withr::local_envvar(COLETTE_HOME = withr::local_tempdir())
  path <- file.path(withr::local_tempdir(), "log")
  j <- create_journal(path, "ada", c("ada/engine", "lab/*"), name = "Ada Lovelace", timezone = "Europe/London")
  expect_equal(j$config$sources$repos, c("ada/engine", "lab/*"))
  expect_equal(current_branch(path), "main")
  expect_no_match(read_text(file.path(path, "AGENTS.md")), "{{", fixed = TRUE)
  writeLines("mine", file.path(path, "README.md"))
  expect_message(create_journal(path, "bob", "bob/x"), "left as it is")
  expect_equal(readLines(file.path(path, "README.md")), "mine")
  expect_equal(journal(path)$config$author$github, "ada")
})

test_that("a mistake leaves nothing behind", {
  path <- file.path(withr::local_tempdir(), "log")
  expect_error(create_journal(path, "ada", "engine"), "owner/name")
  expect_false(dir.exists(path))
})

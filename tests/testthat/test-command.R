opened <- function(args = character()) {
  seen <- NULL
  suppressMessages(run_command(args, open = function(path, ...) seen <<- path))
  seen
}

test_that("the command opens what is given, what is here, or what was opened last", {
  one <- local_journal()
  two <- local_journal()
  withr::local_dir(withr::local_tempdir())
  expect_error(opened(), "Which journal")
  expect_error(opened(tempdir()), "not a journal")
  expect_error(opened("--fast"), "no option")
  expect_error(opened(c(one$root, two$root)), "one journal")
  expect_equal(opened(one$root), one$root)
  expect_equal(opened(), one$root)
  # Here, without forgetting the other.
  withr::with_dir(two$root, expect_equal(opened(), two$root))
  expect_equal(opened(), one$root)
  unlink(one$root, recursive = TRUE)
  expect_error(opened(), "Which journal")
  expect_output(run_command("--help"), "Usage: colette")
})

test_that("the command is written once, and replaces nothing else unless asked", {
  skip_on_os("windows")
  skip_if_not_installed("pkgload")
  dir <- withr::local_tempdir()
  expect_message(expect_message(path <- install_command(dir), "Wrote"), "not on your")
  # It runs the installed package, which is this one only in R CMD check.
  if (!pkgload::is_dev_package("colette")) expect_match(system2(path, "--help", stdout = TRUE)[1], "Usage: colette")
  expect_no_error(suppressMessages(install_command(dir)))
  other <- withr::local_tempfile(lines = "theirs")
  unlink(path)
  file.symlink(other, path)
  expect_error(install_command(dir), "exists already")
  suppressMessages(install_command(dir, overwrite = TRUE))
  expect_equal(readLines(other), "theirs")
  expect_equal(Sys.readlink(path), "")
})

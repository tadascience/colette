day <- "2026-12-10"
github <- function(journal_is = "public", ...) fake_github(
  prs = list(
    gh_item("ada/engine", 1, "Gears", "2026-12-10T09:00:00Z"), gh_item("lab/secret", 2, "Zeppelin plans", "2026-12-10T10:00:00Z"),
    gh_item("bob/secret", 3, "Not listed", "2026-12-10T11:00:00Z")
  ),
  private = c("lab/secret", "bob/secret", if (journal_is == "private") "ada/log"), ...
)

test_that("GitHub says whether the journal is public, and nobody else", {
  j <- local_journal(config = list(visibility = "public"), git = TRUE)
  expect_equal(journal_visibility(j, github()), NA_character_)
  git(j$root, "remote", "add", "origin", "https://github.com/ada/log.git")
  expect_equal(journal_visibility(j, github("private")), "private")
  expect_error(journal_visibility(j, function(...) stop("offline")), class = "colette_visibility")
  expect_error(journal_visibility(j, function(...) list()), class = "colette_visibility")
  # What was known does not stand in for an answer.
  expect_true(is_private(j))
})

test_that("a journal is as public as the most public place it is pushed to", {
  j <- local_journal(git = TRUE)
  git(j$root, "remote", "add", "origin", "https://github.com/ada/log.git")
  expect_equal(journal_repos(j), "ada/log")
  git(j$root, "config", "--add", "remote.origin.pushurl", "git@github.com:ada/copy.git")
  expect_equal(journal_repos(j), c("ada/log", "ada/copy"))
  expect_equal(journal_visibility(j, fake_github(private = "ada/log")), "public")
  expect_equal(journal_visibility(j, fake_github(private = c("ada/log", "ada/copy"))), "private")
  git(j$root, "config", "--add", "remote.origin.pushurl", "https://example.org/log.git")
  expect_equal(journal_visibility(j, fake_github(private = c("ada/log", "ada/copy"))), NA_character_)
})

test_that("only a private journal reads private repositories, and only those listed", {
  j <- local_journal(git = TRUE)
  read <- function(api) unique(collect_activity(j, day, api = api)$repo)
  # Not on GitHub: as a public one.
  expect_equal(read(github()), "ada/engine")
  local_mocked_bindings(journal_repos = function(...) "ada/log")
  expect_equal(read(github()), "ada/engine")
  expect_setequal(read(github("private")), c("ada/engine", "lab/secret"))
})

test_that("nothing is collected when the journal's visibility is not known", {
  j <- local_journal(git = TRUE)
  local_mocked_bindings(journal_repos = function(...) "ada/log")
  working <- github()
  silent <- function(endpoint, ...) if (endpoint == "GET /repos/ada/log") stop("offline") else working(endpoint, ...)
  expect_error(refresh_activity(j, day, silent), class = "colette_visibility")
  expect_false(dir.exists(file.path(j$root, "2026")))
  expect_null(read_activity(j, day))
})

test_that("nothing of a private repository reaches what a public journal is made from", {
  j <- local_journal(git = TRUE)
  local_mocked_bindings(journal_repos = function(...) "ada/log")
  refresh_activity(j, day, github())
  write_page(j, day, scaffold_entry(j, day))
  interview <- give_answer(j, ask_question(j, start_interview(j, day), scripted_ai(asks("Why gears?"))), "They were loose.")
  made <- c(
    question_request(j, interview)$prompt, draft_request(j, day, read_page(j, day)$text)$prompt,
    draft_request(j, "2026-12", scaffold_month(j, "2026-12"))$prompt, scaffold_month(j, "2026-12"),
    day_timeline(j, day)$repos, gather_month(j, "2026-12")$repos$repo
  )
  files <- list.files(c(j$root, j$data), recursive = TRUE, full.names = TRUE)
  made <- c(made, vapply(files, read_text, ""))
  expect_no_match(made, "secret|zeppelin", ignore.case = TRUE)
  expect_match(made[[1]], "Gears", fixed = TRUE)
})

test_that("a journal is pushed only when GitHub says what it is", {
  j <- local_journal(git = TRUE)
  remote <- local_remote(j)
  write_page(j, day, entry())
  before <- git_lines(remote$origin, "rev-parse", "main")
  result <- publish(j, api = function(...) stop("offline"))
  expect_equal(result$status, "committed")
  expect_match(result$reason, "does not say whether .*ada/log")
  local_mocked_bindings(journal_repos = function(...) NA_character_)
  expect_match(publish(j)$reason, "not on GitHub")
  expect_equal(git_lines(remote$origin, "rev-parse", "main"), before)
  local_mocked_bindings(journal_repos = function(...) "ada/log")
  expect_equal(publish(j)$status, "published")
})

test_that("a private journal that became public is noticed, emptied of what was collected, and not pushed", {
  j <- local_journal(git = TRUE)
  remote <- local_remote(j)
  refresh_activity(j, day, github("private"))
  expect_true("lab/secret" %in% read_activity(j, day)$repo)
  page <- write_page(j, day, entry())
  expect_equal(publish(j, api = github("private"))$status, "published")
  before <- git_lines(remote$origin, "rev-parse", "main")

  write_page(j, day, entry(summary = "Zeppelins."), page$hash)
  result <- publish(j, api = github())
  expect_equal(result$status, "committed")
  expect_match(result$reason, "whole history")
  expect_null(read_activity(j, day))
  expect_true(is_exposed(j))
  # Asked again, it is still so: only the author decides.
  expect_equal(publish(j, api = github())$status, "committed")
  expect_equal(git_lines(remote$origin, "rev-parse", "main"), before)
  expect_equal(unique(refresh_activity(j, day, github())$repo), "ada/engine")

  accept_public(j, github())
  expect_false(is_exposed(j))
  expect_equal(publish(j, api = github())$status, "published")
})

test_that("a journal that goes private again needs no decision", {
  j <- local_journal(git = TRUE)
  local_remote(j)
  for (kind in c("private", "public", "private")) journal_visibility(j, github(kind))
  expect_true(is_private(j))
  expect_equal(publish(j, api = github("private"))$status, "unchanged")
  # Accepting is for what GitHub says now.
  accept_public(j, github("private"))
  expect_true(is_private(j))
})

test_that("a journal that was declared private is not published without a word", {
  j <- local_journal(config = list(visibility = "private"), git = TRUE)
  local_remote(j)
  write_page(j, day, entry())
  expect_match(publish(j, api = github())$reason, "public, and it was private before")
})

test_that("a page says whether its activity is public", {
  j <- local_journal()
  expect_match(mark_drafted(j, "# x"), "from public GitHub activity", fixed = TRUE)
  local_mocked_bindings(journal_repos = function(...) "ada/log")
  journal_visibility(j, github("private"))
  expect_match(mark_drafted(j, "# x"), "from GitHub activity", fixed = TRUE)
})

test_that("a journal is published to one repository only", {
  j <- local_journal(git = TRUE)
  local_remote(j)
  write_page(j, day, entry())
  local_mocked_bindings(journal_repos = function(...) c("ada/log", "ada/mirror"))
  result <- publish(j)
  expect_equal(result$status, "committed")
  expect_match(result$reason, "publishes to one only")
  # The same one under two addresses.
  local_mocked_bindings(journal_repos = function(...) c("ada/log", "Ada/log"))
  expect_equal(publish(j)$status, "published")
})

test_that("a model is given nothing of a journal that became public, until it is accepted", {
  j <- local_journal(git = TRUE)
  local_mocked_bindings(journal_repos = function(...) "ada/log")
  for (d in c(day, "2026-12-11")) refresh_activity(j, d, github("private"))
  write_page(j, day, entry())
  # The files of the journal still count the private repository: only the last day is collected again.
  refresh_activity(j, "2026-12-12", github())
  expect_true("lab/secret" %in% gather_month(j, "2026-12")$repos$repo)
  talk <- start_interview(j, "2026-12")
  expect_error(question_request(j, talk), "until you have checked")
  expect_error(draft_request(j, "2026-12", scaffold_month(j, "2026-12")), "until you have checked")
  expect_error(draft_request(j, day, entry()), "until you have checked")
  accept_public(j, github())
  expect_type(question_request(j, talk), "list")
})

test_that("what a private journal collected is not seen once its repository is gone", {
  j <- local_journal(git = TRUE)
  repos <- "ada/log"
  local_mocked_bindings(journal_repos = function(...) repos)
  refresh_activity(j, day, github("private"))
  expect_true("lab/secret" %in% read_activity(j, day)$repo)
  repos <- character()
  expect_null(read_activity(j, day))
  expect_no_match(scaffold_entry(j, day), "Zeppelin")
  expect_error(question_request(j, start_interview(j, day)), "no repository on GitHub any more")
  expect_equal(unique(collect_activity(j, day, api = github())$repo), "ada/engine")
  # A public repository still needs the author to say so.
  repos <- "ada/other"
  journal_visibility(j, github())
  expect_true(is_exposed(j))
})

test_that("a private journal asks GitHub again before a model is given anything", {
  j <- local_journal(git = TRUE)
  local_mocked_bindings(journal_repos = function(...) "ada/log")
  refresh_activity(j, day, github("private"))
  ai <- scripted_ai(asks("Why?"))
  talk <- start_interview(j, day)
  expect_error(ask_question(j, talk, ai, function(...) stop("offline")), class = "colette_visibility")
  expect_error(ask_question(j, talk, ai, github()), "until you have checked")
  expect_error(draft_page(j, day, entry(), ai, github()), "until you have checked")
  expect_null(ai$seen$requests)
})

test_that("what is being collected for a private journal is dropped when it turns out to be public", {
  j <- local_journal(git = TRUE)
  local_mocked_bindings(journal_repos = function(...) "ada/log")
  accepted <- FALSE
  meanwhile <- function(done, text) if (!accepted) {
    accepted <<- TRUE
    accept_public(j, github())
  }
  expect_error(refresh_activity(j, day, github("private"), meanwhile), "not private any more")
  expect_null(read_activity(j, day))
  expect_false(dir.exists(file.path(j$root, "2026")))
})

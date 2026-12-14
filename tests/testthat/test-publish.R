day <- "2026-12-10"

test_that("publishing commits the journal's files only, and pushes", {
  j <- local_journal(git = TRUE)
  remote <- local_remote(j)
  write_page(j, day, entry())
  writeLines("draft", file.path(j$root, "notes.txt"))
  plan <- publish_plan(j)
  expect_equal(plan$files$path[plan$files$publish], "2026/12/2026-12-10.md")

  result <- publish(j)
  expect_equal(result$status, "published")
  expect_equal(git_changes(j$root)$path, "notes.txt")
  git(remote$other, "pull", "--quiet")
  expect_true(file.exists(file.path(remote$other, "2026/12/2026-12-10.md")))
  expect_equal(publish(j)$status, "unchanged")
})

test_that("changes made elsewhere are kept", {
  j <- local_journal(git = TRUE)
  remote <- local_remote(j)
  writeLines("x", file.path(remote$other, "other.md"))
  git(remote$other, "add", "."); git(remote$other, "commit", "-qm", "Other"); git(remote$other, "push", "-q")
  write_page(j, day, entry())
  expect_equal(publish(j)$status, "published")
  expect_true(file.exists(file.path(j$root, "other.md")))
})

test_that("a conflict is undone and the commit stays", {
  j <- local_journal(git = TRUE)
  remote <- local_remote(j)
  path <- "2026/12/2026-12-10.md"
  dir.create(file.path(remote$other, dirname(path)), recursive = TRUE)
  writeLines("theirs", file.path(remote$other, path))
  git(remote$other, "add", "."); git(remote$other, "commit", "-qm", "Other"); git(remote$other, "push", "-q")
  mine <- write_page(j, day, entry())$text

  result <- publish(j)
  expect_equal(result$status, "committed")
  expect_match(result$reason, path, fixed = TRUE)
  expect_equal(read_page(j, day)$text, mine)
  expect_false(git_busy(j$root))
  expect_equal(current_branch(j$root), "main")
})

test_that("an unreachable remote leaves a commit, and publishing again pushes it", {
  j <- local_journal(git = TRUE)
  remote <- local_remote(j)
  write_page(j, day, entry())
  file.rename(remote$origin, paste0(remote$origin, ".away"))
  result <- publish(j)
  expect_equal(result$status, "committed")
  expect_equal(nrow(git_changes(j$root)), 0L)
  file.rename(paste0(remote$origin, ".away"), remote$origin)
  expect_equal(publish(j)$status, "published")
})

test_that("forbidden patterns stop a page, and an older commit", {
  j <- local_journal(private = list(privacy = list(forbidden = "ada/secret\\b")), git = TRUE)
  local_remote(j)
  write_page(j, day, entry(summary = "See ada/secret."))
  result <- publish(j)
  expect_equal(result$status, "blocked")
  expect_match(result$reason, "forbidden pattern")

  # Committed by hand, then removed: it is still in the history that a push would publish.
  git(j$root, "add", "."); git(j$root, "commit", "-qm", "By hand")
  write_page(j, day, entry(), read_page(j, day)$hash)
  result <- publish(j)
  expect_equal(result$status, "committed")
  expect_match(result$reason, "must not be published")
  expect_equal(ahead_behind(j$root, "origin/main")[["ahead"]], 2L)
})

test_that("a forbidden pattern in a commit message is found, in a list too", {
  j <- local_journal(private = list(privacy = list(forbidden = "ada/secret\\b")), git = TRUE)
  local_remote(j)
  write_page(j, day, entry())
  result <- publish(j, message = "Update\n\n- from ada/secret")
  expect_equal(result$status, "committed")
  expect_match(result$reason, "must not be published")
})

test_that("it publishes from the journal's branch only", {
  j <- local_journal(git = TRUE)
  write_page(j, day, entry())
  git(j$root, "switch", "-qc", "idea")
  result <- publish(j)
  expect_match(result$reason, "idea")
  git(j$root, "switch", "-q", "main")
  result <- publish(j)
  expect_match(result$reason, "no remote")
})

test_that("the graph of a month is drawn again, and a year's page is left alone", {
  j <- local_journal(git = TRUE)
  remote <- local_remote(j)
  refresh_activity(j, day, fake_github(prs = list(gh_item("ada/engine", 1, "Gears", "2026-12-10T09:00:00Z"))))
  write_page(j, day, entry())
  writeLines("# 2026", file.path(j$root, "2026/index.md"))
  result <- publish(j)
  expect_equal(result$status, "published")
  expect_length(result$warnings, 0L)
  expect_true("2026/12/activity.png" %in% git_lines(remote$origin, "ls-tree", "-r", "--name-only", "main"))
  expect_equal(git_changes(j$root)$path, "2026/index.md")
})

test_that("a graph that cannot be drawn does not stop the words", {
  j <- local_journal(git = TRUE)
  local_remote(j)
  write_page(j, day, entry())
  result <- publish(j)
  expect_equal(result$status, "published")
  expect_match(result$warnings, "github-events.csv")
})

test_that("GitHub remotes are recognised", {
  j <- local_journal(git = TRUE)
  expect_null(github_remote(j$root))
  git(j$root, "remote", "add", "origin", "x")
  urls <- c("https://github.com/a/b.git", "git@github.com:a/b.git", "https://me@github.com/a/b", "ssh://git@github.com/a/b.git")
  for (url in urls) {
    git(j$root, "remote", "set-url", "origin", url)
    expect_equal(github_remote(j$root), "a/b")
  }
  git(j$root, "remote", "set-url", "origin", "https://example.org/github.com/a/b")
  expect_null(github_remote(j$root))
})

test_that("an agent is credited when a draft was used", {
  j <- local_journal(config = list(editorial = list(co_author = "Colette <colette@example.org>")), git = TRUE)
  local_remote(j)
  message <- function() paste(git_lines(j$root, "log", "-1", "--format=%B"), collapse = "\n")
  write_page(j, day, entry())
  keep_drafted(j, day)
  publish(j)
  expect_match(message(), "Co-authored-by: Colette <colette@example.org>", fixed = TRUE)
  write_page(j, day, entry(summary = "Mine."), read_page(j, day)$hash)
  publish(j)
  expect_no_match(message(), "Co-authored-by")
})

test_that("a copy of an activity file is not published", {
  j <- local_journal(git = TRUE)
  dir.create(file.path(j$root, "2026/12/old"), recursive = TRUE)
  paths <- c(
    "2026/github-events.csv", "2026/github-events-by-repo.csv", "2026/12/github-events.csv", "2026/12/activity.png",
    "2026/12/raw-github-events.csv", "2026/12/old/github-events.csv", "2026/12/github-events-by-repo.csv", "2026/activity.png"
  )
  for (path in paths) writeLines("x", file.path(j$root, path))
  files <- publish_plan(j)$files
  expect_setequal(files$path[files$publish], paths[1:4])
})

test_that("a retry says what it published", {
  j <- local_journal(git = TRUE)
  local_remote(j)
  write_page(j, day, entry())
  first <- publish(j, api = function(...) stop("offline"))
  expect_equal(first$status, "committed")
  again <- publish(j)
  expect_equal(again$status, "published")
  expect_equal(again$files, page_path(j, day))
})

test_that("a branch that was deleted on the remote is checked as a whole before it comes back", {
  j <- local_journal(private = list(privacy = list(forbidden = list("zeppelin"))), git = TRUE)
  remote <- local_remote(j)
  writeLines("zeppelin", file.path(j$root, "notes.txt"))
  git(j$root, "add", "notes.txt")
  git(j$root, "commit", "--quiet", "-m", "Notes")
  git(j$root, "push", "--quiet", "origin", "main")
  git(j$root, "fetch", "--quiet", "origin")
  git(remote$origin, "update-ref", "-d", "refs/heads/main")
  write_page(j, day, entry())
  result <- publish(j)
  expect_equal(result$status, "committed")
  expect_match(result$reason, "must not be published")
  expect_length(git_lines(remote$origin, "branch"), 0L)
})

test_that("a push goes only on top of what was checked", {
  j <- local_journal(private = list(privacy = list(forbidden = list("zeppelin"))), git = TRUE)
  remote <- local_remote(j)
  writeLines("zeppelin", file.path(j$root, "notes.txt"))
  git(j$root, "add", "notes.txt")
  git(j$root, "commit", "--quiet", "-m", "Notes")
  git(j$root, "push", "--quiet", "origin", "main")
  write_page(j, day, entry())
  # Deleted once the history was checked, when GitHub is asked.
  late <- function(...) {
    git(remote$origin, "update-ref", "-d", "refs/heads/main")
    list(private = FALSE)
  }
  expect_equal(publish(j, api = late)$status, "committed")
  expect_length(git_lines(remote$origin, "branch"), 0L)
  # A local branch with the name of the remote one does not stand in for it.
  git(j$root, "branch", "origin/main")
  expect_match(publish(j)$reason, "must not be published")
  expect_length(git_lines(remote$origin, "branch"), 0L)
})

test_that("what a merge adds is checked, and patterns match lines as they are in the file", {
  j <- local_journal(private = list(privacy = list(forbidden = list("^zeppelin"))), git = TRUE)
  remote <- local_remote(j)
  put <- function(text) {
    writeLines(text, file.path(j$root, "notes.txt"))
    git(j$root, "add", "notes.txt")
  }
  put("one")
  git(j$root, "commit", "--quiet", "-m", "One")
  git(j$root, "switch", "--quiet", "-c", "side", "HEAD~1")
  put("two")
  git(j$root, "commit", "--quiet", "-m", "Two")
  git(j$root, "switch", "--quiet", "main")
  git(j$root, "merge", "side", error = FALSE)
  put("zeppelin")
  git(j$root, "commit", "--quiet", "-m", "Both")
  expect_match(publish(j)$reason, "must not be published")

  # The same in a plain commit, and a line that only looks like a header.
  expect_equal(added_lines(c("diff --git a/x b/x", "--- a/x", "+++ b/x", "@@ -1 +1,2 @@", "-gone", "+zeppelin", "+++ b/y")), c("diff --git a/x b/x", "x", "zeppelin", "++ b/y"))
})

test_that("tags are not pushed along", {
  j <- local_journal(git = TRUE)
  remote <- local_remote(j)
  git(j$root, "config", "push.followTags", "true")
  git(j$root, "tag", "-a", "v1", "-m", "Private words")
  write_page(j, day, entry())
  expect_equal(publish(j)$status, "published")
  expect_length(git_lines(remote$origin, "tag"), 0L)
})

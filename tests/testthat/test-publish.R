day <- "2026-12-10"

test_that("publishing commits the journal's files only, and pushes", {
  j <- local_journal(git = TRUE)
  remote <- local_remote(j)
  write_page(j, day, entry())
  writeLines("draft", file.path(j$root, "notes.txt"))
  plan <- publish_plan(j)
  expect_equal(plan$files$path[plan$files$publish], "2026/12/2026-12-10.md")

  result <- publish_journal(j)
  expect_equal(result$status, "published")
  expect_equal(git_changes(j$root)$path, "notes.txt")
  git(remote$other, "pull", "--quiet")
  expect_true(file.exists(file.path(remote$other, "2026/12/2026-12-10.md")))
  expect_equal(publish_journal(j)$status, "unchanged")
})

test_that("changes made elsewhere are kept", {
  j <- local_journal(git = TRUE)
  remote <- local_remote(j)
  writeLines("x", file.path(remote$other, "other.md"))
  git(remote$other, "add", "."); git(remote$other, "commit", "-qm", "Other"); git(remote$other, "push", "-q")
  write_page(j, day, entry())
  expect_equal(publish_journal(j)$status, "published")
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

  result <- publish_journal(j)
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
  result <- publish_journal(j)
  expect_equal(result$status, "committed")
  expect_equal(nrow(git_changes(j$root)), 0L)
  file.rename(paste0(remote$origin, ".away"), remote$origin)
  expect_equal(publish_journal(j)$status, "published")
})

test_that("forbidden patterns stop a page, and an older commit", {
  j <- local_journal(private = list(privacy = list(forbidden = "ada/secret\\b")), git = TRUE)
  local_remote(j)
  write_page(j, day, entry(summary = "See ada/secret."))
  result <- publish_journal(j)
  expect_equal(result$status, "blocked")
  expect_match(result$reason, "forbidden pattern")

  # Committed by hand, then removed: it is still in the history that a push would publish.
  git(j$root, "add", "."); git(j$root, "commit", "-qm", "By hand")
  write_page(j, day, entry(), read_page(j, day)$hash)
  result <- publish_journal(j)
  expect_equal(result$status, "committed")
  expect_match(result$reason, "must not be published")
  expect_equal(ahead_behind(j$root, "origin/main")[["ahead"]], 2L)
})

test_that("a forbidden pattern in a commit message is found, in a list too", {
  j <- local_journal(private = list(privacy = list(forbidden = "ada/secret\\b")), git = TRUE)
  local_remote(j)
  write_page(j, day, entry())
  result <- publish_journal(j, message = "Update\n\n- from ada/secret")
  expect_equal(result$status, "committed")
  expect_match(result$reason, "must not be published")
})

test_that("it publishes from the journal's branch only", {
  j <- local_journal(git = TRUE)
  write_page(j, day, entry())
  git(j$root, "switch", "-qc", "idea")
  result <- publish_journal(j)
  expect_match(result$reason, "idea")
  git(j$root, "switch", "-q", "main")
  result <- publish_journal(j)
  expect_match(result$reason, "no remote")
})

test_that("a failed render stops before the commit", {
  skip_if(!nzchar(Sys.which("quarto")))
  j <- local_journal(config = list(publish = list(render = TRUE)), git = TRUE)
  write_page(j, day, entry())
  result <- publish_journal(j)
  expect_equal(result$status, "blocked")
  expect_equal(nrow(git_changes(j$root)), 1L)

  writeLines("project:\n  type: website", file.path(j$root, "_quarto.yml"))
  result <- publish_journal(j)
  expect_match(result$reason, "no remote")
  expect_setequal(git_changes(j$root)$path, "_quarto.yml")
})

test_that("a page is rendered outside the journal", {
  skip_if(!nzchar(Sys.which("quarto")))
  j <- local_journal()
  write_page(j, day, entry())
  html <- render_page(j, day)
  expect_match(read_text(html), "Fixed the gears")
  expect_equal(list.files(file.path(j$root, "2026/12")), "2026-12-10.md")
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

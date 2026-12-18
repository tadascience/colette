day <- "2026-12-10"
api <- function(...) fake_github(
  prs = list(
    gh_item("ada/engine", 1, "Gears", "2026-12-10T09:00:00Z", merged = "2026-12-10T10:00:00Z"),
    gh_item("lab/secret", 2, "Hidden", "2026-12-10T09:00:00Z"),
    gh_item("other/thing", 3, "Elsewhere", "2026-12-10T09:00:00Z")
  ),
  issues = list(
    gh_item("ada/engine", 4, "Mine", "2026-12-10T09:00:00Z", closed = "2026-12-10T12:00:00Z", pr = FALSE),
    gh_item("ada/engine", 5, "Theirs", "2026-12-10T09:00:00Z", closed = "2026-12-10T12:00:00Z", pr = FALSE)
  ),
  commits = list(
    gh_commit("ada/engine", "Oil the gears\n\nMore", "2026-12-10T23:30:00.000+01:00"),
    gh_commit("ada/engine", "Merge", "2026-12-10T10:00:00Z", parents = 2L)
  ),
  private = "lab/secret", closers = list(`4` = "ada", `5` = "bob"), ...
)

test_that("only listed and public repositories are collected", {
  activity <- collect_activity(local_journal(), day, api = api())
  expect_setequal(activity$repo, "ada/engine")
  totals <- count_totals(activity)
  expect_equal(totals[["pr_opened"]], 1)
  expect_equal(totals[["pr_merged"]], 1)
  expect_equal(totals[["commit"]], 1)
  expect_equal(activity$title[activity$type == "commit"], "Oil the gears")
  expect_equal(activity$time[activity$type == "commit"], "23:30")
})

test_that("writing the journal is not activity", {
  j <- local_journal(git = TRUE)
  expect_null(j$repo)
  git(j$root, "remote", "add", "origin", "https://github.com/Lab/journal.git")
  github <- fake_github(prs = list(
    gh_item("lab/journal", 1, "Entry", "2026-12-10T09:00:00Z"), gh_item("lab/belts", 2, "Belts", "2026-12-10T09:00:00Z")
  ))
  before <- collect_activity(j, "2026-12-10", api = github)
  expect_setequal(before$repo, c("lab/journal", "lab/belts"))
  # Collected, counted and written about before it was left out.
  refresh_activity(j, "2026-12-10", github)
  write_page(j, "2026-12-10", "# 10 December 2026\n\n## journal\n\n## belts\n\nhttps://github.com/lab/journal/pull/1 https://github.com/lab/belts/pull/2")
  j <- journal(j$root)
  expect_equal(j$repo, "Lab/journal")
  expect_equal(collect_activity(j, "2026-12-10", api = github)$repo, "lab/belts")
  expect_equal(read_activity(j, "2026-12-10")$repo, "lab/belts")
  expect_equal(gather_month(j, "2026-12")$repos$repo, "lab/belts")
  expect_equal(as.character(month_rhythm(j, "2026-12")$rows$activity), "lab/belts")
})

test_that("an issue closed by somebody else is not the author's", {
  activity <- collect_activity(local_journal(), day, api = api())
  expect_equal(activity$number[activity$type == "issue_closed"], 4L)
  expect_equal(activity$actor[activity$type == "issue_closed_by_other"], "bob")
})

test_that("a repository of unknown visibility stops everything", {
  no_answer <- api()
  broken <- function(endpoint, ...) if (startsWith(endpoint, "GET /repos/ada/engine")) list() else no_answer(endpoint, ...)
  expect_error(collect_activity(local_journal(), day, api = broken), "private")
})

test_that("days are the author's, summer time included", {
  expect_equal(search_range("2026-12-10", "2026-12-10", "Europe/Paris"), "2026-12-10T00:00:00+01:00..2026-12-10T23:59:59+01:00")
  expect_equal(search_range("2026-03-29", "2026-03-29", "Europe/Paris"), "2026-03-29T00:00:00+01:00..2026-03-29T23:59:59+02:00")
  late <- fake_github(prs = list(gh_item("ada/engine", 1, "Late", "2026-12-09T23:30:00Z")))
  expect_equal(collect_activity(local_journal(), day, api = late)$day, day)
})

test_that("search results are paged, and too many is an error", {
  paged <- function(endpoint, q, per_page, page, ...) {
    list(total_count = 150L, incomplete_results = FALSE, items = as.list(if (page == 1) 1:100 else 101:150))
  }
  expect_length(search_github("issues", "x", paged), 150)
  expect_error(search_github("issues", "x", function(...) list(total_count = 1001L, items = list())), "1000 at most")
})

test_that("refreshing writes the files and fills the days in between", {
  j <- local_journal()
  refresh_activity(j, "2026-12-08", fake_github())
  activity <- refresh_activity(j, day, api())
  month <- read.csv(file.path(j$root, "2026/12/github-events.csv"))
  expect_equal(month$day, 8:10)
  expect_equal(unlist(month[3, ], use.names = FALSE), c(10, 1, 1, 2, 1))
  expect_equal(read.csv(file.path(j$root, "2026/github-events.csv"))$day, 342:344)
  by_repo <- read.csv(file.path(j$root, "2026/github-events-by-repo.csv"))
  expect_equal(by_repo, data.frame(day = 344L, repo = "ada/engine", events = 5L, commits = 1L))
  expect_equal(read_activity(j, day), activity, ignore_attr = TRUE)
  expect_equal(nrow(read_activity(j, "2026-12-09")), 0L)

  # Again, for one of the days: its rows are replaced, not added.
  refresh_activity(j, day, api())
  expect_equal(read.csv(file.path(j$root, "2026/12/github-events.csv")), month)
  expect_equal(read.csv(file.path(j$root, "2026/github-events-by-repo.csv")), by_repo)
})

test_that("a day collected before it was over is collected again", {
  j <- local_journal()
  refresh_activity(j, "2026-12-09", fake_github())
  late <- fake_github(prs = list(gh_item("ada/engine", 1, "Late", "2026-12-09T21:00:00Z")))
  refresh_activity(j, day, late)
  expect_equal(read.csv(file.path(j$root, "2026/12/github-events.csv"))$pr_opened, c(1, 0))
})

test_that("a failed collection writes nothing", {
  j <- local_journal()
  expect_error(refresh_activity(j, day, function(...) stop("offline")), "offline")
  expect_false(dir.exists(file.path(j$root, "2026")))
})

test_that("a scaffold passes the checks and says what is open", {
  j <- local_journal()
  activity <- collect_activity(j, day, api = api())
  text <- scaffold_entry(j, day, activity)
  expect_equal(nrow(check_page(j, day, text)), 0L)
  expect_match(text, "1 pull request opened, 1 pull request merged, 2 issues opened and 1 issue closed by Ada.", fixed = TRUE)
  expect_match(text, "- Gears (opened and merged). [ada/engine#1](https://github.com/ada/engine/pull/1)", fixed = TRUE)
  expect_match(text, "left open", fixed = TRUE)
  expect_match(escape_markdown("a [b](c) <x> `d`"), "a \\[b\\](c) \\<x\\> \\`d\\`", fixed = TRUE)
})

test_that("a month that was passed over is collected whole", {
  j <- local_journal()
  refresh_activity(j, "2026-10-20", fake_github())
  refresh_activity(j, "2026-12-02", fake_github())
  expect_null(read_counts(j, "2026/11/github-events.csv"))
  refresh_activity(j, "2026-11-30", fake_github())
  expect_equal(read_counts(j, "2026/11/github-events.csv")$day, 1:30)
})

test_that("collecting says how far it is, and never goes back", {
  j <- local_journal()
  told <- list()
  github <- fake_github(
    prs = list(gh_item("ada/engine", 1, "Gears", "2026-12-10T09:00:00Z")),
    issues = lapply(2:4, function(n) gh_item("lab/x", n, "Bug", "2026-12-10T09:00:00Z", closed = "2026-12-10T10:00:00Z", pr = FALSE)),
    closers = list("2" = "ada", "3" = "ada", "4" = "bob")
  )
  collect_activity(j, "2026-12-10", api = github, progress = function(done, text) told <<- c(told, list(list(done, text))))
  done <- vapply(told, function(x) x[[1]], 0)
  text <- vapply(told, function(x) x[[2]], "")
  expect_false(is.unsorted(done))
  expect_true(all(done >= 0 & done < 1))
  expect_true(all(c("Issues closed", "Who closed issue 3 of 3", "Commits", "Issues opened") %in% text))
})

test_that("activity that may be incomplete is known", {
  j <- local_journal()
  today <- journal_today(j)
  collected <- function(date, time) Sys.setFileTime(activity_file(j, date), as.POSIXct(paste(date, time), tz = "Europe/Paris"))
  expect_match(activity_gap(j, "2026-12-10"), "not been collected")
  expect_match(activity_gap(j, "2026-12"), "not been collected")
  expect_null(activity_gap(j, format(today + 1)))
  refresh_activity(j, "2026-12-10", fake_github())
  # It was collected today, long after that day.
  if (today > as.Date("2026-12-10")) expect_null(activity_gap(j, "2026-12-10"))
  collected("2026-12-10", "18:05:00")
  expect_equal(activity_gap(j, "2026-12-10"), "The activity of 10 December 2026 was collected at 18:05, before the day was over.")
  expect_match(activity_gap(j, "2026-12"), if (today > as.Date("2026-12-10")) "stops at 10 December 2026" else "18:05")
  # Before the files start: there is nothing to complete.
  expect_null(activity_gap(j, "2026-11"))
  # A month that is over, and that another computer collected.
  other <- local_journal()
  refresh_activity(other, "2026-11-30", fake_github())
  unlink(activity_file(other, "2026-11-30"))
  expect_null(activity_gap(other, "2026-11"))
  refresh_activity(other, today, fake_github())
  expect_null(activity_gap(other, month_of(today)))
  later <- Sys.time() + 121 * 60
  expect_match(activity_gap(other, month_of(today), later), "of today was collected at [0-9:]{5}, before")
})

# What gh::gh() raises when GitHub refuses a request.
github_refusal <- function(status, headers = list(), message = "You have exceeded a secondary rate limit.") {
  rlang::error_cnd(
    c("github_error", paste0("http_error_", status)),
    message = paste0("GitHub API error (", status, "): ", message), response_headers = headers
  )
}

test_that("GitHub asking to wait is said briefly, and it is not asked again until then", {
  withr::defer(rm(list = ls(github_pause), envir = github_pause))
  asked <- 0
  refusing <- function(...) {
    asked <<- asked + 1
    stop(github_refusal(403, list(`retry-after` = "120", `x-ratelimit-remaining` = "4000")))
  }
  e <- expect_error(collect_activity(local_journal(), day, api = refusing), class = "colette_github_pause")
  expect_match(conditionMessage(e), "asked too much")
  expect_no_match(conditionMessage(e), "Terms of Service")
  expect_equal(asked, 1)
  expect_gt(as.numeric(github_pause$until - Sys.time(), units = "secs"), 100)
  expect_error(collect_activity(local_journal(), day, api = api()), class = "colette_github_pause")
  expect_equal(asked, 1)
  github_pause$until <- Sys.time() - 1
  expect_s3_class(collect_activity(local_journal(), day, api = api()), "data.frame")
})

test_that("the time to wait comes from GitHub, or is a minute", {
  expect_equal(github_wait(github_refusal(403, list(`retry-after` = "30"))), 30)
  reset <- as.character(round(unclass(Sys.time())) + 300)
  expect_equal(github_wait(github_refusal(403, list(`x-ratelimit-remaining` = "0", `x-ratelimit-reset` = reset))), 300, tolerance = 2)
  expect_equal(github_wait(github_refusal(403)), 60)
  expect_equal(github_wait(github_refusal(429, message = "Too many")), 60)
  expect_null(github_wait(github_refusal(403, message = "Resource not accessible")))
  expect_null(github_wait(github_refusal(404, message = "Not Found")))
  expect_null(github_wait(simpleError("offline")))
})

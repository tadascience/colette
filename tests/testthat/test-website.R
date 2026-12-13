day <- "2026-12-10"

public_journal <- function(..., env = parent.frame()) {
  j <- local_journal(config = list(visibility = "public", title = "Ada's \"log\"", ...), git = TRUE, env = env)
  git(j$root, "remote", "add", "origin", "https://github.com/Ada/log.git")
  journal(j$root)
}

test_that("a public journal gets a website, and its own files are kept", {
  j <- public_journal()
  writeLines("mine", file.path(j$root, "index.qmd"))
  cat("*.tmp", file = file.path(j$root, ".gitignore"))
  expect_message(files <- add_website(j), "left as it is")
  expect_setequal(files, c(
    "_quarto.yml", "_website/title.lua", "_website/pages.lua", "_website/calendar.lua", "_website/feed.lua", "_website/style.css",
    ".github/workflows/website.yml", ".gitignore"
  ))
  expect_equal(readLines(file.path(j$root, "index.qmd")), "mine")
  expect_equal(readLines(file.path(j$root, ".gitignore"))[1:2], c("*.tmp", "/.quarto/"))
  site <- yaml::read_yaml(file.path(j$root, "_quarto.yml"))$website
  expect_equal(site$title, "Ada's \"log\"")
  expect_equal(site$`site-url`, "https://ada.github.io/log")
  workflow <- read_text(file.path(j$root, ".github/workflows/website.yml"))
  expect_no_match(workflow, "(?<![$]){{", perl = TRUE)
  # publish_journal() accepts them, and a second call has nothing to add.
  expect_true(all(files %in% publish_plan(j)$files$path))
  expect_length(suppressMessages(add_website(j)), 0)
})

test_that("only a journal declared public gets a website", {
  for (config in list(list(visibility = "private"), list())) {
    j <- local_journal(config = config, git = TRUE)
    git(j$root, "remote", "add", "origin", "https://github.com/ada/log.git")
    expect_error(add_website(j$root), "Only a public journal")
    expect_equal(nrow(git_changes(j$root)), 0L)
  }
})

test_that("the address is GitHub's, or the one given", {
  expect_equal(pages_url("Ada/log"), "https://ada.github.io/log")
  expect_equal(pages_url("Ada/ada.github.io"), "https://ada.github.io")
  expect_error(add_website(local_journal(config = list(visibility = "public"), git = TRUE)), "not on GitHub")
  j <- public_journal()
  expect_error(add_website(j, "example.org"), "must be an address")
  add_website(j, "https://example.org/log/")
  expect_equal(yaml::read_yaml(file.path(j$root, "_quarto.yml"))$website$`site-url`, "https://example.org/log")
})

test_that("the website shows the entries, the latest first, with their dates", {
  skip_if(!nzchar(Sys.which("quarto")))
  skip_if(package_version(trimws(processx::run("quarto", "--version")$stdout)) < "1.11", "Quarto is too old")
  j <- public_journal()
  add_website(j)
  # A journal without any entry is a website too.
  expect_true(file.exists(file.path(render_journal(j), "index.html")))

  for (other in c("2026-10-01", "2026-10-02", "2026-12-09")) write_page(j, other, entry(other))
  write_page(j, day, entry(summary = "Two things:\n- gears\n- steam"))
  write_page(j, "2026-12", "# December 2026\n\nA month of gears, through December\n12. It went well.")
  writeLines("secret", file.path(j$root, "notes.md"))
  site <- render_journal(j)
  page <- read_text(file.path(site, "2026/12", paste0(day, ".html")))
  expect_match(page, "<title>10 December 2026 ")
  expect_match(page, "<li>gears</li>")
  # The calendar: beside a day, and on the first page with the overviews.
  expect_match(page, '<a href="../../2026/12/2026-12-10.html" aria-label="10 December 2026" aria-current="page">10</a>', fixed = TRUE)
  expect_match(page, '<a href="../../2026/12/index.html">December 2026</a>', fixed = TRUE)
  first <- read_text(file.path(site, "index.html"))
  expect_match(first, 'journal-latest.*10 December 2026.*<li>gears</li>.*href="[^"]*2026-12-10.html#engine".*journal-card.*December 2026.*journal-calendar')
  # Its arrows lead to the nearest months with pages, and to nothing beyond.
  expect_match(page, 'href="../../2026/10/2026-10-02.html" aria-label="Previous month: October 2026"', fixed = TRUE)
  expect_no_match(page, "Next month")
  earlier <- read_text(file.path(site, "2026/10/2026-10-01.html"))
  expect_match(earlier, 'href="../../2026/12/index.html" aria-label="Next month: December 2026"', fixed = TRUE)
  expect_no_match(first, "Previous month")
  # A date at the start of a line is not a list.
  expect_match(first, "through December\\s+12. It went well")
  expect_false(any(grepl("notes|README|AGENTS|colette.yml", list.files(site, recursive = TRUE))))
  feed <- read_text(file.path(site, "index.xml"))
  expect_match(feed, "<title>10 December 2026</title>.*Thu, 10 Dec 2026 12:00:00 GMT.*Wed, 09 Dec 2026")
  home <- read_text(file.path(site, "index.html"))
  expect_match(home, "quarto-sidebar.*December 2026.*10 December 2026.*9 December 2026")

  # A day left out of the website is not in its calendar.
  config <- file.path(j$root, "_quarto.yml")
  write_text(config, sub('    - "[0-9]*/**/*.qmd"', '    - "[0-9]*/**/*.qmd"\n    - "!2026/12/2026-12-09.md"', read_text(config), fixed = TRUE))
  index <- file.path(j$root, "index.qmd")
  write_text(index, sub('*-[0-9]*.*md"', '*-[0-9]*.*md"\n    - "!2026/12/2026-12-09.md"', read_text(index), fixed = TRUE))
  expect_no_match(read_text(file.path(render_journal(j), "index.html")), "2026-12-09")
})

test_that("a journal leads to its website, and a page to where it was published", {
  pushed <- function(j) git(j$root, "update-ref", "refs/remotes/origin/main", "HEAD")
  j <- public_journal()
  expect_equal(journal_home(j), list(url = "https://github.com/Ada/log", on = "GitHub"))
  suppressMessages(add_website(j, "https://example.org/log"))
  expect_equal(journal_home(j), list(url = "https://example.org/log", on = "website"))
  write_page(j, day, entry())
  write_page(j, "2025-01-02", entry("2025-01-02"))
  write_page(j, "2026-12", "# December 2026")
  expect_equal(page_progress(j, day)$state, "written")
  git(j$root, "add", ".")
  git(j$root, "commit", "--quiet", "-m", "x")
  # Committed is not published.
  expect_null(published_page(j, day))
  pushed(j)
  expect_equal(published_page(j, day)$url, "https://example.org/log/2026/12/2026-12-10.html")
  expect_equal(published_page(j, "2026-12")$url, "https://example.org/log/2026/12/")
  expect_null(published_page(j, "2026-12-11"))
  expect_equal(page_progress(j, "2026-12-11")$state, "none")
  expect_equal(page_progress(j, day)$state, "published")
  keep_unsaved(j, day, "# other", read_page(j, day)$hash)
  expect_equal(page_progress(j, day)$state, "unsaved")
  forget_unsaved(j, day)
  write_page(j, day, entry(summary = "Changed."), read_page(j, day)$hash)
  expect_equal(page_progress(j, day)$state, "written")
  # Left out of the website, it is still in the repository.
  site <- file.path(j$root, "_quarto.yml")
  writeLines(sub("^    - index.qmd", "    - index.qmd\n    - \"!2025/0[1-9]/**\"", readLines(site)), site)
  expect_equal(published_page(j, "2025-01-02"), list(url = "https://github.com/Ada/log/blob/main/2025/01/2025-01-02.md", on = "GitHub"))
  expect_equal(published_page(j, day)$on, "website")

  closed <- local_journal(config = list(visibility = "private"), git = TRUE)
  expect_null(journal_home(closed))
  git(closed$root, "remote", "add", "origin", "https://github.com/ada/closed.git")
  expect_equal(journal_home(journal(closed$root))$url, "https://github.com/ada/closed")
})

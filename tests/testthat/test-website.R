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
    "_quarto.yml", "_website/title.lua", "_website/sidebar.lua", "_website/feed.lua", "_website/style.css",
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

  write_page(j, "2026-12-09", entry("2026-12-09"))
  write_page(j, day, entry(summary = "Two things:\n- gears\n- steam"))
  write_page(j, "2026-12", "# December 2026\n\nA month of gears.")
  writeLines("secret", file.path(j$root, "notes.md"))
  site <- render_journal(j)
  page <- read_text(file.path(site, "2026/12", paste0(day, ".html")))
  expect_match(page, "<title>10 December 2026 ")
  expect_match(page, "<li>gears</li>")
  expect_false(any(grepl("notes|README|AGENTS|colette.yml", list.files(site, recursive = TRUE))))
  feed <- read_text(file.path(site, "index.xml"))
  expect_match(feed, "<title>10 December 2026</title>.*Thu, 10 Dec 2026 12:00:00 GMT.*Wed, 09 Dec 2026")
  home <- read_text(file.path(site, "index.html"))
  expect_match(home, "quarto-sidebar.*December 2026.*10 December 2026.*9 December 2026")
})

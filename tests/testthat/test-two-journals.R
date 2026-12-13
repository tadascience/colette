day <- "2026-12-10"

# A public and a private journal that name the same memory.
local_pair <- function(env = parent.frame()) {
  public <- local_journal(config = list(title = "Open", visibility = "public"), env = env)
  # The same home as the first: its settings must stay where they are found.
  home <- Sys.getenv("COLETTE_HOME")
  private <- local_journal(config = list(title = "Closed", visibility = "private"), env = env)
  withr::local_envvar(COLETTE_HOME = home, .local_envir = env)
  memory <- withr::local_tempdir(.local_envir = env)
  for (j in list(public, private)) {
    path <- private_config_path(j$root)
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    yaml::write_yaml(list(memory = list(path = memory)), path)
  }
  list(public = journal(public$root), private = journal(private$root), memory = memory)
}

interviewed <- function(j, answer) {
  ai <- custom_ai(function(...) list(message = "Why?", finished = FALSE))
  interview <- ask_question(j, start_interview(j, day), ai)
  interview <- end_interview(j, give_answer(j, interview, answer, "public"))
  record_interview(j, interview, ai = NULL)
}

test_that("a visibility is public, private or not said", {
  expect_null(local_journal()$config$visibility)
  expect_true(is_private(local_journal(config = list(visibility = "private"))))
  expect_error(local_journal(config = list(visibility = "secret")), "visibility")
  path <- file.path(withr::local_tempdir(), "log")
  j <- create_journal(path, "ada", "ada/secret", timezone = "UTC", visibility = "private")
  expect_true(is_private(j))
  expect_match(read_text(file.path(path, "README.md")), "This journal is private")
  expect_no_match(read_text(file.path(path, "README.md")), "{{", fixed = TRUE)
  expect_no_match(read_text(file.path(path, "README.md")), "public GitHub")
})

test_that("only a private journal reads private repositories, and only those listed", {
  github <- fake_github(
    prs = list(
      gh_item("ada/engine", 1, "Gears", "2026-12-10T09:00:00Z"), gh_item("lab/secret", 2, "Plans", "2026-12-10T10:00:00Z"),
      gh_item("bob/secret", 3, "Other", "2026-12-10T11:00:00Z")
    ),
    private = c("lab/secret", "bob/secret")
  )
  pair <- local_pair()
  expect_equal(unique(collect_activity(pair$public, day, api = github)$repo), "ada/engine")
  expect_equal(unique(collect_activity(local_journal(), day, api = github)$repo), "ada/engine")
  expect_setequal(collect_activity(pair$private, day, api = github)$repo, c("ada/engine", "lab/secret"))
})

test_that("a journal is pushed only where GitHub confirms its visibility", {
  # A function, so that a mock ends with its turn.
  check <- function(kind) {
    j <- local_journal(config = list(visibility = kind), git = TRUE)
    remote <- local_remote(j)
    write_page(j, day, entry())
    before <- git_lines(remote$origin, "rev-parse", "main")
    other <- if (kind == "public") "ada/log" else character()

    # The remote is a directory: nobody can say.
    result <- publish_journal(j, api = fake_github())
    expect_equal(result$status, "committed")
    expect_match(result$reason, "not on GitHub")

    testthat::local_mocked_bindings(push_repos = function(...) "ada/log")
    result <- publish_journal(j, api = fake_github(private = other))
    expect_match(result$reason, "ada/log is (public|private) on GitHub")
    expect_match(publish_journal(j, api = function(...) stop("offline"))$reason, "does not say")
    expect_match(publish_journal(j, api = function(...) list())$reason, "does not say")
    # One of several places is enough to stop.
    testthat::local_mocked_bindings(push_repos = function(...) c("ada/log", "ada/copy"))
    expect_equal(publish_journal(j, api = fake_github(private = "ada/copy"))$status, "committed")
    expect_equal(git_lines(remote$origin, "rev-parse", "main"), before)

    testthat::local_mocked_bindings(push_repos = function(...) "ada/log")
    expect_equal(publish_journal(j, api = fake_github(private = setdiff("ada/log", other)))$status, "published")
  }
  check("public")
  check("private")
})

test_that("a push is checked where it goes, not where a fetch comes from", {
  j <- local_journal(git = TRUE)
  git(j$root, "remote", "add", "origin", "https://github.com/ada/log.git")
  expect_equal(push_repos(j$root), "ada/log")
  git(j$root, "config", "--add", "remote.origin.pushurl", "git@github.com:ada/copy.git")
  git(j$root, "config", "--add", "remote.origin.pushurl", "https://example.org/log.git")
  expect_equal(push_repos(j$root), c("ada/copy", NA))
})

test_that("nothing of the private journal reaches the public one, in the same memory", {
  pair <- local_pair()
  record <- interviewed(pair$private, "The plan is zeppelins.")
  expect_true(startsWith(normalizePath(record$path), normalizePath(file.path(pair$memory, basename(pair$private$root)))))
  keep_activity(pair$private, new_activity(day, "10:00", "lab/secret", "pr_opened", 2L, "Zeppelin plans", "u", "ada"), day, day)
  write_page(pair$private, day, entry(summary = "Zeppelins all day."))
  keep_unsaved(pair$private, day, "zeppelin", NULL)

  expect_equal(nrow(public_passages(pair$public, day)), 0L)
  expect_null(read_activity(pair$public, day))
  expect_null(read_unsaved(pair$public, day))
  expect_false(read_page(pair$public, day)$exists)

  # All that a model is given about the public journal, for the day, the next one, and the month.
  sent <- new.env()
  listen <- custom_ai(function(system, prompt, fields) {
    sent$all <- c(sent$all, system, prompt)
    list(text = "x", note = "x", message = "Why?", finished = TRUE)
  })
  write_page(pair$public, day, entry())
  draft_page(pair$public, day, "page", ai = listen)
  draft_page(pair$public, "2026-12", "page", ai = listen)
  ask_question(pair$public, start_interview(pair$public, "2026-12-11"), listen)
  expect_length(sent$all, 6L)
  expect_no_match(sent$all, "zeppelin|lab/secret", ignore.case = TRUE)
  # And the private one does use it.
  expect_equal(public_passages(pair$private, day)$answer, "The plan is zeppelins.")
})

test_that("a draft of a private journal does not say that its activity is public", {
  pair <- local_pair()
  expect_match(mark_drafted(pair$private, "# x"), "from GitHub activity", fixed = TRUE)
  expect_match(mark_drafted(pair$public, "# x"), "from public GitHub activity", fixed = TRUE)
})

test_that("several journals are opened together, and each works without the other", {
  pair <- local_pair()
  both <- open_journals(c(pair$public$root, pair$private$root))
  expect_length(both, 2L)
  expect_length(open_journals(pair$public), 1L)
  expect_error(open_journals(c(pair$public$root, pair$public$root)), "twice")
  expect_error(open_journals("nowhere"), "no directory")
  expect_warning(one <- open_journals(c("nowhere", pair$private$root)), "left out")
  expect_equal(names(one), names(both)[2])

  # Two of the same kind would read each other's interviews.
  third <- local_journal(config = list(visibility = "public"), private = list(memory = list(path = pair$memory)))
  expect_error(open_journals(list(pair$public, third)), "memory.path")

  ids <- names(both)
  expect_equal(asked_journal("", both), ids[1])
  expect_equal(asked_journal(paste0("?journal=", ids[2]), both), ids[2])
  expect_equal(asked_journal("?journal=other", both), ids[1])
})

test_that("a page says which journal it is, and whether it is private", {
  pair <- local_pair()
  both <- open_journals(list(pair$public, pair$private))
  page <- function(j, journals = both) as.character(htmltools::renderTags(app_ui(j, journals))$html)
  expect_match(page(pair$private), 'class="colette-brand private"', fixed = TRUE)
  expect_no_match(page(pair$public), 'class="colette-brand private"', fixed = TRUE)
  expect_match(page(pair$public), 'aria-current="page"[^>]*>\\s*Open')
  expect_match(page(pair$private), 'aria-current="page"[^>]*>\\s*Closed')
  for (id in names(both)) expect_match(page(pair$public), paste0("?journal=", id), fixed = TRUE)
  # Alone, a journal does not name the other.
  expect_no_match(page(pair$public, list(pair$public)), "Closed")
})

test_that("in a browser, one goes from a journal to the other, and writes in the one shown", {
  skip_on_cran()
  skip_if_not_installed("shinytest2")
  skip_if(is.null(tryCatch(chromote::find_chrome(), error = function(e) NULL)))
  pair <- local_pair()
  dir.create(dirname(toured_path()), recursive = TRUE, showWarnings = FALSE)
  write_text(toured_path(), "")
  source <- if (requireNamespace("pkgload", quietly = TRUE) && pkgload::is_dev_package("colette")) pkgload::pkg_path()
  withr::local_envvar(
    TEST_JOURNAL = paste(pair$public$root, pair$private$root, sep = "\n"), TEST_DAY = day, TEST_SOURCE = source %||% ""
  )
  app <- shinytest2::AppDriver$new(test_path("app"), load_timeout = 60000, timeout = 20000)
  withr::defer(app$stop())
  today <- format(journal_today(pair$public))
  type <- function(text) app$run_js(sprintf(
    "var t = document.querySelector('.colette-editor textarea'); t.value = '%s'; t.dispatchEvent(new Event('input', {bubbles: true}));", text
  ))
  open <- function(title) {
    app$run_js("window.old = true")
    app$run_js(sprintf("[...document.querySelectorAll('nav.journal a')].find(a => a.textContent.includes('%s')).click()", title))
    # Asked again and again from here: a wait inside the page ends with the page.
    there <- "window.old !== true && document.querySelector('#interview button') !== null"
    for (i in 1:100) {
      if (isTRUE(tryCatch(app$get_js(there), error = function(e) FALSE))) return(invisible())
      Sys.sleep(0.1)
    }
    stop("The other journal did not open.")
  }
  shown <- function() app$get_js("document.querySelector('nav.journal .here').textContent")
  text <- function() app$get_js("document.querySelector('.colette-editor textarea').value")

  write <- function() {
    app$run_js("document.querySelector('#tab [data-value=\"write\"]').click()")
    app$wait_for_js("document.querySelector('.colette-editor textarea') !== null")
  }
  expect_match(shown(), "Open")
  write()
  type("for everybody")
  open("Closed")
  write()
  expect_match(shown(), "Closed")
  expect_equal(text(), "")
  # What shinytest2 waits with is gone with the first page: wait for what is shown.
  says <- function(what) app$wait_for_js(sprintf("document.getElementById('saved').textContent.includes('%s')", what))
  type("for me")
  says("Not saved")
  app$run_js("document.getElementById('save').click()")
  app$wait_for_js("document.getElementById('saved').textContent.trim() === 'Saved'")
  expect_equal(read_page(pair$private, today)$text, "for me\n")
  expect_false(read_page(pair$public, today)$exists)
  open("Open")
  write()
  expect_equal(text(), "for everybody")
})

day <- "2026-12-10"

# Four journals: a person's and an organisation's, public and private. The interview is held in `mine`.
local_four <- function(env = parent.frame()) {
  kinds <- c(mine = "private", blog = "public", team = "private", org = "public")
  journals <- list()
  home <- NULL
  for (name in names(kinds)) {
    journals[[name]] <- local_journal(config = list(title = name, visibility = kinds[[name]]), env = env)
    if (is.null(home)) home <- Sys.getenv("COLETTE_HOME")
  }
  withr::local_envvar(COLETTE_HOME = home, .local_envir = env)
  roots <- vapply(journals, function(j) j$root, "")
  path <- private_config_path(roots[["mine"]])
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  yaml::write_yaml(list(interview = list(dispatch_to = as.list(unname(roots[-1])))), path)
  lapply(roots, journal)
}

answered <- function(j, ...) {
  interview <- start_interview(j, day)
  for (answer in list(...)) {
    interview$turns <- c(interview$turns, list(list(speaker = "colette", text = "Why?")))
    interview <- give_answer(j, interview, answer[1], answer[2])
  }
  end_interview(j, interview)
}

# What Colette suggests, for the four in order.
sorting <- function(...) {
  seen <- new.env()
  ai <- custom_ai(function(system, prompt, fields) {
    seen$system <- system
    seen$prompt <- prompt
    stats::setNames(list(...), names(fields))
  })
  list(ai = ai, seen = seen)
}

told <- function(journals) lapply(journals, function(j) public_passages(j, day)$answer)

test_that("one interview serves four journals, each with its own passages", {
  four <- local_four()
  interview <- answered(
    four$mine,
    c("We released the engine. I am not sure it was ready.", "public"),
    c("The client is late. I may leave in June.", "team"),
    c("Bob was rude.", "off-record")
  )
  colette <- sorting(
    "- I may leave in June.", "We released the engine.", "The client is late.\nI am not sure it was ready.", "We released the engine."
  )
  interview <- suggest_dispatch(four$mine, interview, colette$ai)
  expect_no_match(colette$seen$prompt, "Bob")
  expect_match(colette$seen$system, "`journal_3`: “team”", fixed = TRUE)
  expect_equal(sum(lengths(told(four))), 0L)

  record <- record_interview(four$mine, interview, NULL)
  expect_equal(told(four), list(
    mine = "I may leave in June.", blog = "We released the engine.",
    team = c("The client is late.", "I am not sure it was ready."), org = "We released the engine."
  ))
  expect_match(record$kept, "team: 2 passages")
  # The conversation is in one place, and what was off the record in none.
  files <- list.files(dirname(four$blog$data), recursive = TRUE, full.names = TRUE)
  expect_length(grep("[.]md$", files), 1L)
  for (file in files) expect_no_match(read_text(file), "Bob")
  elsewhere <- files[!grepl(basename(four$mine$data), files, fixed = TRUE)]
  expect_length(elsewhere, 3L)
  for (file in elsewhere) expect_no_match(read_text(file), "June")
  expect_no_match(draft_request(four$org, day, "page", "")$prompt, "June|late|ready")
})

test_that("a suggestion cannot go further than a mark, nor say what nobody said", {
  four <- local_four()
  interview <- answered(four$mine, c("The client is late.", "team"), c("Bob was rude.", "off-record"), c("It works.", "public"))
  colette <- sorting("none", "The client is late.\nIt works.", "Bob was rude.\nThe client is very late.\nThe cli", "The client is late.\nnone")
  interview <- suggest_dispatch(four$mine, interview, colette$ai)
  expect_equal(vapply(Filter(function(row) row$kept, interview$passages), function(row) row$text, ""), "It works.")

  # Nor can a person, or a list changed by hand.
  ids <- names(dispatch_journals(four$mine))
  interview$passages <- c(interview$passages, list(
    new_passage(ids[4], 2L, "The client is late.", TRUE), new_passage(ids[3], 4L, "Bob was rude.", TRUE)
  ))
  forged <- interview
  forged$passages <- list(new_passage(ids[4], 6L, "It never works.", TRUE))
  expect_error(record_interview(four$mine, forged, NULL), "not in the answer")
  record_interview(four$mine, interview, NULL)
  expect_equal(told(four), list(mine = character(), blog = "It works.", team = character(), org = character()))
})

test_that("a mark changed after the suggestion still counts", {
  four <- local_four()
  interview <- answered(four$mine, c("It works.", "public"), c("Bob left.", "public"))
  interview <- suggest_dispatch(four$mine, interview, sorting("none", "none", "Bob left.", "It works.\nBob left.")$ai)
  interview <- mark_answer(four$mine, interview, 4L, "off-record")
  interview <- mark_answer(four$mine, interview, 2L, "team")
  record_interview(four$mine, interview, NULL)
  expect_equal(sum(lengths(told(four))), 0L)
  saved <- read_text(interview_path(four$mine, interview$id))
  expect_no_match(saved, "Bob")
})

test_that("nothing leaves unless it is chosen", {
  four <- local_four()
  interview <- answered(four$mine, c("It works.", "public"))
  record_interview(four$mine, interview, NULL)
  expect_equal(told(four), list(mine = "It works.", blog = character(), team = character(), org = character()))
})

test_that("a failed write keeps nothing, and the interview can be recorded again", {
  four <- local_four()
  interview <- answered(four$mine, c("It works.", "public"))
  interview <- suggest_dispatch(four$mine, interview, sorting("none", "It works.", "none", "It works.")$ai)
  # A file where the directory of the last journal should be.
  writeLines("x", file.path(dirname(data_file(four$org, "x")), "memory"))
  expect_error(suppressWarnings(record_interview(four$mine, interview, NULL)), "Nothing was kept")
  expect_length(told(four)$blog, 0L)
  unlink(file.path(four$org$data, "memory"))
  record_interview(four$mine, interview, NULL)
  expect_equal(told(four)$org, "It works.")
})

test_that("passages never replace another interview of the same day", {
  four <- local_four()
  send <- function(text) {
    interview <- answered(four$mine, c(text, "public"))
    record_interview(four$mine, suggest_dispatch(four$mine, interview, sorting("none", text, "none", "none")$ai), NULL)
  }
  send("One.")
  # The same name again, as when the private data was lost.
  unlink(c(file.path(four$mine$data, "memory"), file.path(four$mine$data, "interviews")), recursive = TRUE)
  send("Two.")
  expect_setequal(told(four)$blog, c("One.", "Two."))
})

test_that("only a private journal holds the interviews of others, and it brings them", {
  four <- local_four()
  expect_length(open_journals(four$mine$root), 4L)
  expect_length(open_journals(four$blog$root), 1L)
  both <- open_journals(c(four$org$root, four$mine$root))
  expect_length(both, 4L)
  homes <- interview_homes(both)
  expect_equal(homes[[1]]$root, four$mine$root)
  expect_null(homes[[2]])
  expect_error(
    local_journal(config = list(visibility = "public"), private = list(interview = list(dispatch_to = four$org$root))), "not a private"
  )
})

test_that("the interviewer knows the day in every journal, and a draft does not", {
  four <- local_four()
  keep_activity(four$team, new_activity(day, "10:00", "lab/secret", "pr_opened", 2L, "Zeppelins", "u", "ada"), day, day)
  keep_activity(four$org, new_activity(day, "10:00", "lab/open", "pr_opened", 3L, "Balloons", "u", "ada"), day, day)
  prompt <- question_request(four$mine, start_interview(four$mine, day))$prompt
  expect_match(prompt, "Zeppelins")
  expect_match(prompt, "Balloons")
  expect_no_match(draft_request(four$org, day, "page", "")$prompt, "Zeppelins")
  expect_no_match(question_request(four$org, start_interview(four$org, day))$prompt, "Zeppelins")
})

test_that("in the application, Colette sorts, the person changes it, and the record is written", {
  four <- local_four()
  today <- format(journal_today(four$mine))
  interview <- start_interview(four$mine, today)
  interview$turns <- list(list(speaker = "colette", text = "Why?"))
  interview <- end_interview(four$mine, give_answer(four$mine, interview, "It works. I am tired.", "public"))
  ai <- custom_ai(function(system, prompt, fields) {
    if ("later" %in% names(fields)) return(list(interpretation = "Tired.", later = "- Rest"))
    stats::setNames(list("I am tired.", "It works.", "none", "It works."), names(fields))
  })
  ready <- function(session, state) for (i in 1:30) if (state$thinking) { later::run_now(0.1); session$flushReact() }
  shiny::testServer(app_server(four$mine, ai, fake_github()), {
    expect_match(output$interview$html, "Where it goes")
    session$setInputs(interview_dispatch = 1)
    ready(session, state)
    rows <- state$interview$passages
    last <- which(vapply(rows, function(row) row$journal == journal_id(four$org$root) && row$kept, logical(1)))
    expect_length(last, 1L)
    session$setInputs(passage = list(row = last, kept = FALSE))
    expect_false(read_interview(four$mine, interview$id)$passages[[last]]$kept)
    session$setInputs(interview_record = 1)
    ready(session, state)
    expect_true(state$interview$recorded)
    # What is shown follows a moment later.
    for (i in 1:3) { later::run_now(0.02); session$flushReact() }
    expect_match(output$interview$html, "blog</a>\\s*<span[^>]*>not written yet")
  })
  said <- lapply(four, function(j) public_passages(j, today)$answer)
  expect_equal(said, list(mine = "I am tired.", blog = "It works.", team = character(), org = character()))
  the_day_before <- format(as.Date(today) - 1)
  shiny::testServer(app_server(four$blog, NULL, fake_github(), home = four$mine), {
    # It has its passages, and says that the entry is still to be written.
    expect_match(output$interview$html, "Its entry is not written yet.*Draft the entry")
    session$setInputs(go = the_day_before)
    expect_match(output$interview$html, "One interview serves all your journals")
  })
})

test_that("what is for the team, or for oneself, goes no further", {
  four <- local_four()
  interview <- answered(four$mine, c("For all.", "public"), c("For us.", "team"), c("For me.", "me"), c("For nobody.", "off-record"))
  all <- "For all.\nFor us.\nFor me.\nFor nobody."
  record_interview(four$mine, suggest_dispatch(four$mine, interview, sorting(all, all, all, all)$ai), NULL)
  expect_equal(told(four), list(
    mine = c("For all.", "For us.", "For me."), blog = "For all.", team = c("For all.", "For us."), org = "For all."
  ))
})

test_that("in a journal alone, the marks mean the same", {
  for (kind in c("public", "private")) {
    j <- local_journal(config = list(visibility = kind))
    record_interview(j, answered(j, c("For all.", "public"), c("For us.", "team"), c("For me.", "me")), NULL)
    expect_equal(public_passages(j, day)$answer, c("For all.", if (kind == "private") "For us."))
  }
})

test_that("an answer marked internal, from before, is for oneself", {
  j <- local_journal(config = list(visibility = "private"), private = list(interview = list(default_mark = "internal")))
  expect_equal(j$private$interview$default_mark, "me")
  interview <- answered(j, c("Between us.", "public"))
  interview$turns[[2]]$mark <- "internal"
  save_interview(j, interview)
  record_interview(j, read_interview(j, interview$id), NULL)
  expect_equal(nrow(public_passages(j, day)), 0L)
})

test_that("only journals that follow repositories are said to miss activity", {
  four <- local_four()
  file <- file.path(four$blog$root, "colette.yml")
  config <- yaml::read_yaml(file)
  config$sources$repos <- list()
  yaml::write_yaml(config, file)
  shiny::testServer(app_server(four$mine, NULL, fake_github()), {
    # As when it was collected, and got old.
    state$looking <- NULL
    session$flushReact()
    expect_match(output$interview_gaps$html, "in mine, team and org.", fixed = TRUE)
  })
})

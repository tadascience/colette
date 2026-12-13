test_that("each step of the tour points at something in the application", {
  page <- as.character(htmltools::renderTags(app_ui(local_journal()))$html)
  for (step in tour_steps()) {
    expect_true(nzchar(step$title) && nzchar(step$text))
    # One or two sentences: it is read standing up.
    expect_lt(nchar(step$text), 260)
    if (is.null(step$at)) next
    name <- sub("^#", "", gsub("\\[data-value='|'\\]", "", step$at))
    expect_match(page, sprintf('(id|data-value)="%s"', name))
  }
  expect_match(page, "data-tour")
})

test_that("the tour opens by itself once", {
  j <- local_journal()
  sent <- character()
  listening <- function() {
    session <- shiny::MockShinySession$new()
    session$sendCustomMessage <- function(type, message) sent <<- c(sent, type)
    session
  }
  shiny::testServer(app_server(j, NULL, fake_github()), session$setInputs(toured = TRUE), session = listening())
  expect_equal(sent, "colette-tour")
  shiny::testServer(app_server(j, NULL, fake_github()), session$setInputs(tab = "write"), session = listening())
  expect_equal(sent, "colette-tour")
})

test_that("the heart leads to the repository and to its sponsors page", {
  page <- as.character(htmltools::renderTags(app_ui(local_journal()))$html)
  expect_match(page, 'aria-label="Show colette some love"', fixed = TRUE)
  for (href in c("https://github.com/tadascience/colette", "https://github.com/sponsors/tadascience")) {
    expect_match(page, sprintf('href="%s" target="_blank" rel="noopener"', href), fixed = TRUE)
  }
})

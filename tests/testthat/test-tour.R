test_that("the tour is short, and in the application", {
  guide <- colette_tour()
  scenes <- as.data.frame(guide)
  expect_true(all(nzchar(scenes$title) & nzchar(scenes$text)))
  # One or two sentences: it is read standing up.
  expect_true(all(nchar(scenes$text) < 260))
  expect_lt(sum(scenes$seconds), 60)

  page <- as.character(htmltools::renderTags(app_ui(local_journal()))$html)
  expect_match(page, 'data-trailer-tour="tour"', fixed = TRUE)
  expect_match(page, 'id="tour_button"', fixed = TRUE)
})

test_that("the tour opens by itself once", {
  j <- local_journal()
  sent <- character()
  listening <- function() {
    session <- shiny::MockShinySession$new()
    session$sendCustomMessage <- function(type, message) sent <<- c(sent, type)
    session
  }
  shiny::testServer(app_server(j, NULL, fake_github()), session$setInputs(tour_ended = "closed"), session = listening())
  expect_equal(sent[sent == "trailer-start"], "trailer-start")
  expect_true(file.exists(toured_path()))
  shiny::testServer(app_server(j, NULL, fake_github()), session$setInputs(tab = "write"), session = listening())
  expect_equal(sent[sent == "trailer-start"], "trailer-start")
})

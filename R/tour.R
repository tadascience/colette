# The tour: what colette does, told next to where it does it. It only looks: no step collects, asks, saves or publishes.
#
# The steps are here, and inst/www/tour.js moves from one to the next. `at` is what a step points at, and `tab` the tab to
# open first. A step whose place is not on the screen is shown in the middle.

tour_steps <- function() list(
  list(
    title = "Welcome to colette",
    text = "A journal of your work, in ten minutes at the end of the day. This tour takes one minute, and changes nothing in your journal."
  ),
  list(
    title = "Choose a day", at = "#calendar",
    text = "Each day has a page. The shaded ones are written. Months and years have a page too, with the buttons at the top."
  ),
  list(
    title = "See where you worked", at = "[data-value='interview']", tab = "interview",
    text = "Colette reads your pull requests, issues and commits on GitHub, and shows how the day went. The Activity tab has the list."
  ),
  list(
    title = "Be interviewed", at = "[data-value='interview']", tab = "interview",
    text = paste(
      "Then one question at a time, about what the activity does not say. You mark who may read each answer.",
      "At the end, Colette tells you what they understood, and you agree or correct it. This needs AI."
    )
  ),
  list(
    title = "Tell it in your words", at = "[data-value='write']", tab = "write",
    text = "Write on the left, and see the page on the right. What you type is kept as you go, and goes into the journal when you save."
  ),
  list(
    title = "Look back", at = "[data-value='graphs']", tab = "graphs",
    text = "See how a day went, or a month, or a year, and add the graph to the page if you like it."
  ),
  list(
    title = "Publish when you are ready", at = "#publish",
    text = "Nothing leaves this computer for your journal's repository until you say so. You see the list of files first."
  ),
  list(
    title = "With or without AI", at = "#ai_status",
    text = paste(
      "Interviews and drafts need AI, and the rest does not.",
      "Set it up here when you want, with a plan, a key, or a model on your computer. It is asked only when you click."
    )
  )
)

tour_button <- function() {
  htmltools::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary", `data-tour` = NA, "Tour")
}

tour_dialog <- function() {
  steps <- tour_steps()
  n <- length(steps)
  htmltools::tagList(
    htmltools::tags$script(src = "colette/tour.js"),
    htmltools::tags$dialog(
      id = "tour", class = "colette-tour", `aria-labelledby` = "tour_title_1",
      htmltools::div(class = "spot"),
      htmltools::div(
        class = "tour-card",
        lapply(seq_len(n), function(i) {
          step <- steps[[i]]
          htmltools::div(
            class = "step", hidden = NA, `data-at` = step$at, `data-tab` = step$tab,
            htmltools::div(
              class = "d-flex gap-2 align-items-center mb-2",
              if (i == 1) htmltools::img(src = "colette/colette.svg", alt = "", width = 48, height = 48),
              htmltools::h2(class = "h5 mb-0", id = paste0("tour_title_", i), step$title)
            ),
            htmltools::p(step$text),
            htmltools::div(class = "colette-legend mb-2", sprintf("%d of %d", i, n))
          )
        }),
        htmltools::div(
          class = "d-flex gap-2",
          htmltools::tags$button(type = "button", class = "btn btn-sm btn-link me-auto ps-0", `data-move` = "end", "Skip the tour"),
          htmltools::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary", `data-move` = "-1", "Back"),
          htmltools::tags$button(type = "button", class = "btn btn-sm btn-primary", `data-move` = "1", "Next")
        )
      )
    )
  )
}

# Offered once to a person, not once for each of their journals.
toured_path <- function() file.path(colette_dir("data"), "toured")

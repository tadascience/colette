# The tour: what colette does, told next to where it does it. It only looks: no scene collects, asks, saves or
# publishes. It is written with trailer, which shows it, and tells the server how it ends.
#
# Its scenes point at what is always on the screen, whatever the step: the steps themselves are panels that the
# server opens, which a tour cannot open without changing what is shown.

colette_tour <- function() {
  trailer::tour("tour", previous_label = "Back") |>
    trailer::scene(
      "Welcome to colette",
      "A journal of your work, in ten minutes at the end of the day. This tour takes one minute, and changes nothing in your journal."
    ) |>
    trailer::scene(
      "Choose a day",
      "Each day has a page, and each month too. The calendar is here: the shaded days are written.",
      at = "open_calendar"
    ) |>
    trailer::scene(
      "A day or a month",
      "Go from one to the other, or to the one before or after.",
      at = "[aria-label=Period]"
    ) |>
    trailer::scene(
      "Two steps",
      paste(
        "The overview shows what you did on GitHub, and next to it the interview asks about what it does not say: why, what was hard,",
        "what comes next. Then you write the page, with a preview."
      ),
      at = "[aria-label=Steps]"
    ) |>
    trailer::scene(
      "Publish when you are ready",
      "Nothing leaves this computer for your journal's repository until you say so. You see the list of files first.",
      at = "publish"
    ) |>
    trailer::scene(
      "With or without AI",
      "Interviews and drafts need AI, and the rest does not. Set it up here when you want. It is asked only when you click.",
      at = "ai_status", side = "bottom"
    )
}

tour_button <- function() {
  trailer::tour_button(colette_tour(), "Tour", class = "btn-sm btn-outline-secondary")
}

# Offered once to a person, not once for each of their journals.
toured_path <- function() file.path(colette_dir("data"), "toured")

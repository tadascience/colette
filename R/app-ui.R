# What is shown. There are two kinds of page, a day and a month, and both go through the same steps:
#
# - look: what happened, and next to it the interview, one question at a time;
# - write: the page, with a preview.
#
# There is no sidebar: everything that is not the page is in the bar at the top, and the calendar opens from it.

app_ui <- function(journal) {
  shiny::addResourcePath("colette", system.file("www", package = "colette"))
  bslib::page_fillable(
    title = paste(journal$config$title, "\u00b7 colette"),
    lang = "en",
    theme = bslib::bs_theme(version = 5, primary = "#a64e76"),
    padding = 0, gap = 0,
    trailer::use_tour(colette_tour()),
    htmltools::tags$head(
      htmltools::tags$link(rel = "stylesheet", href = "colette/colette.css"),
      htmltools::tags$link(rel = "icon", type = "image/svg+xml", href = "colette/colette.svg"),
      htmltools::tags$script(src = "colette/interview.js")
    ),
    htmltools::div(class = "navbar navbar-static-top colette-navbar", htmltools::div(class = "container-fluid", brand_bar(journal))),
    bslib::as_fill_carrier(htmltools::tags$main(
      class = "bslib-page-main bslib-gap-spacing colette-main",
      shiny::uiOutput("exposed"),
      bslib::navset_hidden(
        id = "step",
        # What happened on the left, and what Colette asks about it on the right: the questions are answered with the day in sight.
        bslib::nav_panel_hidden("look", scrolling(
          shiny::uiOutput("notice"),
          htmltools::div(
            class = "colette-overview",
            htmltools::div(class = "colette-overview-day", shiny::uiOutput("look")),
            htmltools::div(class = "colette-overview-talk", shiny::uiOutput("talk"), shiny::uiOutput("write_link"))
          )
        )),
        bslib::nav_panel_hidden("write", write_ui())
      )
    ))
  )
}

# The application's name, and the journal's: the pages that are published carry neither.
brand_bar <- function(journal) {
  htmltools::div(
    class = "colette-brand",
    htmltools::img(src = "colette/colette.svg", alt = "", width = 40, height = 40),
    htmltools::span(class = "name", "colette"),
    # The page, its steps and what can be done with it stay at the top, as long as the step below is.
    htmltools::span(
      class = "colette-page-bar",
      shiny::uiOutput("page_header", inline = TRUE), shiny::uiOutput("steps", inline = TRUE), shiny::uiOutput("page_actions", inline = TRUE)
    ),
    htmltools::span(
      class = "colette-about",
      htmltools::span(class = "journal", shiny::uiOutput("journal_name", inline = TRUE)),
      # In sight from every step: whether a model can be asked, and which one.
      shiny::uiOutput("ai_status", inline = TRUE),
      tour_button()
    )
  )
}

# Whether it is public or private is always in sight: it decides what is read, and who will read the page.
journal_name <- function(journal) {
  kind <- known_visibility(journal)
  home <- journal_home(journal)
  htmltools::tagList(
    htmltools::strong(journal$config$title),
    if (!is.null(kind)) htmltools::span(class = "colette-visibility", if (kind == "private") "Private" else "Public"),
    if (!is.null(home)) link_out(home, if (home$on == "website") "Website" else "GitHub", class = "ms-2")
  )
}

# As long as what it holds, and it scrolls. Otherwise its parts are squeezed to fit the window.
scrolling <- function(...) bslib::card_body(fillable = FALSE, htmltools::div(class = "colette-step", ...))

write_ui <- function() {
  bslib::card_body(
    padding = 0, gap = "0.5rem", fillable = TRUE,
    htmltools::div(class = "colette-draft", shiny::uiOutput("draft")),
    bslib::layout_columns(
      col_widths = c(6, 6), fill = TRUE, min_height = "420px",
      htmltools::div(class = "colette-editor", shiny::uiOutput("editor", fill = TRUE, style = "height:100%")),
      shiny::uiOutput("preview", fill = TRUE)
    )
  )
}

# A button that sends a value, for lists whose length changes.
value_button <- function(input, value, label, ...) {
  htmltools::tags$button(
    type = "button", ...,
    onclick = sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'})", input, jsonlite::toJSON(value, auto_unbox = TRUE)),
    label
  )
}

calendar_ui <- function(month, selected, entries, unsaved, today) {
  # A month's page is about the month: its days would choose nothing on it.
  if (parse_period(selected)$kind == "month") return(year_ui(month, selected, entries, unsaved, today))
  p <- parse_period(month)
  days <- seq(p$first, p$last, by = "day")
  blank <- (as.POSIXlt(p$first)$wday + 6L) %% 7L
  cells <- lapply(format(days), function(day) {
    is_entry <- day %in% entries
    value_button(
      "go", day, as.integer(substr(day, 9, 10)),
      class = paste(c(
        if (is_entry) "entry", if (day == today) "today", if (day == selected) "selected", if (day %in% unsaved) "unsaved"
      ), collapse = " "),
      disabled = if (day > today) NA,
      `aria-current` = if (day == selected) "date",
      `aria-label` = paste0(period_title(day), if (is_entry) ", has an entry", if (day %in% unsaved) ", not saved")
    )
  })
  htmltools::tagList(
    htmltools::div(
      class = "colette-month mb-2",
      value_button("month", step_period(month, -1), "\u2039", class = "btn btn-sm btn-light", `aria-label` = "Previous month"),
      value_button(
        "go", month, period_title(month), class = "btn btn-sm btn-link title", title = "Open the month",
        `aria-current` = if (month == selected) "date"
      ),
      value_button("month", step_period(month, 1), "\u203a", class = "btn btn-sm btn-light", `aria-label` = "Next month")
    ),
    htmltools::div(
      class = "colette-calendar",
      lapply(c("Mo", "Tu", "We", "Th", "Fr", "Sa", "Su"), function(d) htmltools::span(class = "weekday", d)),
      lapply(seq_len(blank), function(i) htmltools::span()),
      cells
    ),
    htmltools::div(class = "colette-legend mt-2", "Shaded: has an entry. Dot: not saved.")
  )
}

# The months of the year that `month` is in. `entries` are the months that have a page.
year_ui <- function(month, selected, entries, unsaved, today) {
  year <- substr(month, 1, 4)
  this_month <- month_of(today)
  cells <- lapply(sprintf("%s-%02d", year, 1:12), function(m) {
    is_entry <- m %in% entries
    value_button(
      "go", m, month.abb[as.integer(substr(m, 6, 7))],
      class = paste(c(
        if (is_entry) "entry", if (m == this_month) "today", if (m == selected) "selected", if (m %in% unsaved) "unsaved"
      ), collapse = " "),
      disabled = if (m > this_month) NA,
      `aria-current` = if (m == selected) "date",
      `aria-label` = paste0(period_title(m), if (is_entry) ", has a page", if (m %in% unsaved) ", not saved")
    )
  })
  htmltools::tagList(
    htmltools::div(
      class = "colette-month mb-2",
      value_button("month", sprintf("%d-%s", as.integer(year) - 1L, substr(month, 6, 7)), "\u2039", class = "btn btn-sm btn-light", `aria-label` = "Previous year"),
      htmltools::span(class = "title", year),
      value_button("month", sprintf("%d-%s", as.integer(year) + 1L, substr(month, 6, 7)), "\u203a", class = "btn btn-sm btn-light", `aria-label` = "Next year")
    ),
    htmltools::div(class = "colette-calendar months", cells),
    htmltools::div(class = "colette-legend mt-2", "Shaded: has a page. Dot: not saved.")
  )
}

calendar_icon <- function() {
  htmltools::HTML(paste0(
    '<svg xmlns="http://www.w3.org/2000/svg" width="14" height="14" viewBox="0 0 16 16" fill="none" stroke="currentColor" stroke-width="1.5" aria-hidden="true">',
    '<rect x="1.75" y="2.75" width="12.5" height="11.5" rx="1.5"/><path d="M1.75 6.25h12.5M5 1.25v3M11 1.25v3"/></svg>'
  ))
}

# Day or month, and the one before or after. `day` is where to go back to.
period_nav <- function(period, day, today) {
  kind <- parse_period(period)$kind
  later <- step_period(period, 1)
  htmltools::div(
    class = "d-flex gap-2", role = "navigation", `aria-label` = "Period",
    htmltools::div(class = "btn-group", lapply(c(Day = "day", Month = "month"), function(k) {
      value_button(
        "go", if (k == kind) period else period_at(day, k), if (k == "day") "Day" else "Month",
        class = paste("btn btn-sm", if (k == kind) "btn-secondary" else "btn-outline-secondary"),
        `aria-current` = if (k == kind) "true"
      )
    })),
    htmltools::div(
      class = "btn-group",
      value_button("go", step_period(period, -1), "\u2039", class = "btn btn-sm btn-outline-secondary", `aria-label` = paste("Previous", kind)),
      # The calendar opens over the page, from the date it changes, and leaves the width to the page. It stays open while one
      # goes from month to month, and goes with the page that is chosen in it: this bar is drawn again.
      htmltools::div(
        class = "btn-group",
        htmltools::tags$button(
          id = "open_calendar", type = "button", class = "btn btn-sm btn-outline-secondary rounded-0", `aria-label` = "Calendar",
          `data-bs-toggle` = "dropdown", `data-bs-auto-close` = "outside", `aria-expanded` = "false",
          calendar_icon()
        ),
        htmltools::div(class = "dropdown-menu p-3 colette-calendar-box", shiny::uiOutput("calendar"))
      ),
      value_button(
        "go", later, "\u203a", class = "btn btn-sm btn-outline-secondary", `aria-label` = paste("Next", kind),
        disabled = if (parse_period(later)$first > as.Date(today)) NA
      )
    )
  )
}

step_nav <- function(step) {
  steps <- c(look = "Overview", write = "Write")
  htmltools::div(
    class = "btn-group", role = "navigation", `aria-label` = "Steps",
    lapply(names(steps), function(s) value_button(
      "open_step", s, steps[[s]], class = paste("btn btn-sm", if (s == step) "btn-secondary" else "btn-outline-secondary"),
      `aria-current` = if (s == step) "step"
    ))
  )
}

# ---- look ----

data_image <- function(file, alt) {
  on.exit(unlink(file))
  htmltools::div(class = "colette-graph", htmltools::img(
    alt = alt, src = paste0("data:image/png;base64,", gsub("\n", "", jsonlite::base64_enc(readBin(file, "raw", file.size(file)))))
  ))
}

# A graph for the screen only. NULL when there is nothing to draw.
graph_view <- function(journal, period) {
  if (parse_period(period)$kind == "month") {
    plot <- tryCatch(plot_activity(journal, period), colette_no_activity = function(e) NULL)
    if (!is.null(plot)) data_image(graph_image(plot), graph_alt(period))
  } else if (nrow(day <- day_activity(journal, period))) {
    plot <- plot_day(journal, period)
    file <- graph_image(plot)
    data_image(file, paste("Activity during", period_title(period), "by repository and hour"))
  }
}

# Under the interview: the page can always be written without it.
write_link <- function(stage, has_ai, busy, written) {
  label <- if (written) "Open the page" else if (has_ai && stage == "none") "Write without an interview" else "Write the page"
  htmltools::div(class = "colette-next", shiny::actionButton(
    "start_writing", label, class = if (has_ai) "btn-link" else "btn-primary btn-lg", disabled = busy
  ))
}

day_view <- function(journal, date, graph) {
  activity <- read_activity(journal, date)
  day <- day_activity(journal, date)
  htmltools::tagList(
    graph,
    if (nrow(day)) htmltools::p(class = "totals text-secondary text-center", day_totals(day))
    else if (!is.null(activity)) htmltools::p(class = "text-secondary", "Nothing on GitHub that day. There may still be something to tell."),
    if (!is.null(activity) && nrow(activity)) activity_list(activity)
  )
}

activity_list <- function(activity) {
  did <- c(
    pr_opened = "Opened PR", pr_merged = "Merged PR", pr_closed = "Closed PR", issue_opened = "Opened issue",
    issue_closed = "Closed issue", issue_closed_by_other = "Closed by someone else", commit = "Commit"
  )
  htmltools::tags$details(
    class = "mt-3", htmltools::tags$summary("The list"),
    lapply(split(activity, activity$repo), function(rows) {
      rows <- rows[order(rows$time), ]
      htmltools::div(
        class = "mt-2", htmltools::strong(rows$repo[1]),
        htmltools::tags$ul(class = "list-unstyled ms-3", lapply(seq_len(nrow(rows)), function(i) {
          htmltools::tags$li(
            htmltools::span(class = "text-secondary", rows$time[i], did[[rows$type[i]]]), " ",
            htmltools::a(href = rows$url[i], target = "_blank", rel = "noopener", rows$title[i])
          )
        }))
      )
    })
  )
}

month_view <- function(journal, month, graph) {
  gathered <- gather_month(journal, month)
  counts <- gathered$counts
  days <- gathered$days
  status <- c(draft = "Draft", edited = "Edited", revised = "Edited, since revised")
  htmltools::tagList(
    graph,
    if (!is.null(gathered$checked)) htmltools::p(
      class = "totals text-secondary text-center",
      paste(counts[counted_types], c("PRs opened", "PRs merged", "issues opened", "issues closed"), collapse = " \u00b7 ")
    ),
    if (!any(days$exists)) htmltools::p(class = "text-secondary", "No day of this month has an entry yet: a review is written from them."),
    if (nrow(days)) htmltools::div(class = "table-responsive mt-3", htmltools::tags$table(
      class = "table table-sm",
      htmltools::tags$tbody(lapply(seq_len(nrow(days)), function(i) {
        day <- days[i, ]
        htmltools::tags$tr(
          htmltools::tags$td(value_button("go", day$date, period_title(day$date), class = "btn btn-link btn-sm p-0 text-nowrap")),
          htmltools::tags$td(class = "text-nowrap", if (!day$exists) {
            htmltools::span(class = "text-warning-emphasis", "No entry")
          } else if (is.na(day$status)) "Written" else status[[day$status]]),
          htmltools::tags$td(day$summary)
        )
      }))
    ))
  )
}

notice_view <- function(text, label) {
  htmltools::div(
    class = "d-flex gap-2 align-items-center flex-wrap mb-3",
    htmltools::span(class = "text-warning-emphasis small", style = "white-space: pre-wrap", text),
    shiny::actionButton("look_again", label, class = "btn-sm btn-outline-primary")
  )
}

exposed_view <- function(journal) {
  htmltools::div(
    class = "alert alert-danger mb-0", role = "alert",
    htmltools::p(htmltools::strong("This journal is public now. "), exposure_warning(journal)),
    htmltools::p("Until you decide, nothing more is published, and Colette reads nothing of it."),
    shiny::actionButton("accept_public", "I checked: publish it as a public journal", class = "btn-sm btn-outline-danger")
  )
}

# ---- talk ----

from_colette <- function(...) {
  htmltools::div(
    class = "colette-asks",
    htmltools::img(src = "colette/colette.svg", alt = "Colette", width = 56, height = 56),
    htmltools::div(class = "flex-grow-1", ...)
  )
}

# "none", "open" or "done". One that ended without an answer is as good as none.
interview_stage <- function(interview) {
  if (is.null(interview)) "none" else if (!interview$finished) "open" else if (length(answers_of(interview))) "done" else "none"
}

# `typed` is an answer that was started and not sent.
talk_view <- function(interview, has_ai, busy, typed = "") {
  if (nzchar(busy)) return(from_colette(htmltools::p(class = "question text-secondary", role = "status", busy)))
  if (!has_ai) return(from_colette(
    htmltools::p(class = "question", "I can interview you about your work, and draft from what you say. It needs AI."),
    shiny::actionButton("setup_ai_here", "Set up AI", class = "btn-primary")
  ))
  answers <- if (length(answers_of(interview))) shiny::actionButton("show_answers", "Your answers", class = "btn-link btn-sm")
  row <- function(...) htmltools::div(class = "d-flex gap-2 align-items-center flex-wrap", ...)
  stage <- interview_stage(interview)
  if (stage == "none") return(from_colette(
    htmltools::p(class = "question", "Three or four questions, about what GitHub does not say. Then I write a draft, and you edit it."),
    row(shiny::actionButton("interview_start", "Start the interview", class = "btn-primary btn-lg")),
    htmltools::p(class = "text-secondary small mt-3", "Everything you answer may be told in the draft. The interview itself stays on this computer, and is never published.")
  ))
  # What was said is in sight, for drafting from it or not: changing it is one click away.
  if (stage == "done") return(from_colette(
    htmltools::p(class = "question", "You answered my questions."),
    row(
      shiny::actionButton("draft_again", "Draft from your answers", class = "btn-primary"),
      shiny::actionButton("show_answers", "Change your answers", class = "btn-link btn-sm"),
      shiny::actionButton("interview_again", "Start over", class = "btn-link btn-sm")
    ),
    conversation_view(interview)
  ))
  if (!waiting_for_answer(interview)) return(from_colette(
    # The last request failed, or the interview was left there.
    htmltools::p(class = "question", "What you said is kept. Shall we go on?"),
    row(
      shiny::actionButton("interview_continue", "Continue", class = "btn-primary"),
      shiny::actionButton("interview_end", "Draft now"), answers
    )
  ))
  from_colette(
    htmltools::div(class = "colette-legend", sprintf("Question %d of %s", questions_asked(interview), if (questions_asked(interview) > min_questions) max_questions else min_questions)),
    htmltools::p(class = "question", interview$turns[[length(interview$turns)]]$text),
    htmltools::tagAppendAttributes(
      shiny::textAreaInput("answer", NULL, typed, rows = 5, width = "100%"),
      .cssSelector = "textarea", `aria-label` = "Your answer", `data-send` = "interview_answer"
    ),
    row(
      shiny::actionButton("interview_answer", "Answer", class = "btn-primary", title = "Ctrl+Enter, or Cmd+Enter"),
      shiny::actionButton("interview_skip", "Skip this one"),
      shiny::actionButton("interview_end", "Draft now", class = "btn-link btn-sm", title = "What you typed is kept"), answers
    )
  )
}

# The conversation as it was, to read.
conversation_view <- function(interview) {
  htmltools::tags$dl(
    class = "colette-conversation mt-3",
    lapply(interview$turns, function(turn) {
      if (turn$speaker == "colette") return(htmltools::tags$dt(turn$text))
      if (nzchar(trimws(turn$text))) htmltools::tags$dd(turn$text) else htmltools::tags$dd(class = "text-secondary", "Skipped")
    })
  )
}

# The whole conversation. An answer is changed where it is.
answers_dialog <- function(interview) {
  shiny::modalDialog(
    title = "Your answers", size = "l", easyClose = TRUE, footer = shiny::modalButton("Close"),
    htmltools::p(class = "text-secondary small", "Change them here, or empty one to take it back. The next draft follows what is left."),
    lapply(seq_along(interview$turns), function(i) {
      turn <- interview$turns[[i]]
      if (turn$speaker == "colette") return(htmltools::p(class = "mb-1", htmltools::strong(turn$text)))
      htmltools::tags$textarea(
        class = "form-control mb-3", `aria-label` = "Answer", rows = 3, placeholder = "Skipped",
        onchange = sprintf("Shiny.setInputValue('change_answer', {turn: %d, text: this.value}, {priority: 'event'})", i), turn$text
      )
    })
  )
}

# ---- write ----

draft_view <- function(draft, current) {
  problems <- draft$problems
  htmltools::div(
    class = "border-bottom p-3 d-flex flex-column gap-2",
    htmltools::div(htmltools::strong("A draft by Colette"), " \u2014 ", draft$note),
    if (!is.null(draft$ad)) htmltools::div(class = "small text-secondary", "The ad of the page: ", htmltools::code(draft$ad), ", kept when the page is saved."),
    if (nrow(problems)) htmltools::div(
      class = paste("alert mb-0", if (draft$usable) "alert-warning" else "alert-danger"),
      if (!draft$usable) htmltools::p("This draft cannot be used. Ask for another."),
      htmltools::tags$ul(class = "mb-0", lapply(problems$problem, htmltools::tags$li))
    ),
    diff_view(current, draft$text),
    htmltools::div(
      class = "d-flex gap-2",
      if (draft$usable) shiny::actionButton("draft_use", "Put it in the editor", class = "btn-primary btn-sm"),
      shiny::actionButton("draft_drop", "Dismiss", class = "btn-sm"),
      htmltools::span(class = "text-secondary small align-self-center", "Nothing is saved until you save.")
    )
  )
}

diff_view <- function(old, new) {
  lines <- diff_lines(old, new)
  if (!length(lines)) return(htmltools::p(class = "text-secondary", "The draft is the same as the current text."))
  htmltools::div(class = "colette-diff", lapply(lines, function(line) {
    class <- switch(substr(line, 1, 1), "+" = "added", "-" = "removed")
    htmltools::div(class = class, line)
  }))
}

diff_lines <- function(old, new) {
  files <- tempfile(c("old", "new"))
  on.exit(unlink(files))
  write_text(files[1], old)
  write_text(files[2], new)
  out <- git(tempdir(), "diff", "--no-index", "--no-color", "--no-ext-diff", "--unified=2", files, error = FALSE)$stdout
  lines <- strsplit(out, "\n")[[1]]
  # The header names temporary files: start at the first hunk.
  hunk <- which(startsWith(lines, "@@"))
  if (!length(hunk)) return(character())
  lines <- lines[seq(hunk[1], length(lines))]
  sub("^@@.*", "\u22ef", lines)
}

# ---- publish ----

# `unmarked`: the pages that do not say that the author edited them as they are now.
# What is waiting to be published: how many files and commits, and the same in words.
pending_publication <- function(plan) {
  if (is.null(plan)) return(list(count = 0L, text = "Not a Git repository yet: nothing can be published."))
  n <- sum(plan$files$publish)
  commits <- length(stats::na.omit(plan$commits))
  text <- c(
    if (n) sprintf("%d file%s to publish", n, if (n == 1) "" else "s"),
    if (commits) sprintf("%d commit%s not pushed", commits, if (commits == 1) "" else "s")
  )
  list(
    count = as.integer(n + commits),
    text = if (length(text)) paste(text, collapse = ", ") else if (anyNA(plan$commits)) "Never published from here." else "Nothing is waiting to be published."
  )
}

publish_button <- function(pending, class) {
  label <- htmltools::tagList(
    "Publish\u2026",
    if (pending$count) htmltools::span(class = "badge rounded-pill text-bg-warning ms-1", `aria-hidden` = "true", pending$count)
  )
  htmltools::tagAppendAttributes(shiny::actionButton("publish", label, class = class), title = pending$text, `aria-description` = pending$text)
}

publish_dialog <- function(journal, plan, unmarked) {
  files <- plan$files[plan$files$publish, ]
  others <- plan$files[!plan$files$publish, ]
  commits <- stats::na.omit(plan$commits)
  pages <- unlist(lapply(files$path, path_period))
  list_of <- function(items) htmltools::tags$ul(lapply(items, htmltools::tags$li))
  shiny::modalDialog(
    title = paste("Publish", journal$config$title), easyClose = TRUE,
    if (!is.null(journal$repo)) htmltools::p("To ", htmltools::code(journal$repo), ":"),
    if (length(pages)) list_of(vapply(pages, period_title, "")),
    if (nrow(files) > length(pages)) htmltools::p(if (length(pages)) "And the" else "The", " activity counts and graphs."),
    if (length(commits)) htmltools::div(htmltools::p("Commits made earlier and not published yet go too:"), list_of(commits)),
    if (!nrow(files) && !length(commits)) htmltools::p("Nothing has changed here. Publishing only fetches changes made elsewhere."),
    if (length(unmarked)) shiny::checkboxGroupInput(
      "publish_edited", paste0("Edited by ", journal$config$author$short_name, ", and the page will say so:"),
      choices = stats::setNames(unmarked, vapply(unmarked, period_title, "")), width = "100%"
    ),
    if (nrow(plan$problems)) htmltools::div(
      class = paste("alert", if (any(plan$problems$blocking)) "alert-danger" else "alert-warning"),
      list_of(paste(plan$problems$path, plan$problems$problem))
    ),
    if (nrow(others)) htmltools::p(class = "text-secondary small", "Other changed files, left alone: ", paste(others$path, collapse = ", ")),
    footer = htmltools::tagList(shiny::modalButton("Cancel"), shiny::actionButton("publish_now", "Publish", class = "btn-primary"))
  )
}

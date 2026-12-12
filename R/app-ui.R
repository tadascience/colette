app_ui <- function(journal) {
  shiny::addResourcePath("colette", system.file("www", package = "colette"))
  bslib::page_sidebar(
    title = journal$config$title,
    window_title = journal$config$title,
    lang = "en",
    theme = bslib::bs_theme(version = 5, primary = "#2f5d8a"),
    fillable = TRUE,
    htmltools::tags$head(htmltools::tags$link(rel = "stylesheet", href = "colette/colette.css")),
    sidebar = bslib::sidebar(
      width = 290,
      shiny::uiOutput("calendar"),
      shiny::actionButton("publish", "Publish\u2026", class = "btn-primary"),
      shiny::uiOutput("pending")
    ),
    shiny::uiOutput("page_header"),
    bslib::navset_card_underline(
      id = "tab", full_screen = TRUE,
      bslib::nav_panel("Write", value = "write", write_ui()),
      bslib::nav_panel("Activity", value = "activity", scrolling(activity_ui())),
      bslib::nav_panel("Interview", value = "interview", scrolling(shiny::uiOutput("interview"))),
      bslib::nav_panel("Graphs", value = "graphs", scrolling(graphs_ui()))
    )
  )
}

# A tab as long as what it holds, which scrolls. Otherwise its parts are squeezed to fit the window.
scrolling <- function(...) bslib::card_body(fillable = FALSE, ...)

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

activity_ui <- function() {
  htmltools::tagList(
    htmltools::div(
      class = "d-flex gap-2 align-items-center",
      shiny::actionButton("refresh", "Collect from GitHub", class = "btn-sm"),
      shiny::actionButton("scaffold", "Start the entry from this", class = "btn-sm")
    ),
    shiny::uiOutput("activity")
  )
}

graphs_ui <- function() {
  htmltools::tagList(
    htmltools::div(
      class = "d-flex gap-3 align-items-center",
      shiny::uiOutput("graph_periods"),
      shiny::actionButton("redraw", "Draw again", class = "btn-sm")
    ),
    shiny::uiOutput("graphs")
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

calendar_ui <- function(journal, month, selected, entries, unsaved, today) {
  p <- parse_period(month)
  days <- seq(p$first, p$last, by = "day")
  blank <- (as.POSIXlt(p$first)$wday + 6L) %% 7L
  step <- function(by) format(seq(p$first, by = by, length.out = 2)[2], "%Y-%m")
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
  overviews <- c(month, quarter_of(p$first), p$year)
  htmltools::tagList(
    htmltools::div(
      class = "colette-month mb-2",
      value_button("month", step("-1 month"), "\u2039", class = "btn btn-sm btn-light", `aria-label` = "Previous month"),
      htmltools::span(class = "title", period_title(month)),
      value_button("month", step("1 month"), "\u203a", class = "btn btn-sm btn-light", `aria-label` = "Next month")
    ),
    htmltools::div(
      class = "colette-calendar",
      lapply(c("Mo", "Tu", "We", "Th", "Fr", "Sa", "Su"), function(d) htmltools::span(class = "weekday", d)),
      lapply(seq_len(blank), function(i) htmltools::span()),
      cells
    ),
    htmltools::div(class = "colette-legend mt-2", "Shaded: has an entry. Dot: not saved."),
    htmltools::div(
      class = "colette-overviews mt-3",
      htmltools::span(class = "colette-legend w-100", "Overviews"),
      lapply(overviews, function(period) {
        value_button(
          "go", period, period_title(period),
          class = paste("btn btn-sm", if (period == selected) "btn-primary" else "btn-outline-secondary")
        )
      })
    )
  )
}

activity_view <- function(journal, activity) {
  if (is.null(activity)) {
    return(htmltools::p(class = "text-secondary mt-3", "The activity of this day has not been collected here yet."))
  }
  if (!nrow(activity)) {
    return(htmltools::p(class = "mt-3", "No public activity in the journal's repositories that day."))
  }
  labels <- c(
    pr_opened = "PRs opened", pr_merged = "PRs merged", pr_closed = "PRs closed unmerged", issue_opened = "Issues opened",
    issue_closed = "Issues closed", issue_closed_by_other = "Closed by others", commit = "Commits"
  )
  cells <- function(values, tag = htmltools::tags$td) lapply(values, function(v) tag(class = "text-end", if (identical(v, 0L)) "\u00b7" else v))
  counts <- count_by_repo(activity)
  did <- c(
    pr_opened = "Opened PR", pr_merged = "Merged PR", pr_closed = "Closed PR", issue_opened = "Opened issue",
    issue_closed = "Closed issue", issue_closed_by_other = "Closed by someone else", commit = "Commit"
  )
  htmltools::tagList(
    htmltools::div(class = "table-responsive", htmltools::tags$table(
      class = "table table-sm mt-3",
      htmltools::tags$thead(htmltools::tags$tr(htmltools::tags$th("Repository"), cells(unname(labels), htmltools::tags$th))),
      htmltools::tags$tbody(lapply(seq_len(nrow(counts)), function(i) {
        htmltools::tags$tr(htmltools::tags$td(counts$repo[i]), cells(unname(as.list(counts[i, event_types]))))
      })),
      htmltools::tags$tfoot(htmltools::tags$tr(
        class = "fw-bold", htmltools::tags$td("Total"), cells(unname(as.list(count_totals(activity))))
      ))
    )),
    lapply(split(activity, activity$repo), function(rows) {
      rows <- rows[order(rows$time), ]
      htmltools::tags$details(
        class = "mb-2",
        htmltools::tags$summary(htmltools::strong(rows$repo[1]), sprintf(" (%d)", nrow(rows))),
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

interview_view <- function(journal, interview, others, has_ai, busy) {
  heading <- if (nrow(others) > 1L) {
    htmltools::div(class = "d-flex gap-2 mb-3", lapply(others$id, function(id) {
      value_button("interview_id", id, sub("^.{11}", "", id), class = paste(
        "btn btn-sm", if (identical(id, interview$id)) "btn-secondary" else "btn-outline-secondary"
      ))
    }))
  }
  no_ai <- if (!has_ai) htmltools::div(
    class = "alert alert-secondary",
    "Interviews and drafts need an AI model. Name one as ", htmltools::code("ai: model:"), " in ",
    htmltools::code(private_config_path(journal$root)), ", then restart. Everything else works without one."
  )
  start <- function(label, class) {
    htmltools::div(
      class = "d-flex gap-2 align-items-end flex-wrap",
      shiny::selectInput("interview_kind", "Kind", interview_kinds, width = "11rem"),
      shiny::textInput("interview_focus", "Focus (optional)", width = "20rem"),
      shiny::actionButton("interview_start", label, class = paste(class, "mb-3"), disabled = !has_ai || busy)
    )
  }
  if (is.null(interview)) {
    return(htmltools::tagList(
      no_ai,
      htmltools::p("Colette reads the day's activity and entry, then asks a few questions about what they do not say."),
      htmltools::p(
        class = "text-secondary",
        "Your answers are sent to the AI provider, off the record included. The marks decide what is written down afterwards: ",
        "public answers may be quoted in the journal, internal ones stay in the private record, ",
        "and off-record ones are left out of it."
      ),
      start("Start", "btn-primary")
    ))
  }
  turns <- lapply(seq_along(interview$turns), function(i) {
    turn <- interview$turns[[i]]
    if (turn$speaker == "colette") {
      return(htmltools::div(class = "colette-turn", htmltools::div(class = "who", "Colette"), htmltools::p(class = "said", turn$text)))
    }
    mark <- if (interview$recorded) {
      htmltools::span(turn$mark)
    } else {
      htmltools::tags$select(
        class = "form-select form-select-sm", `aria-label` = "Mark of this answer", disabled = if (busy) NA,
        onchange = sprintf("Shiny.setInputValue('remark', {turn: %d, mark: this.value}, {priority: 'event'})", i),
        lapply(marks, function(m) htmltools::tags$option(value = m, selected = if (m == turn$mark) NA, m))
      )
    }
    htmltools::div(
      class = "colette-turn interviewee",
      htmltools::div(class = "who", interview$interviewee, mark), htmltools::p(class = "said", turn$text)
    )
  })
  waiting <- waiting_for_answer(interview)
  next_step <- if (busy) {
    htmltools::p(class = "text-secondary", role = "status", "Colette is thinking\u2026")
  } else if (interview$recorded) {
    htmltools::tagList(
      htmltools::p(class = "text-secondary", "The record is written. A new interview does not replace it."),
      start("New interview", "btn-outline-primary")
    )
  } else if (interview$finished) {
    if (length(answers_of(interview))) {
      htmltools::div(
        class = "d-flex gap-2 align-items-center",
        shiny::actionButton("interview_record", "Write the record", class = "btn-primary"),
        htmltools::span(class = "text-secondary", "Check the marks first: they are final once it is written.")
      )
    } else {
      start("New interview", "btn-outline-primary")
    }
  } else if (waiting) {
    htmltools::div(
      style = "max-width: 46rem",
      shiny::textAreaInput("answer", "Your answer", rows = 4, width = "100%"),
      htmltools::div(
        class = "d-flex gap-3 align-items-center flex-wrap",
        shiny::radioButtons("answer_mark", "Mark", marks, inline = TRUE, selected = journal$private$interview$default_mark),
        shiny::actionButton("interview_answer", "Answer", class = "btn-primary", disabled = !has_ai),
        shiny::actionButton("interview_end", "End here")
      )
    )
  } else {
    # The last request failed, or the interview was left there.
    htmltools::div(
      class = "d-flex gap-2",
      shiny::actionButton("interview_continue", "Continue", class = "btn-primary", disabled = !has_ai),
      shiny::actionButton("interview_end", "End here")
    )
  }
  htmltools::tagList(no_ai, heading, turns, next_step)
}

draft_view <- function(draft, current) {
  problems <- draft$problems
  htmltools::div(
    class = "border-bottom p-3 d-flex flex-column gap-2",
    htmltools::div(htmltools::strong("A draft by Colette"), " \u2014 ", draft$note),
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

graphs_view <- function(journal, period) {
  files <- file.path(journal$root, graph_files(period))
  if (!all(file.exists(files))) {
    return(htmltools::p(class = "text-secondary mt-3", "No graphs for ", period_title(period), " yet."))
  }
  alt <- c(
    paste("Repositories with journal entries in", period_title(period)),
    paste("Number of issue and pull request events in", period_title(period))
  )
  htmltools::div(class = "colette-graph mt-3", lapply(1:2, function(i) {
    htmltools::img(
      alt = alt[i],
      src = paste0("data:image/png;base64,", gsub("\n", "", jsonlite::base64_enc(readBin(files[i], "raw", file.size(files[i])))))
    )
  }))
}

publish_dialog <- function(journal, plan, editable) {
  files <- plan$files[plan$files$publish, ]
  others <- plan$files[!plan$files$publish, ]
  commits <- stats::na.omit(plan$commits)
  nothing <- !nrow(files) && !length(commits)
  state <- function(status) {
    ifelse(grepl("[?A]", status), "new", ifelse(grepl("D", status), "deleted", "changed"))
  }
  shiny::modalDialog(
    title = "Publish the journal", size = "l", easyClose = TRUE,
    if (nothing && anyNA(plan$commits)) htmltools::p(
      "No file has changed since the last commit. This journal has not been pushed to its remote branch yet."
    ) else if (nothing) htmltools::p("Everything here is published already. Publishing now only fetches changes made elsewhere."),
    if (nrow(files)) htmltools::tagList(
      shiny::checkboxGroupInput(
        "publish_files", "Files to publish", width = "100%", selected = files$path,
        choiceValues = files$path, choiceNames = paste0(files$path, " (", state(files$status), ")")
      ),
      if (length(editable)) shiny::checkboxGroupInput(
        "publish_edited", paste0("Pages edited by ", journal$config$author$short_name, " (their status line will say so)"),
        choices = editable, width = "100%"
      ),
      shiny::checkboxInput("publish_graphs", "Draw the graphs of these periods again", TRUE, width = "100%"),
      shiny::textInput("publish_message", "Message", default_message(files$path), width = "100%")
    ),
    if (length(commits)) htmltools::div(
      htmltools::p("Commits made earlier and not published yet. They go too:"),
      htmltools::tags$ul(lapply(commits, htmltools::tags$li))
    ),
    if (nrow(plan$problems)) htmltools::div(
      class = paste("alert", if (any(plan$problems$blocking)) "alert-danger" else "alert-warning"),
      htmltools::tags$ul(class = "mb-0", lapply(seq_len(nrow(plan$problems)), function(i) {
        htmltools::tags$li(htmltools::code(plan$problems$path[i]), " ", plan$problems$problem[i])
      }))
    ),
    if (nrow(others)) htmltools::p(
      class = "text-secondary small", "Other changed files, left alone: ", paste(others$path, collapse = ", ")
    ),
    footer = htmltools::tagList(
      shiny::modalButton("Cancel"),
      shiny::actionButton("publish_now", "Publish", class = "btn-primary")
    )
  )
}

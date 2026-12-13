# `journals` are all those that are open, `journal` the one on this page.
app_ui <- function(journal, journals = list(journal)) {
  shiny::addResourcePath("colette", system.file("www", package = "colette"))
  bslib::page_sidebar(
    title = brand_bar(journal, journals),
    window_title = paste(journal$config$title, "\u00b7 colette"),
    lang = "en",
    theme = bslib::bs_theme(version = 5, primary = "#a64e76"),
    fillable = TRUE,
    htmltools::tags$head(htmltools::tags$link(rel = "stylesheet", href = "colette/colette.css"),
      htmltools::tags$script(src = "colette/journals.js"),
      htmltools::tags$link(rel = "icon", type = "image/svg+xml", href = "colette/colette.svg")),
    sidebar = bslib::sidebar(
      width = 290,
      shiny::uiOutput("calendar"),
      shiny::actionButton("publish", "Publish\u2026", class = "btn-primary"),
      shiny::uiOutput("pending"),
      shiny::uiOutput("ai_status")
    ),
    shiny::uiOutput("page_header"),
    tour_dialog(),
    bslib::navset_card_underline(
      id = "tab", full_screen = TRUE,
      bslib::nav_panel("Write", value = "write", write_ui()),
      bslib::nav_panel("Activity", value = "activity", scrolling(activity_ui())),
      bslib::nav_panel("Interview", value = "interview", scrolling(shiny::uiOutput("interview_gaps"), shiny::uiOutput("interview_graph"), shiny::uiOutput("interview"))),
      bslib::nav_panel("Graphs", value = "graphs", scrolling(graphs_ui()))
    )
  )
}

visibility_badge <- function(journal) {
  kind <- journal$config$visibility
  if (!is.null(kind)) htmltools::span(class = paste0("colette-visibility ", kind), if (kind == "private") "Private" else "Public")
}

# The journal's name, or a link to each when several are open.
journal_names <- function(journal, journals) {
  if (length(journals) == 1L) {
    return(htmltools::span(class = "journal", journal$config$title, visibility_badge(journal)))
  }
  htmltools::tags$nav(class = "journal", `aria-label` = "Journals", lapply(journals, function(j) {
    here <- j$root == journal$root
    htmltools::a(
      class = if (here) "here", `data-journal` = NA, `aria-current` = if (here) "page",
      href = journal_address(j),
      j$config$title, visibility_badge(j)
    )
  }))
}

# The application's name, and the journal's: the pages that are published carry neither.
brand_bar <- function(journal, journals) {
  htmltools::div(
    class = paste("colette-brand", if (is_private(journal)) "private"),
    htmltools::img(src = "colette/colette.svg", alt = "", width = 40, height = 40),
    htmltools::span(
      htmltools::span(class = "name", "colette", .noWS = "after"), ", by ",
      htmltools::a(href = "https://tada.science", target = "_blank", rel = "noopener", "tada.science")
    ),
    journal_names(journal, journals),
    tour_button(),
    love_button()
  )
}

# For who likes colette. These are links, opened by a click: the application itself asks GitHub nothing, and tells it nothing.
love_button <- function() {
  link <- function(href, title, text) htmltools::tags$li(htmltools::a(
    class = "dropdown-item", href = href, target = "_blank", rel = "noopener",
    htmltools::strong(title), htmltools::div(class = "colette-legend", text)
  ))
  htmltools::div(
    class = "dropdown colette-love",
    htmltools::tags$button(
      type = "button", class = "btn btn-sm btn-outline-secondary", `data-bs-toggle` = "dropdown", `aria-expanded` = "false",
      `aria-label` = "Show colette some love", title = "Show colette some love", "\u2665"
    ),
    htmltools::tags$ul(
      class = "dropdown-menu dropdown-menu-end",
      link("https://github.com/tadascience/colette", "Star colette on GitHub", "It helps others find it."),
      link("https://github.com/sponsors/tadascience", "Sponsor its development", "Through GitHub Sponsors.")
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
      shiny::actionButton("scaffold", "Start the page from this", class = "btn-sm")
    ),
    shiny::uiOutput("activity")
  )
}

graphs_ui <- function() {
  htmltools::tagList(
    htmltools::div(
      class = "colette-graph-bar",
      shiny::uiOutput("graph_periods"),
      shiny::uiOutput("graph_action")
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
  htmltools::tagList(
    htmltools::div(
      class = "colette-month mb-2",
      value_button("month", step("-1 month"), "\u2039", class = "btn btn-sm btn-light", `aria-label` = "Previous month"),
      value_button(
        "go", month, period_title(month), class = "btn btn-sm btn-link title", title = "Open the month",
        `aria-current` = if (month == selected) "date"
      ),
      value_button("month", step("1 month"), "\u203a", class = "btn btn-sm btn-light", `aria-label` = "Next month")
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

# Day, month or year, and the one before or after. `day` is where to go back to.
period_nav <- function(period, day, today) {
  kind <- parse_period(period)$kind
  later <- step_period(period, 1)
  kinds <- c("day", "month", "year")
  htmltools::div(
    class = "d-flex gap-2", role = "navigation", `aria-label` = "Period",
    htmltools::div(class = "btn-group", lapply(kinds, function(k) {
      value_button(
        "go", if (k == kind) period else period_at(day, k), paste0(toupper(substr(k, 1, 1)), substring(k, 2)),
        class = paste("btn btn-sm", if (k == kind) "btn-secondary" else "btn-outline-secondary"),
        `aria-current` = if (k == kind) "true"
      )
    })),
    htmltools::div(
      class = "btn-group",
      value_button("go", step_period(period, -1), "\u2039", class = "btn btn-sm btn-outline-secondary", `aria-label` = paste("Previous", kind)),
      value_button(
        "go", later, "\u203a", class = "btn btn-sm btn-outline-secondary", `aria-label` = paste("Next", kind),
        disabled = if (parse_period(later)$first > as.Date(today)) NA
      )
    )
  )
}

gathered_view <- function(journal, gathered, today) {
  p <- parse_period(gathered$period)
  end <- min(p$last, as.Date(today))
  pages <- gathered$pages
  repos <- gathered$repos
  passages <- gathered$passages
  unit <- if (p$kind == "month") "day" else "month"
  if (!nrow(pages) && is.null(gathered$checked) && !nrow(passages)) {
    return(htmltools::p(class = "text-secondary mt-3", "Nothing has been written or collected for ", period_title(p$id), " yet."))
  }
  number <- function(n, tag = htmltools::tags$td) tag(class = "text-end", if (identical(n, 0L)) "\u00b7" else n)
  heading <- function(...) htmltools::h2(class = "h6 mt-4", ...)
  table <- function(head, rows) htmltools::div(class = "table-responsive", htmltools::tags$table(
    class = "table table-sm",
    htmltools::tags$thead(htmltools::tags$tr(lapply(head, function(h) {
      htmltools::tags$th(class = if (h %in% c("Entries", "Days", "Events", "Commits")) "text-end", h)
    }))),
    htmltools::tags$tbody(rows)
  ))
  counts <- gathered$counts
  totals <- c("PRs opened", "PRs merged", "issues opened", "issues closed")
  missing <- sum(!pages$exists)
  status <- c(draft = "Draft", edited = "Edited", revised = "Edited, since revised")
  htmltools::tagList(
    if (is.null(gathered$checked)) {
      htmltools::p(class = "text-secondary mt-3", "GitHub has not been checked for this period yet.")
    } else htmltools::tagList(
      htmltools::p(class = "mt-3 mb-1", htmltools::strong(paste(counts[counted_types], totals, collapse = " \u00b7 "))),
      htmltools::p(
        class = "text-secondary small mb-0",
        sprintf("GitHub checked from %s to %s.", period_title(gathered$checked[1]), period_title(gathered$checked[2])),
        if (gathered$checked[2] < end) " Collect to get the rest."
      )
    ),
    heading(if (unit == "day") "Days" else "Months"),
    if (missing) htmltools::p(
      class = "text-secondary small",
      sprintf("%d %s with activity %s no %s.", missing, if (missing == 1) unit else paste0(unit, "s"),
        if (missing == 1) "has" else "have", if (unit == "day") "entry" else "overview")
    ),
    table(
      c(if (unit == "day") "Day" else "Month", "Page", "In one line", if (unit == "month") "Entries", "Events", "Commits"),
      lapply(seq_len(nrow(pages)), function(i) {
        page <- pages[i, ]
        htmltools::tags$tr(
          htmltools::tags$td(value_button("go", page$period, period_title(page$period), class = "btn btn-link btn-sm p-0 text-nowrap")),
          htmltools::tags$td(class = "text-nowrap", if (!page$exists) {
            htmltools::span(class = "text-warning-emphasis", "None yet")
          } else if (is.na(page$status)) "Written" else status[[page$status]]),
          htmltools::tags$td(page$summary),
          if (unit == "month") number(page$entries), number(page$events), number(page$commits)
        )
      })
    ),
    if (nrow(repos)) htmltools::tagList(
      heading("Repositories"),
      table(c("Repository", "Days", "Events", "Commits"), lapply(seq_len(nrow(repos)), function(i) {
        htmltools::tags$tr(
          htmltools::tags$td(repos$repo[i]), number(repos$days[i]), number(repos$events[i]), number(repos$commits[i])
        )
      }))
    ),
    heading("What ", journal$config$author$short_name, " said, and may be quoted"),
    if (!nrow(passages)) {
      htmltools::p(class = "text-secondary", "No interview answer of this period is marked public.")
    } else lapply(seq_len(nrow(passages)), function(i) {
      htmltools::div(
        class = "colette-turn",
        htmltools::div(class = "who", period_title(passages$date[i]),
          if (!is.na(passages$said[i]) && passages$said[i] != passages$date[i]) paste0(", said on ", period_title(passages$said[i]))
        ),
        htmltools::p(class = "said", passages$answer[i])
      )
    })
  )
}

activity_view <- function(journal, activity) {
  if (is.null(activity)) {
    return(htmltools::p(class = "text-secondary mt-3", "The activity of this day has not been collected here yet. You can write without it."))
  }
  if (!nrow(activity)) {
    return(htmltools::p(class = "mt-3", "No ", if (!is_private(journal)) "public ", "activity in the journal's repositories that day."))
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

interview_view <- function(journal, interview, others, has_ai, busy, dispatch = NULL) {
  heading <- if (nrow(others) > 1L) {
    htmltools::div(class = "d-flex gap-2 mb-3", lapply(others$id, function(id) {
      value_button("interview_id", id, sub("^.{11}", "", id), class = paste(
        "btn btn-sm", if (identical(id, interview$id)) "btn-secondary" else "btn-outline-secondary"
      ))
    }))
  }
  no_ai <- if (!has_ai) htmltools::div(
    class = "colette-invitation d-flex gap-3 align-items-center mb-3",
    htmltools::img(src = "colette/colette.svg", alt = "", width = 64, height = 64),
    htmltools::div(
      htmltools::strong("Colette can interview you about your day"),
      htmltools::p(class = "mb-2", "They read its activity, and ask about what it does not say: why, what was hard, what comes next. It needs AI."),
      setup_ai_button("setup_ai_here")
    )
  )
  start <- function(label, class) {
    htmltools::div(
      class = "d-flex gap-2 align-items-end flex-wrap",
      shiny::selectInput("interview_kind", "Kind", interview_kinds, width = "11rem"),
      shiny::textInput("interview_focus", "Focus (optional)", width = "20rem"),
      shiny::actionButton("interview_start", label, class = paste(class, "mb-3"), disabled = !has_ai || busy)
    )
  }
  # Nothing to fill in that cannot be used.
  if (!has_ai && is.null(interview)) return(no_ai)
  if (is.null(interview)) {
    return(htmltools::tagList(
      htmltools::p("Colette reads the day's activity and entry, then asks a few questions about what they do not say."),
      htmltools::p(
        class = "text-secondary",
        "Your answers are sent to the AI provider, off the record included. The marks decide what is written down afterwards: ",
        "public answers may be quoted in any journal, team ones in a private journal only, those for me stay in the private record, ",
        "and off-record ones are left out of it.",
        if (dispatches(journal)) " This one interview serves several journals: at the end, you choose what goes to each."
      ),
      start("Start", "btn-primary")
    ))
  }
  turns <- lapply(seq_along(interview$turns), function(i) {
    turn <- interview$turns[[i]]
    if (turn$speaker == "colette") {
      return(htmltools::div(
        class = "colette-turn",
        htmltools::div(class = "who", htmltools::img(src = "colette/colette.svg", alt = "", width = 24, height = 24), "Colette"),
        htmltools::p(class = "said", turn$text)
      ))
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
      htmltools::tagList(dispatch, htmltools::div(
        class = "d-flex gap-2 align-items-center flex-wrap",
        if (!is.null(dispatch)) shiny::actionButton("interview_dispatch", "Let Colette sort the answers", disabled = !has_ai),
        shiny::actionButton("interview_record", "Write the record", class = "btn-primary"),
        htmltools::span(class = "text-secondary", paste(
          if (is.null(dispatch)) "Check the marks first: they are" else "Check the marks and what goes where: both are", "final once it is written."
        ))
      ))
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

# What is missing from the activity, if anything, and the button that gets it.
gap_view <- function(gap, period, label) {
  if (is.null(gap)) return(NULL)
  htmltools::div(
    class = "d-flex gap-2 align-items-center flex-wrap my-2",
    htmltools::span(class = "text-warning-emphasis small", gap),
    value_button("update_activity", period, label, class = "btn btn-sm btn-primary")
  )
}

# What can be done with a graph, on one line. Why is in the tooltips.
graph_buttons <- function(period, gap, drawn, shown) {
  day <- parse_period(period)$kind == "day"
  collect <- if (!is.null(gap)) value_button(
    "update_activity", period, if (day) "Collect from GitHub" else "Collect and draw again",
    class = "btn btn-sm btn-primary", title = gap
  )
  main <- if (!day) {
    shiny::actionButton("redraw", "Draw again", class = "btn-sm")
  } else if (shown) {
    shiny::actionButton("graph_remove", "Remove from the page", class = "btn-sm")
  } else if (drawn) {
    # The tooltip is on what surrounds the button: browsers show none on a disabled one.
    htmltools::span(
      title = gap %||% "The graph shows the hours of the day. It stays in the application unless you add it to the page.",
      shiny::actionButton("graph_add", "Add to the page", class = "btn-sm", disabled = !is.null(gap))
    )
  }
  htmltools::div(class = "d-flex gap-2", main, collect)
}

# The graph of a day, drawn for the screen only.
day_graph_view <- function(journal, date) {
  if (is.null(day_timeline(journal, date))) return(NULL)
  file <- draw_day(journal, date)
  on.exit(unlink(file))
  htmltools::div(class = "colette-graph", htmltools::img(
    alt = paste("Activity during", period_title(date), "by repository and hour"),
    src = paste0("data:image/png;base64,", gsub("\n", "", jsonlite::base64_enc(readBin(file, "raw", file.size(file)))))
  ))
}

graphs_view <- function(journal, period) {
  file <- file.path(journal$root, graph_file(period))
  if (!file.exists(file)) {
    return(htmltools::p(class = "text-secondary mt-3", "No graph for ", period_title(period), " yet."))
  }
  htmltools::div(class = "colette-graph mt-3", htmltools::img(
    alt = graph_alt(period),
    src = paste0("data:image/png;base64,", gsub("\n", "", jsonlite::base64_enc(readBin(file, "raw", file.size(file)))))
  ))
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
    title = paste("Publish", journal$config$title), size = "l", easyClose = TRUE,
    if (!is.null(journal$repo)) htmltools::p("To ", htmltools::code(journal$repo), " ", visibility_badge(journal)),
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

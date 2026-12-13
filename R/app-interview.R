# The day, and its interview. What is shown depends on where the person is, and each stage fits on the screen:
#
# - before: what they did that day, and a button to start;
# - during: the question they are asked, in large, under the graph of the day. The earlier answers are a click away;
# - after: what Colette understood, to agree to or to correct, then where it goes when there are several journals;
# - told: the record is written, and the page is next.
#
# The stage is read from the interview, so that one that was left is found where it was.

interview_stage <- function(interview) {
  if (is.null(interview)) return("before")
  if (interview$recorded) return("told")
  if (!interview$finished) return("during")
  # Ended without an answer: there is nothing to do with it.
  if (length(answers_of(interview))) "after" else "before"
}

day_ui <- function() {
  htmltools::tagList(
    htmltools::tags$script(src = "colette/interview.js"),
    htmltools::div(
      class = "colette-day",
      shiny::uiOutput("interview_gaps"), shiny::uiOutput("interview_graph"), shiny::uiOutput("interview")
    )
  )
}

from_colette <- function(..., class = NULL) {
  htmltools::div(
    class = paste(c("colette-asks", class), collapse = " "),
    htmltools::img(src = "colette/colette.svg", alt = "Colette", width = 56, height = 56),
    htmltools::div(class = "flex-grow-1", ...)
  )
}

busy_view <- function(text) from_colette(htmltools::p(class = "question text-secondary", role = "status", text))

# What Colette knows of the day, or does not.
looking_view <- function() {
  htmltools::p(class = "text-secondary", role = "status", "Colette is looking at what you did on GitHub\u2026")
}

missing_view <- function(text, label) {
  htmltools::div(
    class = "missing d-flex gap-2 align-items-center flex-wrap",
    htmltools::span(class = "text-warning-emphasis small", style = "white-space: pre-wrap", text),
    shiny::actionButton("look_again", label, class = "btn-sm btn-outline-primary")
  )
}

no_ai_view <- function() {
  htmltools::div(
    class = "colette-invitation d-flex gap-3 align-items-center mb-3",
    htmltools::img(src = "colette/colette.svg", alt = "", width = 64, height = 64),
    htmltools::div(
      htmltools::strong("Colette can interview you about your day"),
      htmltools::p(class = "mb-2", "They read its activity, and ask about what it does not say: why, what was hard, what comes next. It needs AI."),
      setup_ai_button("setup_ai_here")
    )
  )
}

# `others`: the interviews of the day. `elsewhere`: links to the journals that may be written next.
before_view <- function(journal, interview, others, has_ai, busy, elsewhere = NULL) {
  if (!has_ai && is.null(interview)) return(no_ai_view())
  done <- !is.null(interview) && interview$recorded
  start <- shiny::actionButton(
    "interview_start", if (done) "Another interview" else "Start the interview",
    class = if (done) "btn-outline-primary" else "btn-primary btn-lg", disabled = !has_ai || busy
  )
  htmltools::tagList(
    if (!has_ai) no_ai_view(),
    if (nrow(others) > 1L) htmltools::div(class = "d-flex gap-2 mb-3", lapply(others$id, function(id) {
      value_button("interview_id", id, sub("^.{11}", "", id), class = paste(
        "btn btn-sm", if (identical(id, interview$id)) "btn-secondary" else "btn-outline-secondary"
      ))
    })),
    if (done) from_colette(
      htmltools::p(class = "mb-1", htmltools::strong("You told me about this day.")),
      if (!is.null(interview$summary)) htmltools::p(class = "summary", interview$summary$text),
      if (!is.null(elsewhere)) htmltools::tagList(htmltools::p(class = "mb-1", "Each journal now needs its entry. Open one to draft it:"), elsewhere),
      htmltools::div(
        class = "d-flex gap-2 align-items-center flex-wrap",
        shiny::actionButton("draft_entry", "Draft the entry", class = "btn-primary", disabled = !has_ai || busy), start,
        shiny::actionButton("show_day", "See the day", class = "btn-link btn-sm"),
        shiny::actionButton("show_answers", "Your answers", class = "btn-link btn-sm")
      )
    ) else htmltools::div(
      class = "d-flex gap-3 align-items-center flex-wrap", start,
      htmltools::span(class = "text-secondary small", "A few questions, one at a time. Stop when you want: what you said is kept.")
    ),
    htmltools::tags$details(
      class = "mt-3 small",
      htmltools::tags$summary("Options, and what happens to your answers"),
      htmltools::div(
        class = "d-flex gap-2 flex-wrap mt-2",
        shiny::selectInput("interview_kind", "Kind", interview_kinds, width = "11rem"),
        shiny::textInput("interview_focus", "Focus (optional)", width = "20rem")
      ),
      htmltools::p(
        class = "text-secondary mb-0",
        "Your answers are sent to the AI provider, off the record included. The marks decide what is written down afterwards: ",
        "public answers may be quoted in any journal, team ones in a private journal only, those for me stay in the private record, ",
        "and off-record ones are left out of it.",
        if (dispatches(journal)) " This one interview serves several journals: at the end, you choose what goes to each."
      )
    )
  )
}

# The latest question, alone. `typed` is an answer that was started and not sent.
during_view <- function(journal, interview, has_ai, busy, typed = "") {
  if (busy) return(busy_view("Colette is thinking\u2026"))
  no_ai <- if (!has_ai) no_ai_view()
  asides <- htmltools::div(
    class = "asides",
    if (length(answers_of(interview))) shiny::actionButton("show_answers", "Your answers so far", class = "btn-link btn-sm")
  )
  if (!waiting_for_answer(interview)) {
    # The last request failed, or the interview was left there.
    return(htmltools::tagList(no_ai, from_colette(
      htmltools::p(class = "question", "Your answers are saved. Shall we go on?"),
      htmltools::div(
        class = "d-flex gap-2 align-items-center flex-wrap",
        shiny::actionButton("interview_continue", "Continue", class = "btn-primary", disabled = !has_ai),
        shiny::actionButton("interview_end", "End here"), asides
      )
    )))
  }
  htmltools::tagList(no_ai, from_colette(
    htmltools::div(class = "colette-legend", sprintf("Question %d, of %d at most", length(questions_of(interview)), max_questions)),
    htmltools::p(class = "question", interview$turns[[length(interview$turns)]]$text),
    htmltools::tagAppendAttributes(
      shiny::textAreaInput("answer", NULL, typed, rows = 5, width = "100%"),
      .cssSelector = "textarea", `aria-label` = "Your answer", `data-send` = "interview_answer"
    ),
    htmltools::div(
      class = "colette-marks",
      shiny::radioButtons("answer_mark", "Who may read it", marks, inline = TRUE, selected = journal$private$interview$default_mark)
    ),
    htmltools::div(
      class = "d-flex gap-2 align-items-center flex-wrap",
      shiny::actionButton("interview_answer", "Answer", class = "btn-primary", title = "Ctrl+Enter, or Cmd+Enter", disabled = !has_ai),
      shiny::actionButton("interview_end", "End here"), asides
    )
  ))
}

# What was understood, then the record. `dispatch` is the list of what goes where, when there are several journals.
after_view <- function(interview, has_ai, busy, typed = NULL, dispatch = NULL) {
  if (nzchar(busy)) return(busy_view(busy))
  summary <- current_summary(interview)
  answers <- shiny::actionButton("show_answers", "Your answers and their marks", class = "btn-link btn-sm")
  if (!is.null(summary) && !summary$agreed) {
    return(from_colette(
      htmltools::p(class = "question", "This is what I understood. Change what is not right."),
      htmltools::tagAppendAttributes(
        shiny::textAreaInput("summary", NULL, typed %||% summary$text, rows = 8, width = "100%"),
        .cssSelector = "textarea", `aria-label` = "Summary of the interview", `data-send` = "summary_agree"
      ),
      htmltools::p(class = "text-secondary small", marks_count(interview), " The summary goes in your private record, and the draft of this journal starts from it."),
      htmltools::div(
        class = "d-flex gap-2 align-items-center flex-wrap",
        shiny::actionButton("summary_agree", "I agree", class = "btn-primary", title = "Ctrl+Enter, or Cmd+Enter"),
        shiny::actionButton("interview_summary", "Summarise again", disabled = !has_ai), answers
      )
    ))
  }
  stale <- !is.null(interview$summary) && is.null(summary)
  from_colette(
    if (!is.null(summary)) {
      # Agreed to already: what is left to decide comes first.
      htmltools::tags$details(
        open = if (is.null(dispatch)) NA, class = "mb-2", htmltools::tags$summary("What you agreed to"),
        htmltools::p(class = "summary", summary$text)
      )
    } else htmltools::p(
      class = "question",
      if (stale) "You took an answer off the record, and my summary may tell it. I left it out."
      else "The interview is over. Its record is not written yet."
    ),
    if (is.null(dispatch)) htmltools::p(class = "text-secondary small", marks_count(interview)),
    dispatch,
    htmltools::div(
      class = "d-flex gap-2 align-items-center flex-wrap decide",
      shiny::actionButton("interview_record", "Write the record", class = "btn-primary"),
      if (has_summary_material(interview)) shiny::actionButton(
        "interview_summary", if (is.null(interview$summary)) "Summarise it first" else "Summarise again",
        class = if (!is.null(dispatch)) "btn-link btn-sm", disabled = !has_ai
      ),
      if (!is.null(dispatch)) shiny::actionButton("interview_dispatch", "Sort the answers again", class = "btn-link btn-sm", disabled = !has_ai),
      answers,
      htmltools::span(class = "text-secondary small", if (is.null(dispatch)) "The marks are" else "The marks and what goes where are", " final once it is written.")
    )
  )
}

marks_count <- function(interview) {
  n <- table(factor(vapply(interview$turns[answers_of(interview)], function(turn) turn$mark, ""), levels = marks))
  labels <- c(public = "public", team = "for the team", me = "for you only", "off-record" = "off the record")
  paste0("You gave ", sum(n), if (sum(n) == 1) " answer: " else " answers: ", and_list(paste(n, labels[names(n)])[n > 0]), ".")
}

# The whole conversation, with marks that can be changed until the record is written.
conversation_view <- function(interview, busy) {
  lapply(seq_along(interview$turns), function(i) {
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
}

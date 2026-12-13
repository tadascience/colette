#' Work on a journal in the browser
#'
#' Opens a local application to move between days, write entries, collect GitHub activity, draw its
#' graphs, be interviewed, ask for drafts, and publish.
#'
#' It only answers to this computer. It has no login, and whoever can open it can publish with your
#' credentials: do not host it.
#'
#' @param path A [journal()], or its path. Or several, such as a public and a private one: the application opens on the first,
#'   and its title bar goes from one to the other. Each keeps its own settings, activity, interviews and unsaved text, and is
#'   published on its own. A journal that dispatches its interviews brings those it dispatches to, see [suggest_dispatch()]. One that cannot be opened is reported, and the others are opened.
#' @param ai What [ai_provider()] returns, or `NULL` to work without AI. By default, what each journal's
#'   settings say. A model can also be chosen in the application.
#' @param api A function called like [gh::gh()].
#' @param ... Passed to [shiny::runApp()], for example `port` or `launch.browser`.
#' @export
run_app <- function(path = ".", ai = configured_ai(path), api = gh::gh, ...) {
  # `ai` is evaluated after this, for the journals that could be opened.
  path <- open_journals(path)
  shiny::runApp(colette_app(path, ai, api), host = "127.0.0.1", ...)
}

# A list of journals, named as in the address of their page.
open_journals <- function(path) {
  if (inherits(path, "colette_journal")) path <- list(path)
  if (!length(path)) cli::cli_abort("There is no journal to open.")
  journals <- if (length(path) == 1L) {
    list(journal(path[[1]]))
  } else {
    # One journal works without the other.
    Filter(Negate(is.null), lapply(path, open_or_warn))
  }
  if (!length(journals)) cli::cli_abort("None of these journals can be opened.")
  names(journals) <- vapply(journals, function(j) journal_id(j$root), "")
  if (anyDuplicated(names(journals))) cli::cli_abort("The same journal is given twice.")
  # A journal that holds the interviews of others brings them.
  for (journal in journals) if (dispatches(journal)) {
    others <- dispatch_journals(journal)
    journals <- c(journals, others[setdiff(names(others), names(journals))])
  }
  check_memories(journals)
  journals
}

journal_address <- function(journal, day = NULL) {
  paste0("?journal=", utils::URLencode(journal_id(journal$root), reserved = TRUE), if (!is.null(day)) paste0("&day=", day))
}

# The day named in the address of a page, or today. An address is typed by anybody: what is not a day that came is ignored.
asked_day <- function(search, today) {
  day <- shiny::parseQueryString(search %||% "")$day
  p <- if (!is.null(day)) tryCatch(parse_period(day), error = function(e) NULL)
  if (is.null(p) || p$kind != "day" || p$first > as.Date(today)) today else p$id
}

# For each journal, the one where its interviews are held, when it is another.
interview_homes <- function(journals) {
  homes <- Filter(dispatches, journals)
  lapply(stats::setNames(names(journals), names(journals)), function(id) {
    if (dispatches(journals[[id]])) return(NULL)
    for (home in homes) if (id %in% names(dispatch_journals(home))) return(home)
    NULL
  })
}

# Who answers for each journal. The application opens without AI rather than not at all.
configured_ai <- function(journals) {
  lapply(journals, function(journal) {
    tryCatch(ai_provider(journal), error = function(e) {
      cli::cli_inform(c("!" = "Starting without AI.", i = error_text(e)))
      NULL
    })
  })
}

# The journal named in the address of a page, `?journal=<id>`, or the first one.
asked_journal <- function(search, journals) {
  id <- shiny::parseQueryString(search %||% "")$journal
  if (!is.null(id) && id %in% names(journals)) id else names(journals)[1]
}

colette_app <- function(path, ai = NULL, api = gh::gh) {
  journals <- open_journals(path)
  if (is.null(ai) || inherits(ai, "colette_ai")) ai <- rep(list(ai), length(journals))
  # A server for each journal, which is given no other: that is what keeps them apart. The one that holds the interviews opens
  # the others itself, and the others only know where it is. Going to another journal loads the page
  # again, in a new session.
  servers <- Map(function(journal, ai, home) app_server(journal, ai, api, home = home), journals, ai, interview_homes(journals))
  ui <- function(request) {
    app_ui(journals[[asked_journal(request$QUERY_STRING, journals)]], journals)
  }
  server <- function(input, output, session) {
    servers[[asked_journal(shiny::isolate(session$clientData$url_search), journals)]](input, output, session)
  }
  shiny::shinyApp(ui, server, onStart = function() {
    # Messages are shown on a page, which wraps them itself.
    old <- options(cli.width = 10000L)
    shiny::onStop(function() options(old))
  })
}

# An error as a notification: the application goes on.
report <- function(expr, session = shiny::getDefaultReactiveDomain()) {
  tryCatch(
    expr,
    shiny.silent.error = function(e) stop(e),
    error = function(e) {
      tell(error_text(e), "error", session)
      invisible(NULL)
    }
  )
}

# Runs `collect(journal, progress)` for each journal, with one bar for all.
with_collection <- function(journals, collect) {
  shiny::withProgress(message = "Collecting from GitHub\u2026", value = 0, {
    for (i in seq_along(journals)) {
      title <- if (length(journals) > 1L) paste0(journals[[i]]$config$title, ": ")
      collect(journals[[i]], function(done, text) {
        shiny::setProgress((i - 1 + done) / length(journals), detail = paste0(title, text))
      })
    }
  })
}

error_text <- function(e) cli::ansi_strip(rlang::cnd_message(e))

# `more` is shown under the text, such as a link, and leaves the time to click it.
tell <- function(text, type = "message", session = shiny::getDefaultReactiveDomain(), more = NULL) {
  shiny::showNotification(
    htmltools::div(style = "white-space: pre-wrap", text), action = more, type = type,
    duration = if (type == "message") if (is.null(more)) 6 else 30, session = session
  )
}

# `connect` makes a provider from the name of a model. `home` is the journal where the interviews of this one are held, if it is
# another.
app_server <- function(journal, ai, api, connect = function(model) model_ai(model, journal), home = NULL) {
  force(home)
  force(journal)
  force(api)
  force(connect)
  # Here and not in a session: it stays when the page is loaded again.
  ai <- shiny::reactiveVal(ai)
  function(input, output, session) {
    today <- function() format(journal_today(journal))
    first_day <- asked_day(shiny::isolate(session$clientData$url_search), today())
    state <- shiny::reactiveValues(
      period = first_day, day = first_day, month = month_of(first_day),
      page = NULL,     # the page as it is in its file
      text = "",       # the text in the editor
      load = 0L,       # goes up each time the editor is given a new text
      files = 0L,      # goes up each time files change
      draft = NULL, drafting = FALSE,
      drafted = FALSE, # whether a draft was used in the text, since it was last saved
      interview = NULL, thinking = FALSE,
      doing = "",      # what Colette is doing, while thinking
      looking = NULL,  # the day whose activity is being collected, or about to be
      unseen = NULL    # why GitHub could not be read
    )
    changed <- function() state$files <- shiny::isolate(state$files) + 1L
    # The journals that the interviews held here are for, this one first. NULL when they are for this one only.
    journals <- if (dispatches(journal)) dispatch_journals(journal)

    # ---- the page being written ----

    # Each load makes a new text box, numbered, so that the text of one page is never taken for another's.
    show_page <- function(period, text = NULL) {
      page <- read_page(journal, period)
      drafted <- FALSE
      if (is.null(text)) {
        unsaved <- read_unsaved(journal, period)
        if (!is.null(unsaved) && identical(unsaved$text, page$text)) {
          forget_unsaved(journal, period)
          unsaved <- NULL
        }
        if (!is.null(unsaved)) {
          # The file the text was based on, not the one there is now: saving must notice a difference.
          page["hash"] <- list(unsaved$hash)
        }
        text <- unsaved$text %||% page$text
        drafted <- isTRUE(unsaved$drafted)
      }
      state$drafted <- drafted
      state$period <- page$period
      state$page <- page
      state$text <- text
      state$draft <- NULL
      state$load <- shiny::isolate(state$load) + 1L
    }
    # The browser sends every change at once, before any click that follows. A Shiny text input waits for a
    # pause in the typing: what was typed just before leaving a page would be lost.
    shiny::observeEvent(input$typed, {
      if (input$typed$load != state$load || identical(input$typed$text, state$text)) return()
      state$text <- input$typed$text
      remember(state$period)
    }, priority = 100)
    remember <- function(period) {
      before <- file.exists(unsaved_path(journal, period))
      if (identical(state$text, state$page$text)) forget_unsaved(journal, period)
      else keep_unsaved(journal, period, state$text, state$page$hash, state$drafted)
      if (before != file.exists(unsaved_path(journal, period))) unsaved_changed()
    }
    unsaved_count <- shiny::reactiveVal(0L)
    unsaved_changed <- function() unsaved_count(shiny::isolate(unsaved_count()) + 1L)
    is_dirty <- shiny::reactive(!is.null(state$page) && !identical(state$text, state$page$text))

    shiny::isolate(show_page(first_day))

    go <- function(to) {
      period <- parse_period(to)
      show_page(period$id)
      state$day <- day_in(period)
      state$month <- month_of(state$day)
      state$interview <- latest_interview(period)
      look_up()
      period
    }
    # A day starts with what happened in it, and a longer period with what it gathers.
    shiny::observeEvent(input$go, report({
      day <- go(input$go)$kind == "day"
      if (day) bslib::nav_select("tab", "interview")
      else if (identical(input$tab, "interview")) bslib::nav_select("tab", "activity")
    }))
    shiny::observeEvent(input$leaf, report(go(input$leaf)))
    # The day to go to from a longer period: the last one looked at, or else its last entry.
    day_in <- function(p) {
      if (p$kind == "day") return(p$id)
      day <- as.Date(state$day)
      if (day >= p$first && day <= p$last) return(state$day)
      dates <- list_entries(journal)$date
      dates <- dates[dates >= p$first & dates <= p$last]
      format(if (length(dates)) max(dates) else p$first)
    }
    shiny::observeEvent(input$month, report(state$month <- parse_period(input$month)$id))

    output$calendar <- shiny::renderUI({
      state$files
      unsaved_count()
      unsaved <- sub("[.]json$", "", list.files(file.path(journal$data, "unsaved")))
      calendar_ui(journal, state$month, state$period, format(list_entries(journal)$date), unsaved, today())
    })

    output$page_header <- shiny::renderUI({
      daily <- parse_period(state$period)$kind == "day"
      state$load
      busy <- state$drafting
      htmltools::div(
        class = "d-flex gap-2 align-items-center flex-wrap",
        period_nav(state$period, state$day, today()),
        htmltools::h1(class = "h4 mb-0 me-auto", period_title(state$period)),
        shiny::uiOutput("saved", inline = TRUE),
        # Not next to a question: they are about the page.
        if (!is.null(ai()) && !identical(input$tab, "interview")) htmltools::tagList(
          if (daily) shiny::actionButton("ask_summary", "Suggest a summary", class = "btn-sm", disabled = busy),
          shiny::actionButton("ask_page", if (daily) "Suggest the entry" else "Suggest the overview", class = "btn-sm", disabled = busy)
        ),
        if (!identical(input$tab, "interview") || is_dirty()) shiny::actionButton("save", "Save", class = "btn-primary btn-sm")
      )
    })
    published_link <- function() {
      state$files
      page <- published_page(journal, state$period)
      if (!is.null(page)) link_out(page, read_on(page), class = "ms-2")
    }
    output$saved <- shiny::renderUI({
      label <- if (state$drafting) "Colette is writing\u2026" else if (is_dirty()) "Not saved" else if (state$page$exists) "Saved" else "No page yet"
      htmltools::tagList(
        htmltools::span(class = if (is_dirty()) "text-warning-emphasis" else "text-secondary", role = "status", label),
        published_link(),
        if (is_dirty()) shiny::actionButton("revert", "Discard changes", class = "btn-sm ms-2")
      )
    })

    output$editor <- shiny::renderUI({
      # Without an id, so that Shiny does not make an input of it.
      htmltools::tags$textarea(
        class = "form-control", `aria-label` = "Text of the page", spellcheck = "true",
        oninput = sprintf("Shiny.setInputValue('typed', {load: %d, text: this.value})", state$load),
        shiny::isolate(state$text)
      )
    })
    shown_text <- shiny::debounce(shiny::reactive(state$text), 400)
    output$preview <- shiny::renderUI({
      htmltools::tags$iframe(
        class = "colette-preview", title = "Preview", sandbox = "allow-popups",
        srcdoc = preview_html(journal, shiny::isolate(state$period), shown_text())
      )
    })

    # The text matters more than its graph: a graph that cannot be drawn is reported, and the text is saved.
    follow_graph <- function(period) {
      if (parse_period(period)$kind == "day") report(keep_day_graph(journal, period))
    }
    # TRUE when the text is in its file.
    save <- function() {
      tryCatch({
        page <- write_page(journal, state$period, state$text, state$page$hash)
        if (state$drafted) keep_drafted(journal, page$period)
        follow_graph(page$period)
        state$drafted <- FALSE
        state$page <- page
        # Only a final line break can differ: the text box does not need a new text for that.
        state$text <- page$text
        forget_unsaved(journal, page$period)
        unsaved_changed()
        changed()
        TRUE
      }, colette_changed_on_disk = function(e) {
        shiny::showModal(shiny::modalDialog(
          title = "The file changed since you opened it",
          htmltools::p("Something else wrote to ", htmltools::code(state$page$path), ". This is how it differs from your text:"),
          diff_view(read_page(journal, state$period)$text, state$text),
          footer = htmltools::tagList(
            shiny::actionButton("take_file", "Use the file, drop my text"),
            shiny::actionButton("take_mine", "Keep my text, replace the file"),
            shiny::modalButton("Decide later")
          )
        ))
        FALSE
      }, error = function(e) {
        tell(error_text(e), "error")
        FALSE
      })
    }
    shiny::observeEvent(input$save, if (save()) tell("Saved. It is on this computer, and not published yet."))
    discard <- function() {
      forget_unsaved(journal, state$period)
      unsaved_changed()
      show_page(state$period)
      follow_graph(state$period)
      changed()
    }
    shiny::observeEvent(input$take_file, {
      shiny::removeModal()
      discard()
    })
    shiny::observeEvent(input$take_mine, report({
      shiny::removeModal()
      state$page <- read_page(journal, state$period)
      save()
    }))
    shiny::observeEvent(input$revert, {
      shiny::req(is_dirty())
      shiny::showModal(shiny::modalDialog(
        title = "Discard your changes?",
        "The text goes back to what is in the file. Your changes cannot be brought back.",
        footer = htmltools::tagList(
          shiny::modalButton("Keep them"), shiny::actionButton("revert_now", "Discard", class = "btn-danger")
        )
      ))
    })
    shiny::observeEvent(input$revert_now, {
      shiny::removeModal()
      discard()
    })
    # A new text in the editor, not saved.
    put_text <- function(text, drafted = state$drafted) {
      page <- state$page
      force(drafted)
      show_page(state$period, text)
      state$page <- page
      state$drafted <- drafted
      remember(state$period)
    }

    # ---- activity ----

    output$activity <- shiny::renderUI({
      state$files
      if (parse_period(state$period)$kind != "day") {
        return(gathered_view(journal, gather_period(journal, state$period), today()))
      }
      activity_view(journal, read_activity(journal, state$period))
    })
    # A period that is not over is collected up to today.
    collect <- function(period) {
      with_collection(list(journal), function(journal, progress) {
        refresh_activity(journal, min(parse_period(period)$last, journal_today(journal)), api, progress)
      })
      changed()
    }
    draw <- function(period) {
      shiny::withProgress(message = "Drawing\u2026", value = NULL, write_activity_graphs(journal, period))
      changed()
    }
    shiny::observeEvent(input$refresh, report(collect(state$period)))
    # From a graph: collects what is missing, then draws. The graph of a day is drawn when it is shown.
    shiny::observeEvent(input$update_activity, report({
      period <- parse_period(input$update_activity)
      collect(period$id)
      if (period$kind != "day") draw(period$id)
    }))
    shiny::observeEvent(input$scaffold, report({
      if (nzchar(trimws(state$text))) cli::cli_abort("This page already has a text. It is not replaced.")
      if (parse_period(state$period)$kind == "day") {
        activity <- read_activity(journal, state$period)
        if (is.null(activity) && follows_repos(journal)) tell("The page starts empty: the activity of this day has not been collected.")
        put_text(scaffold_entry(journal, state$period, activity))
      } else {
        if (!any(gather_period(journal, state$period)$pages$exists)) cli::cli_abort("{period_title(state$period)} has no page to start from.")
        put_text(scaffold_overview(journal, state$period))
      }
      bslib::nav_select("tab", "write")
    }))

    # ---- graphs ----

    output$graph_periods <- shiny::renderUI({
      p <- parse_period(state$period)
      choices <- unique(c(if (p$kind == "day") p$id, if (p$kind != "year") month_of(p$first), p$year))
      names(choices) <- vapply(choices, period_title, "")
      shiny::radioButtons("graph_period", NULL, choices, inline = TRUE)
    })
    output$graphs <- shiny::renderUI({
      state$files
      shiny::req(input$graph_period)
      if (parse_period(input$graph_period)$kind != "day") return(graphs_view(journal, input$graph_period))
      day_graph() %||% htmltools::p(class = "text-secondary mt-3", "No activity to draw.")
    })
    # Drawn once, for the two tabs that show it.
    day_graph <- shiny::reactive({
      state$files
      if (parse_period(state$period)$kind == "day") day_graph_view(journal, state$period)
    })
    # The day in all the journals that the interview is for. It tells more than this journal may: it is only looked at.
    whole_day_graph <- shiny::reactive({
      if (is.null(journals)) return(day_graph())
      state$files
      if (parse_period(state$period)$kind == "day") day_graph_view(journal, state$period, journals[-1])
    })
    whole_day <- function() {
      graph <- whole_day_graph()
      if (is.null(graph)) return(NULL)
      totals <- day_totals(day_timeline(journal, shiny::isolate(state$period), journals[-1]))
      htmltools::tagList(graph, htmltools::p(class = "totals text-secondary text-center", totals))
    }
    # The same, low enough to stay above the questions. A click opens it in large.
    day_strip <- shiny::reactive({
      state$files
      graph <- day_graph_view(journal, state$period, journals[-1], compact = TRUE)
      if (!is.null(graph)) shiny::actionLink("show_day", graph, class = "colette-strip", title = "See the day in large")
    })
    output$interview_graph <- shiny::renderUI({
      state$files
      shiny::req(parse_period(state$period)$kind == "day")
      if (stage() == "during") return(day_strip())
      if (stage() != "before") return(NULL)
      whole_day() %||% if (is.null(state$looking) && !length(gaps()) && as.Date(state$period) <= journal_today(journal)) {
        htmltools::p(class = "text-secondary", "Nothing on GitHub that day. There may still be something to tell.")
      }
    })
    page_shows_graph <- shiny::reactive({
      parse_period(state$period)$kind == "day" && shows_day_graph(state$text, state$period)
    })
    output$graph_action <- shiny::renderUI({
      shiny::req(input$graph_period)
      state$files
      # What was collected gets old while the application is open.
      shiny::invalidateLater(60000)
      period <- if (parse_period(input$graph_period)$kind == "day") state$period else input$graph_period
      graph_buttons(period, activity_gap(journal, period), !is.null(day_graph()), page_shows_graph())
    })
    shiny::observeEvent(input$graph_add, report({
      gap <- activity_gap(journal, state$period)
      if (!is.null(gap)) cli::cli_abort(c("{gap}", i = "Collect it first."))
      if (!nzchar(trimws(state$text))) cli::cli_abort("The page is empty. Start it first.")
      write_day_graph(journal, state$period)
      put_text(add_day_graph(state$text, state$period))
      tell("Added to the page, which is not saved yet. Move its line where you want it.")
    }))
    shiny::observeEvent(input$graph_remove, report({
      put_text(remove_day_graph(state$text, state$period))
      tell("Removed from the page, which is not saved yet.")
    }))
    shiny::observeEvent(input$redraw, report(draw(input$graph_period)))

    # ---- drafts ----

    ask_draft <- function(what) {
      report({
        need_ai(ai())
        period <- state$period
        current <- state$text
        request <- draft_request(journal, period, what, current)
        state$drafting <- TRUE
        answer <- promises::then(run_request_async(ai(), request), function(reply) {
          state$drafting <- FALSE
          if (state$period != period) {
            tell(sprintf("The draft for %s is dropped: you moved to another page.", period_title(period)), "warning", session)
          } else {
            state$draft <- c(receive_draft(journal, period, what, current, reply), list(from = current))
            bslib::nav_select("tab", "write", session = session)
          }
        })
        promises::catch(answer, function(e) {
          state$drafting <- FALSE
          tell(error_text(e), "error", session)
        })
        # The application answers to other clicks while the model writes.
        invisible(NULL)
      })
    }
    shiny::observeEvent(input$ask_summary, ask_draft("summary"))
    shiny::observeEvent(input$ask_page, ask_draft("page"))
    output$draft <- shiny::renderUI({
      shiny::req(state$draft)
      draft_view(state$draft, state$draft$from)
    })
    shiny::observeEvent(input$draft_drop, state$draft <- NULL)
    shiny::observeEvent(input$draft_use, report({
      draft <- shiny::req(state$draft)
      if (!draft$usable) cli::cli_abort("This draft cannot be used.")
      if (!identical(draft$from, state$text)) {
        cli::cli_abort("You changed the text since asking for this draft. Ask again, so that your changes are kept.")
      }
      put_text(draft$text, drafted = TRUE)
    }))

    # ---- interviews ----

    latest_interview <- function(period) {
      if (period$kind != "day") return(NULL)
      found <- list_interviews(journal, period$first)
      if (nrow(found)) read_interview(journal, found$id[nrow(found)])
    }
    state$interview <- latest_interview(parse_period(first_day))
    # Its own reactive: a page is not shown again for each answer, only when the stage changes.
    stage <- shiny::reactive(interview_stage(state$interview))

    output$interview <- shiny::renderUI({
      if (parse_period(state$period)$kind != "day") {
        return(htmltools::p(class = "text-secondary", "Choose a day: an interview is about a day."))
      }
      interview <- state$interview
      if (!is.null(home) && is.null(interview)) {
        state$files
        return(held_elsewhere_view(
          home, state$period, nrow(public_passages(journal, state$period)) > 0L, page_progress(journal, state$period),
          !is.null(ai()), state$drafting
        ))
      }
      has_ai <- !is.null(ai())
      switch(stage(),
        before = , told = before_view(
          journal, interview, list_interviews(journal, state$period), has_ai,
          state$thinking || state$drafting || !is.null(state$looking), if (stage() == "told") elsewhere_view(journals, state$period)
        ),
        during = during_view(journal, interview, has_ai, state$thinking, typed[[typing(interview)]] %||% ""),
        after = after_view(interview, has_ai, if (state$thinking) state$doing else "", typed[[typing(interview)]], dispatched())
      )
    })
    # What is being typed, so that it is found again after a look at another day. It is not for the file: the answer may be
    # meant to be off the record.
    typed <- new.env()
    typing <- function(interview) paste(interview$id, length(interview$turns), if (interview$finished) "summary" else "answer")
    shiny::observeEvent(input$answer, if (stage() == "during") typed[[typing(state$interview)]] <- input$answer)
    shiny::observeEvent(input$summary, if (stage() == "after") typed[[typing(state$interview)]] <- input$summary)

    # On demand, over the question.
    shiny::observeEvent(input$show_day, shiny::showModal(shiny::modalDialog(
      title = period_title(state$period), size = "xl", easyClose = TRUE, footer = shiny::modalButton("Close"),
      whole_day() %||% htmltools::p("Nothing is known of this day on GitHub.")
    )))
    shiny::observeEvent(input$show_answers, shiny::showModal(shiny::modalDialog(
      title = "Your answers", size = "l", easyClose = TRUE, footer = shiny::modalButton("Close"), shiny::uiOutput("conversation")
    )))
    output$conversation <- shiny::renderUI(conversation_view(shiny::req(state$interview), state$thinking))

    dispatched <- function() {
      interview <- state$interview
      if (is.null(journals)) return(NULL)
      dispatch_view(journal, with_passages(journal, interview, journals), journals, state$thinking)
    }

    # ---- looking a day up ----

    # Colette asks about the day in all the journals: each needs its activity.
    gaps <- function() {
      period <- parse_period(state$period)
      if (period$kind != "day") return(NULL)
      Filter(function(j) !is.null(activity_gap(j, period$id)), journals %||% list(journal))
    }
    # Choosing a day is enough for Colette to read what is missing from it. It waits a little, so that going through several days
    # reads the last one only, and so that the page is shown first: reading holds the application for some seconds.
    look_up <- function() shiny::isolate({
      day <- state$period
      state$unseen <- NULL
      if (!length(gaps())) {
        state$looking <- NULL
        return(invisible())
      }
      state$looking <- day
      later::later(function() {
        if (session$isClosed()) return()
        shiny::withReactiveDomain(session, shiny::isolate({
          if (!identical(state$looking, day) || state$period != day) return()
          problems <- character()
          once <- asking_once(api)
          tryCatch(
            with_collection(gaps(), function(journal, progress) tryCatch(
              look_up_day(journal, day, once, progress), error = function(e) problems <<- union(problems, error_text(e))
            )),
            # Whatever happens, the day can be told without it.
            finally = state$looking <- NULL
          )
          if (length(problems)) state$unseen <- paste(problems, collapse = "\n")
          changed()
        }))
      }, 0.4)
      invisible()
    })
    shiny::isolate(look_up())
    shiny::observeEvent(input$look_again, look_up())
    output$interview_gaps <- shiny::renderUI({
      state$files
      if (!stage() %in% c("before", "told")) return(NULL)
      if (!is.null(state$looking)) return(looking_view())
      if (!is.null(state$unseen)) {
        return(missing_view(paste0("GitHub could not be read. You can go on without it.\n", state$unseen), "Try again"))
      }
      # What was collected gets old while the application is open.
      shiny::invalidateLater(60000)
      gaps <- gaps()
      if (!length(gaps)) return(NULL)
      missing_view(
        if (is.null(journals)) activity_gap(journal, state$period)
        else paste0("The activity of this day is missing or incomplete in ", and_list(vapply(gaps, function(j) j$config$title, "")), "."),
        "Look again"
      )
    })
    sort_answers <- function(interview) {
      think(interview, dispatch_request(journal, interview), function(reply) {
        receive_dispatch(journal, interview, reply)
      }, "Colette is sorting your answers\u2026")
    }
    shiny::observeEvent(input$interview_dispatch, report({
      need_ai(ai())
      sort_answers(state$interview)
    }))
    shiny::observeEvent(input$passage, report({
      if (state$thinking) cli::cli_abort("Wait for Colette to answer, then change the passages.")
      state$interview <- keep_passage(
        journal, with_passages(journal, state$interview, journals), input$passage$row, input$passage$kept
      )
    }))
    # Runs a request, then `done(reply)`, then `after(interview)`. The interview is in its file before and after.
    think <- function(interview, request, done, doing = "Colette is thinking\u2026", after = NULL) {
      state$interview <- interview
      state$thinking <- TRUE
      state$doing <- doing
      answer <- promises::then(run_request_async(ai(), request), function(reply) {
        state$thinking <- FALSE
        result <- done(reply)
        # The page may have changed meanwhile: show the interview only where it belongs.
        if (state$period != interview$date) return()
        state$interview <- result
        if (!is.null(after)) after(result)
      })
      promises::catch(answer, function(e) {
        state$thinking <- FALSE
        tell(paste0(error_text(e), "\nThe interview is saved: continue when you want."), "error", session)
      })
      invisible(NULL)
    }
    next_question <- function(interview) {
      name <- ai()$name
      think(interview, question_request(journal, interview), function(reply) {
        receive_question(journal, interview, reply, name)
      }, after = conclude)
    }
    # The interview ends with what Colette understood. Not asked when nothing may be told back.
    conclude <- function(interview) {
      if (interview$finished && has_summary_material(interview) && !is.null(ai())) summarise(interview)
    }
    summarise <- function(interview) {
      think(interview, summary_request(journal, interview), function(reply) {
        rm(list = intersect(typing(interview), ls(typed)), envir = typed)
        receive_summary(journal, interview, reply)
      }, "Colette is putting together what you said\u2026")
    }
    shiny::observeEvent(input$interview_summary, report({
      need_ai(ai())
      summarise(state$interview)
    }))
    shiny::observeEvent(input$summary_agree, report({
      interview <- agree_summary(journal, state$interview, input$summary)
      # Who decides where the answers go does it with this in mind: not before. Alone, a journal has nothing to decide.
      if (is.null(journals)) write_record(interview)
      else if (is.null(ai())) state$interview <- interview
      else sort_answers(interview)
    }))
    shiny::observeEvent(input$interview_start, report({
      need_ai(ai())
      focus <- trimws(input$interview_focus %||% "")
      next_question(start_interview(journal, state$period, input$interview_kind %||% "daily", focus = if (nzchar(focus)) focus))
    }))
    shiny::observeEvent(input$draft_entry, ask_draft("page"))
    shiny::observeEvent(input$interview_answer, report({
      need_ai(ai())
      next_question(give_answer(journal, state$interview, input$answer, input$answer_mark))
    }))
    shiny::observeEvent(input$interview_continue, report({
      need_ai(ai())
      next_question(state$interview)
    }))
    shiny::observeEvent(input$interview_end, report({
      interview <- state$interview
      # An answer that was being typed is not lost: it is seen, and its mark changed, before anything is written.
      if (waiting_for_answer(interview) && nzchar(trimws(input$answer %||% ""))) {
        interview <- give_answer(journal, interview, input$answer, input$answer_mark)
      }
      state$interview <- end_interview(journal, interview)
      conclude(state$interview)
    }))
    shiny::observeEvent(input$interview_id, report(state$interview <- read_interview(journal, input$interview_id)))
    shiny::observeEvent(input$remark, report({
      # The reply on its way is added to the interview as it was when it left.
      if (state$thinking) cli::cli_abort("Wait for Colette to answer, then change the mark.")
      state$interview <- mark_answer(journal, state$interview, input$remark$turn, input$remark$mark)
    }))
    write_record <- function(interview) {
      name <- ai()$name
      record <- function(notes) {
        done <- save_record(journal, interview, notes, if (!is.null(notes)) name, api)
        # What is committed and pushed here is the private record, and no entry: "pushed" alone was taken for published.
        tell(paste0("Your answers are in the private record. No entry is written or published yet.\n\n", done$kept), session = session)
        read_interview(journal, interview$id)
      }
      if (is.null(ai())) state$interview <- record(NULL)
      else think(interview, record_request(journal, interview), record, "Colette is writing the record\u2026")
    }
    shiny::observeEvent(input$interview_record, report(write_record(state$interview)))

    # Asked by journals.js. What was typed came before, and is kept by now.
    shiny::observeEvent(input$leave_for, session$sendCustomMessage("colette-go", input$leave_for))

    # ---- the tour ----

    if (!file.exists(toured_path())) session$sendCustomMessage("colette-tour", TRUE)
    shiny::observeEvent(input$toured, {
      dir.create(dirname(toured_path()), recursive = TRUE, showWarnings = FALSE, mode = "0700")
      write_text(toured_path(), "")
    })

    # ---- setting AI up ----

    declined <- file.path(journal$data, "without-ai")
    looked <- shiny::reactiveVal(0L)  # goes up to look again for a key, or for Ollama
    trying <- shiny::reactiveVal(FALSE)
    failure <- shiny::reactiveVal(NULL)
    ai_name <- shiny::reactive(ai()$name)
    output$ai_status <- shiny::renderUI({
      state$files
      if (is.null(ai_name())) return(ai_invitation(file.exists(declined)))
      # Counted again when a reply arrives.
      state$thinking
      state$drafting
      trying()
      htmltools::div(
        class = "colette-legend",
        paste0("AI: ", ai_name(), " \u00b7 "), shiny::actionLink("setup_ai", "Change"),
        htmltools::div(usage_text(journal))
      )
    })
    shiny::observeEvent(input$decline_ai, {
      write_text(data_file(journal, "without-ai"), "")
      changed()
    })
    open_setup <- function() {
      failure(NULL)
      shiny::showModal(setup_ai_dialog(ai()$name))
    }
    shiny::observeEvent(input$setup_ai, open_setup())
    shiny::observeEvent(input$setup_ai_here, open_setup())
    shiny::observeEvent(input$ai_service, failure(NULL))
    shiny::observeEvent(input$ai_check, {
      if (file.exists(renviron_path())) readRenviron(renviron_path())
      looked(looked() + 1L)
    })
    ollama <- shiny::reactive({
      looked()
      if (identical(input$ai_service, "ollama")) local_models()
    })
    program <- shiny::reactive({
      looked()
      if (is_tool(input$ai_service)) tool_status(input$ai_service)
    })
    output$ai_details <- shiny::renderUI({
      looked()
      service_view(shiny::req(input$ai_service), shiny::isolate(ai()$name), ollama(), program())
    })
    output$ai_connect_button <- shiny::renderUI({
      looked()
      service <- shiny::req(input$ai_service)
      ready <- if (is_tool(service)) isTRUE(program()$signed_in)
        else if (!has_ellmer()) FALSE
        else if (service == "ollama") length(ollama()) > 0L
        else has_key(ai_services[[service]])
      shiny::actionButton("ai_connect", if (trying()) "Connecting\u2026" else "Connect", class = "btn-primary", disabled = !ready || trying())
    })
    output$ai_result <- shiny::renderUI({
      htmltools::div(class = "alert alert-danger", style = "white-space: pre-wrap", role = "alert", shiny::req(failure()))
    })
    shiny::observeEvent(input$ai_connect, {
      if (trying()) return()
      model <- trimws(input$ai_model %||% "")
      model <- paste(c(shiny::req(input$ai_service), if (nzchar(model)) model), collapse = "/")
      failure(NULL)
      trying(TRUE)
      # Kept only when it answers.
      answer <- promises::then(promises::promise(function(resolve, reject) {
        resolve(run_request_async(connect(model), hello_request()))
      }), function(reply) {
        save_model(journal, model)
        ai(connect(model))
        trying(FALSE)
        shiny::removeModal(session)
        tell(paste0("Colette is ready, with ", model, "."), session = session)
      })
      promises::catch(answer, function(e) {
        trying(FALSE)
        failure(paste0("It did not work, and nothing was changed.\n", error_text(e)))
      })
      invisible(NULL)
    })
    shiny::observeEvent(input$ai_stop, report({
      save_model(journal, NULL)
      ai(NULL)
      shiny::removeModal()
      tell("Colette works without AI now. Your interviews and pages are as they were.")
    }))

    # ---- publication ----

    output$pending <- shiny::renderUI({
      state$files
      plan <- tryCatch(publish_plan(journal), error = function(e) NULL)
      if (is.null(plan)) return(htmltools::p(class = "colette-legend", "Not a Git repository yet: nothing can be published."))
      n <- sum(plan$files$publish)
      commits <- length(stats::na.omit(plan$commits))
      text <- c(
        if (n) sprintf("%d file%s to publish", n, if (n == 1) "" else "s"),
        if (commits) sprintf("%d commit%s not pushed", commits, if (commits == 1) "" else "s")
      )
      htmltools::p(class = "colette-legend", if (length(text)) paste(text, collapse = ", ") else if (anyNA(plan$commits)) "No changes. Never published from here." else "Nothing is waiting to be published.")
    })
    shiny::observeEvent(input$publish, report({
      if (is_dirty() && !save()) return()
      plan <- publish_plan(journal)
      pages <- plan$files$path[plan$files$publish]
      pages <- pages[!vapply(pages, function(path) is.null(path_period(path)), logical(1))]
      pages <- pages[file.exists(file.path(journal$root, pages))]
      shiny::showModal(publish_dialog(journal, plan, if (journal$config$editorial$status_line) pages))
    }))
    tell_published <- function(files) {
      periods <- unlist(lapply(files, path_period))
      pages <- Filter(Negate(is.null), lapply(stats::setNames(periods, periods), function(period) published_page(journal, period)))
      later <- any(vapply(pages, function(page) page$on == "website", logical(1)))
      tell(
        paste0(if (length(pages)) "Published." else "Published, without any entry: only other files had changed.", if (later) " The website follows in a few minutes."),
        more = if (length(pages)) lapply(names(pages), function(period) htmltools::div(link_out(pages[[period]], period_title(period))))
      )
    }
    shiny::observeEvent(input$publish_now, report({
      # Only what still applies: an input keeps its value after its dialog is gone.
      files <- intersect(input$publish_files, publish_plan(journal)$files$path)
      edited <- intersect(input$publish_edited, files)
      message <- trimws(input$publish_message %||% "")
      shiny::removeModal()
      for (path in edited) {
        page <- read_page(journal, path_period(path))
        write_page(journal, page$period, mark_edited(journal, page$text), page$hash)
      }
      result <- shiny::withProgress(message = "Publishing\u2026", value = NULL, {
        if (length(files) && isTRUE(input$publish_graphs)) {
          shiny::setProgress(message = "Drawing the graphs\u2026")
          redrawn <- redraw_graphs(journal, files)
          # A graph that cannot be drawn does not stop the words from being published.
          for (problem in redrawn$problems) tell(paste0("Graphs not drawn. ", problem), "warning")
          files <- union(files, intersect(redrawn$files, publish_plan(journal)$files$path))
        }
        publish_journal(
          journal, files = files, message = if (nzchar(message)) message, api = api,
          progress = function(text) shiny::setProgress(message = paste0(text, "\u2026"))
        )
      })
      # Fetching may have changed the page that is open.
      if (!is_dirty()) show_page(state$period)
      changed()
      switch(result$status,
        published = tell_published(files),
        unchanged = tell("There was nothing to publish."),
        committed = tell(paste0("Committed on this computer, not published.\n", result$reason), "warning"),
        blocked = tell(paste0("Not published.\n", result$reason), "error")
      )
    }))
  }
}

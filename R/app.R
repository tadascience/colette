#' Work on a journal in the browser
#'
#' Opens a local application on the current day: what happened on GitHub, a short interview, a draft to edit, and publication. A month goes
#' through the same steps. Without AI, it starts the page from the activity, and everything else works.
#'
#' It only answers to this computer. It has no login, and whoever can open it can publish with your
#' credentials: do not host it.
#'
#' @param path A [journal()], or its path.
#' @param ai What [ai_provider()] returns, or `NULL` to work without AI. By default, what the journal's
#'   settings say. A model can also be chosen in the application.
#' @param api A function called like [gh::gh()].
#' @param ... Passed to [shiny::runApp()], for example `port` or `launch.browser`.
#' @export
run_app <- function(path = ".", ai = configured_ai(path), api = gh::gh, ...) {
  path <- journal(path)
  shiny::runApp(colette_app(path, ai, api), host = "127.0.0.1", ...)
}

# The application opens without AI rather than not at all.
configured_ai <- function(journal) {
  tryCatch(ai_provider(journal), error = function(e) {
    cli::cli_inform(c("!" = "Starting without AI.", i = error_text(e)))
    NULL
  })
}

colette_app <- function(path, ai = NULL, api = gh::gh) {
  journal <- journal(path)
  shiny::shinyApp(app_ui(journal), app_server(journal, ai, api), onStart = function() {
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

error_text <- function(e) cli::ansi_strip(rlang::cnd_message(e))

# `more` is shown under the text, such as a link, and leaves the time to click it.
tell <- function(text, type = "message", session = shiny::getDefaultReactiveDomain(), more = NULL) {
  shiny::showNotification(
    htmltools::div(style = "white-space: pre-wrap", text), action = more, type = type,
    duration = if (type == "message") if (is.null(more)) 6 else 30, session = session
  )
}

# `connect` makes a provider from the name of a model.
app_server <- function(journal, ai, api, connect = model_ai) {
  force(journal)
  force(api)
  force(connect)
  # Here and not in a session: it stays when the page is loaded again.
  ai <- shiny::reactiveVal(ai)
  function(input, output, session) {
    today <- function() format(journal_today(journal))
    state <- shiny::reactiveValues(
      period = NULL, day = today(), month = month_of(today()),
      step = "look",   # look, talk or write
      page = NULL,     # the page as it is in its file
      text = "",       # the text in the editor
      load = 0L,       # goes up each time the editor is given a new text
      files = 0L,      # goes up each time files change
      drafted = FALSE, # whether a draft was used in the text, since it was last saved
      draft = NULL,    # one that is shown next to the text
      interview = NULL,
      busy = "",       # what Colette is doing
      looking = NULL,  # the page whose activity is being collected, or about to be
      unseen = NULL    # why GitHub could not be read
    )
    changed <- function() state$files <- shiny::isolate(state$files) + 1L
    open_step <- function(step) {
      state$step <- step
      bslib::nav_select("step", step, session = session)
      # A page that has nothing yet starts with what is known.
      if (step == "write" && !nzchar(trimws(state$text)) && !state$page$exists) put_text(start_page(journal, state$period))
    }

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
      state$load <- state$load + 1L
    }
    # The browser sends every change at once, before any click that follows. A Shiny text input waits for a
    # pause in the typing: what was typed just before leaving a page would be lost.
    shiny::observeEvent(input$typed, {
      if (input$typed$load != state$load || identical(input$typed$text, state$text)) return()
      state$text <- input$typed$text
      remember()
    }, priority = 100)
    remember <- function() {
      period <- state$period
      before <- file.exists(unsaved_path(journal, period))
      if (identical(state$text, state$page$text)) forget_unsaved(journal, period)
      else keep_unsaved(journal, period, state$text, state$page$hash, state$drafted)
      if (before != file.exists(unsaved_path(journal, period))) unsaved_changed()
    }
    unsaved_count <- shiny::reactiveVal(0L)
    unsaved_changed <- function() unsaved_count(shiny::isolate(unsaved_count()) + 1L)
    is_dirty <- shiny::reactive(!identical(state$text, state$page$text))
    # A new text in the editor, not saved.
    put_text <- function(text, drafted = state$drafted) {
      page <- state$page
      force(drafted)
      show_page(state$period, text)
      state$page <- page
      state$drafted <- drafted
      remember()
    }

    go <- function(to) {
      p <- parse_period(to)
      if (p$first > journal_today(journal)) cli::cli_abort("{period_title(p$id)} has not come yet.")
      show_page(p$id)
      state$day <- day_in(p)
      state$month <- month_of(state$day)
      state$interview <- read_interview(journal, p$id)
      # Where this page was left.
      open_step(if (interview_stage(state$interview) != "open" && nzchar(trimws(state$text))) "write" else "look")
      look()
    }
    # The day to go to from a month: the last one looked at, or else its last entry.
    day_in <- function(p) {
      if (p$kind == "day") return(p$id)
      day <- as.Date(state$day)
      if (day >= p$first && day <= p$last) return(state$day)
      dates <- list_entries(journal)$date
      dates <- dates[dates >= p$first & dates <= p$last]
      format(if (length(dates)) max(dates) else p$first)
    }
    shiny::observeEvent(input$go, report(go(input$go)))
    shiny::observeEvent(input$month, report(state$month <- parse_period(input$month)$id))
    shiny::observeEvent(input$open_step, report(open_step(input$open_step)))
    shiny::observeEvent(input$start_writing, report(open_step("write")))

    output$calendar <- shiny::renderUI({
      state$files
      unsaved_count()
      unsaved <- sub("[.]json$", "", list.files(file.path(journal$data, "unsaved")))
      entries <- if (parse_period(state$period)$kind == "month") {
        months <- list.files(journal$root, pattern = "^index[.]q?md$", recursive = TRUE)
        sub("/", "-", dirname(months[grepl("^[0-9]{4}/[0-9]{2}$", dirname(months))]))
      } else {
        format(list_entries(journal)$date)
      }
      calendar_ui(state$month, state$period, entries, unsaved, today())
    })
    output$journal_name <- shiny::renderUI({
      state$files
      journal_name(journal)
    })
    output$page_header <- shiny::renderUI({
      htmltools::div(
        class = "d-flex gap-2 align-items-center",
        period_nav(state$period, state$day, today()),
        htmltools::h1(class = "colette-period mb-0", period_title(state$period))
      )
    })
    output$steps <- shiny::renderUI(step_nav(state$step))
    output$page_actions <- shiny::renderUI({
      state$files
      # Only what needs attention: a page that is saved says nothing.
      status <- if (nzchar(state$busy)) state$busy else if (is_dirty()) "Not saved"
      htmltools::div(
        class = "d-flex gap-2 align-items-center",
        htmltools::span(class = if (is_dirty()) "text-warning-emphasis" else "text-secondary", role = "status", status),
        if (is_dirty()) shiny::actionButton("revert", "Discard", class = "btn-sm btn-link"),
        if (state$step == "write" && !is.null(ai())) shiny::actionButton("ask_draft", "Suggest a draft", class = "btn-sm", disabled = nzchar(state$busy)),
        if (is_dirty()) shiny::actionButton("save", "Save", class = "btn-sm"),
        publish_button(pending(), class = if (state$step == "write") "btn-primary btn-sm" else "btn-sm")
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

    # TRUE when the text is in its file.
    save <- function() {
      tryCatch({
        page <- write_page(journal, state$period, state$text, state$page$hash)
        if (state$drafted) {
          keep_drafted(journal, page$period)
          # The ad that Colette chose goes with the draft: kept when the page is.
          take_pending_ad(journal, page$period)
        }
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
    shiny::observeEvent(input$save, if (save()) tell("Saved on this computer. It is not published yet."))
    discard <- function() {
      forget_unsaved(journal, state$period)
      unsaved_changed()
      show_page(state$period)
      if (!state$page$exists) open_step("look")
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
        if (state$page$exists) "The text goes back to what is in the file." else "The page has no file yet: all of its text goes.",
        " Your changes cannot be brought back.",
        footer = htmltools::tagList(
          shiny::modalButton("Keep them"), shiny::actionButton("revert_now", "Discard", class = "btn-danger")
        )
      ))
    })
    shiny::observeEvent(input$revert_now, {
      shiny::removeModal()
      discard()
    })

    # ---- what happened ----

    # Opening a page is enough for Colette to read what is missing from it. It waits a little, so that going through several days
    # reads the last one only, and so that the page is shown first: reading holds the application for some seconds.
    asked_visibility <- FALSE
    look <- function() {
      period <- state$period
      state$unseen <- NULL
      state$looking <- NULL
      if (asked_visibility && is.null(activity_gap(journal, period))) return(invisible())
      state$looking <- period
      later::later(function() {
        if (session$isClosed()) return()
        shiny::withReactiveDomain(session, shiny::isolate({
          if (!identical(state$looking, period)) return()
          tryCatch({
            # Once for each visit, even when nothing is to be collected: a journal that became public must not go unnoticed.
            if (!asked_visibility) journal_visibility(journal, api)
            asked_visibility <<- TRUE
            if (!is.null(activity_gap(journal, period))) {
              shiny::withProgress(message = "Reading GitHub\u2026", value = 0, {
                look_up(journal, period, api, function(done, text) shiny::setProgress(done, detail = text))
              })
            }
          },
          # Whatever happens, the page can be written without it.
          error = function(e) state$unseen <- error_text(e), finally = state$looking <- NULL)
          changed()
        }))
      }, 0.3)
      invisible()
    }
    shiny::observeEvent(input$look_again, look())
    output$notice <- shiny::renderUI({
      state$files
      if (!is.null(state$looking)) return(htmltools::p(class = "text-secondary", role = "status", "Colette is looking at what happened on GitHub\u2026"))
      if (!is.null(state$unseen)) return(notice_view(paste0("GitHub could not be read. You can go on without it.\n", state$unseen), "Try again"))
      # What was collected gets old while the application is open.
      shiny::invalidateLater(60000)
      gap <- activity_gap(journal, state$period)
      if (!is.null(gap)) notice_view(gap, "Look again")
    })
    graph <- shiny::reactive({
      state$files
      graph_view(journal, state$period)
    })
    output$look <- shiny::renderUI({
      state$files
      view <- if (parse_period(state$period)$kind == "day") day_view else month_view
      view(journal, state$period, graph())
    })
    # A month is reviewed from its days: without any, there is nothing to ask about, nor to write from.
    has_days <- shiny::reactive({
      state$files
      p <- parse_period(state$period)
      dates <- list_entries(journal)$date
      p$kind == "day" || any(dates >= p$first & dates <= p$last)
    })
    output$write_link <- shiny::renderUI({
      if (!has_days()) return()
      write_link(stage(), !is.null(ai()), nzchar(state$busy) || !is.null(state$looking), state$page$exists || is_dirty())
    })
    output$exposed <- shiny::renderUI({
      state$files
      if (is_exposed(journal)) exposed_view(journal)
    })
    shiny::observeEvent(input$accept_public, report({
      accept_public(journal, api)
      changed()
      look()
    }))

    # ---- the interview ----

    # Runs a request, then `done(reply)`. The application answers to other clicks while the model writes.
    think <- function(request, doing, done) {
      # Made before anything says that Colette is busy. When it fails, the journal may have been found public: the page says so.
      tryCatch(force(request), error = function(e) {
        changed()
        stop(e)
      })
      state$busy <- doing
      answer <- promises::then(run_request_async(ai(), request), function(reply) {
        state$busy <- ""
        done(reply)
      })
      promises::catch(answer, function(e) {
        state$busy <- ""
        tell(paste0(error_text(e), "\nWhat you said and wrote is kept."), "error", session)
      })
      invisible(NULL)
    }
    ready <- function() {
      need_ai(ai())
      if (nzchar(state$busy)) cli::cli_abort("Wait for Colette to finish.")
    }
    stage <- shiny::reactive(interview_stage(state$interview))
    # What the interview looks like: not the words of the answers, which are changed in their boxes. Drawn again for those, it would
    # take the keyboard from the box being typed in, and what was typed with it.
    # A reactiveVal, because it tells only of a value that is not the same.
    talk_shape <- shiny::reactiveVal()
    shiny::observe({
      interview <- state$interview
      talk_shape(list(interview$period, length(interview$turns), interview$finished, length(answers_of(interview)) > 0))
    })
    output$talk <- shiny::renderUI({
      if (!has_days()) return()
      talk_shape()
      interview <- shiny::isolate(state$interview)
      talk_view(interview, !is.null(ai()), state$busy, typed[[typing(interview)]] %||% "")
    })
    # What is being typed, so that it is found again after a look at another day.
    typed <- new.env()
    typing <- function(interview) paste(interview$period, length(interview$turns))
    shiny::observeEvent(input$answer, if (waiting_for_answer(state$interview)) typed[[typing(state$interview)]] <- input$answer)

    # The next question, or the draft when there is none left.
    go_on <- function(interview) {
      state$interview <- interview
      if (interview$finished) return(draft())
      think(question_request(journal, interview, api), "Colette is thinking\u2026", function(reply) {
        interview <- receive_question(journal, interview, reply)
        # The page may have changed meanwhile: the interview is in its file, and is found there.
        if (state$period != interview$period) return()
        state$interview <- interview
        if (interview$finished) draft()
      })
    }
    start <- function(again = FALSE) {
      ready()
      open_step("look")
      go_on(start_interview(journal, state$period, again))
    }
    shiny::observeEvent(input$interview_start, report(start(!is.null(state$interview))))
    shiny::observeEvent(input$interview_again, report(start(TRUE)))
    shiny::observeEvent(input$interview_more, report({
      ready()
      go_on(one_more_question(journal, state$interview))
    }))
    shiny::observeEvent(input$interview_continue, report({
      ready()
      go_on(state$interview)
    }))
    shiny::observeEvent(input$interview_answer, report({
      ready()
      if (!nzchar(trimws(input$answer %||% ""))) cli::cli_abort("The answer is empty. Skip the question if you prefer.")
      go_on(give_answer(journal, state$interview, input$answer))
    }))
    shiny::observeEvent(input$interview_skip, report({
      ready()
      go_on(give_answer(journal, state$interview))
    }))
    shiny::observeEvent(input$interview_end, report({
      ready()
      interview <- state$interview
      if (waiting_for_answer(interview)) interview <- give_answer(journal, interview, input$answer %||% "")
      go_on(end_interview(journal, interview))
    }))
    shiny::observeEvent(input$change_answer, report({
      # A reply on its way is added to the interview as it was when it left.
      if (nzchar(state$busy)) cli::cli_abort("Wait for Colette to finish, then change your answer.")
      state$interview <- change_answer(journal, state$interview, input$change_answer$turn, input$change_answer$text)
    }))

    # ---- drafts ----

    draft <- function() {
      period <- state$period
      current <- state$text
      base <- draft_base(journal, period, current)
      think(draft_request(journal, period, base, api), "Colette is writing\u2026", function(reply) {
        if (state$period != period) {
          return(tell(sprintf("The draft for %s is dropped: you moved to another page. Ask for it again there.", period_title(period)), "warning", session))
        }
        found <- c(receive_draft(journal, period, base, reply), list(from = current))
        # Straight into the editor when it replaces nothing. Otherwise the author compares, and decides.
        if (found$usable && identical(state$text, current) && !nzchar(narrative(journal, period, base))) {
          put_text(found$text, drafted = TRUE)
          keep_pending_ad(journal, period, found$ad)
          tell("This is a draft: make it yours. Nothing is saved yet.", session = session)
        } else {
          state$draft <- found
        }
        open_step("write")
      })
    }
    shiny::observeEvent(input$ask_draft, report({
      ready()
      draft()
    }))
    shiny::observeEvent(input$draft_again, report({
      ready()
      draft()
    }))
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
      keep_pending_ad(journal, state$period, draft$ad)
    }))

    # ---- the tour ----

    # Once to a person: done or closed, it is not offered again. *Tour* opens it again.
    if (!file.exists(toured_path())) trailer::start_tour("tour", session = session)
    shiny::observeEvent(input$tour_ended, {
      dir.create(dirname(toured_path()), recursive = TRUE, showWarnings = FALSE, mode = "0700")
      write_text(toured_path(), "")
    })

    # ---- setting AI up ----

    trying <- shiny::reactiveVal(FALSE)
    failure <- shiny::reactiveVal(NULL)
    output$ai_status <- shiny::renderUI({
      name <- ai()$name
      htmltools::span(
        class = "colette-ai",
        if (is.null(name)) "Without AI \u00b7 " else paste0("AI: ", name, " \u00b7 "),
        shiny::actionLink("setup_ai", if (is.null(name)) "Set up" else "Change")
      )
    })
    open_setup <- function() {
      failure(NULL)
      shiny::showModal(setup_ai_dialog(ai()$name))
    }
    shiny::observeEvent(input$setup_ai, open_setup())
    shiny::observeEvent(input$setup_ai_here, open_setup())
    shiny::observeEvent(input$ai_service, failure(NULL))
    output$ai_details <- shiny::renderUI({
      service <- shiny::req(input$ai_service)
      service_view(service, shiny::isolate(ai()$name), if (is_tool(service)) tool_status(service))
    })
    output$ai_result <- shiny::renderUI({
      if (trying()) return(htmltools::p(role = "status", "Connecting\u2026"))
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

    # Asked of Git when files change, not at each key typed.
    pending <- shiny::reactive({
      state$files
      pending_publication(tryCatch(publish_plan(journal), error = function(e) NULL))
    })
    shown <- NULL  # the pages that the dialog named: the click is for these
    shiny::observeEvent(input$publish, report({
      if (is_dirty() && !save()) return()
      plan <- publish_plan(journal)
      pages <- shown <<- unlist(lapply(plan$files$path[plan$files$publish], path_period))
      unmarked <- if (journal$config$editorial$status_line) Filter(function(period) {
        page <- read_page(journal, period)
        page$exists && !identical(page_status(page$text), "edited")
      }, pages)
      shiny::showModal(publish_dialog(journal, plan, unmarked))
    }))
    tell_published <- function(files) {
      periods <- unlist(lapply(files, path_period))
      pages <- Filter(Negate(is.null), lapply(stats::setNames(periods, periods), function(period) published_page(journal, period)))
      later <- any(vapply(pages, function(page) page$on == "website", logical(1)))
      tell(
        paste0(if (length(pages)) "Published." else "Published, without any entry: only other files had changed.", if (later) " The website follows in a few minutes."),
        more = if (length(pages)) lapply(utils::tail(names(pages), 5), function(period) htmltools::div(link_out(pages[[period]], period_title(period))))
      )
    }
    shiny::observeEvent(input$publish_now, report({
      shiny::removeModal()
      # Only what still applies: an input keeps its value after its dialog is gone.
      waiting <- unlist(lapply(publish_plan(journal)$files$path, path_period))
      if (length(setdiff(waiting, shown))) cli::cli_abort("Other pages changed in the meantime. Publish again, to see which.")
      for (period in intersect(input$publish_edited, waiting)) {
        page <- read_page(journal, period)
        if (page$exists) write_page(journal, period, mark_edited(journal, page$text), page$hash)
      }
      result <- shiny::withProgress(message = "Publishing\u2026", value = NULL, {
        publish_journal(journal, api = api, progress = function(text) shiny::setProgress(message = paste0(text, "\u2026")))
      })
      for (warning in result$warnings) tell(paste0("A graph was not drawn. ", warning), "warning")
      # Fetching may have changed the page that is open.
      if (!is_dirty()) show_page(state$period)
      changed()
      switch(result$status,
        published = tell_published(result$files),
        unchanged = tell("There was nothing to publish."),
        committed = tell(paste0("Committed on this computer, not published.\n", result$reason), "warning"),
        blocked = tell(paste0("Not published.\n", result$reason), "error")
      )
    }))

    shiny::isolate(go(today()))
  }
}

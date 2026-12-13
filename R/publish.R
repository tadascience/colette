#' What would be published
#'
#' @param journal A [journal()], or its path.
#' @return A list: `files`, a data frame of changed files that belong to the journal
#'   (`path`, `status`, and `publish`, whether [publish_journal()] includes it by default);
#'   `commits`, the subjects of local commits not pushed yet, `NA` when the remote branch is not known; and
#'   `problems`, what [check_page()] says about each changed page.
#' @export
publish_plan <- function(journal) {
  journal <- journal(journal)
  if (!is_git_repo(journal$root)) {
    cli::cli_abort(c("{.path {journal$root}} is not a Git repository.", i = "Run {.code git init} there first."))
  }
  config <- journal$config$publish
  files <- git_changes(journal$root)
  files$publish <- grepl("^[0-9]{4}/", files$path) &
    grepl("[.]q?md$|-activity[.]png$|/(github-events|github-events-by-repo)[.]csv$|/(activity|github-volume)[.]png$", files$path)
  # The graph of a day shows somebody's hours: only when its page does. A deleted one goes, so that it is no longer there.
  for (i in grep("/[0-9-]{10}-activity[.]png$", files$path)) {
    date <- substr(basename(files$path[i]), 1, 10)
    shown <- tryCatch(shows_day_graph(read_page(journal, date)$text, date), error = function(e) FALSE)
    files$publish[i] <- shown || grepl("D", files$status[i])
  }
  files <- files[order(!files$publish, files$path), ]
  rownames(files) <- NULL

  problems <- do.call(rbind, lapply(files$path[files$publish], function(path) {
    period <- path_period(path)
    file <- file.path(journal$root, path)
    if (is.null(period) || !file.exists(file)) return(NULL)
    found <- check_page(journal, period, read_text(file))
    if (nrow(found)) cbind(path = path, found)
  }))
  upstream <- paste0(config$remote, "/", config$branch)
  commits <- if (has_ref(journal$root, upstream) && has_ref(journal$root, "HEAD")) {
    git_lines(journal$root, "log", "--format=%h %s", paste0(upstream, "..HEAD"))
  } else {
    NA_character_
  }
  list(
    files = files, commits = commits,
    problems = problems %||% data.frame(path = character(), problem = character(), blocking = logical())
  )
}

# The period of a page from its path: the opposite of page_path().
path_period <- function(path) {
  day <- regmatches(path, regexec("^[0-9]{4}/[0-9]{2}/([0-9]{4}-[0-9]{2}-[0-9]{2})[.]q?md$", path))[[1]]
  if (length(day)) return(day[2])
  index <- regmatches(path, regexec("^([0-9]{4})(/([0-9]{2}|Q[1-4]))?/index[.]q?md$", path))[[1]]
  if (length(index)) return(if (nzchar(index[4])) paste0(index[2], "-", index[4]) else index[2])
  NULL
}

#' Publish a journal
#'
#' Commits changed files and pushes them to the journal's branch. There is no pull request: the
#' person who publishes has read what they publish, and Git keeps every version.
#'
#' The steps run in an order that cannot lose work:
#'
#' 1. Check the pages for what must never be published.
#' 2. Render the journal, if `publish.render` says so. If this fails, nothing is committed.
#' 3. Commit the named files, and only them.
#' 4. Fetch. If the branch moved, replay the local commits on top of it. A conflict is undone, and
#'    the commit stays as it was.
#' 5. Check everything that is about to leave, older local commits and messages included, for what must never
#'    be published.
#' 6. When `colette.yml` has a `visibility`, ask GitHub whether the repository is public or private. Nothing is pushed when
#'    it says otherwise, or does not say.
#' 7. Push, never by force. If this fails, publishing again retries it.
#'
#' @param journal A [journal()], or its path.
#' @param files Paths relative to the journal. By default, the changed pages, activity files and
#'   graphs: see [publish_plan()].
#' @param message The commit message.
#' @param agent An agent to credit as co-author, as `"Name <email>"`. By default, `editorial.co_author` in `colette.yml`,
#'   when a draft was used in the application for one of the pages.
#' @param api A function called like [gh::gh()].
#' @param progress A function called with a short text before each step.
#' @return A list, invisibly:
#'   - `status`: `"published"`; `"committed"`, safe in a local commit and not pushed; `"blocked"`, stopped
#'     before committing; or `"unchanged"`, when there was nothing to do.
#'   - `reason`: why it is not published, or `NULL`.
#'   - `commit`: the short hash of the last local commit, or `NULL`.
#' @export
publish_journal <- function(journal, files = NULL, message = NULL, agent = NULL, api = gh::gh,
                            progress = function(text) NULL) {
  journal <- journal(journal)
  root <- journal$root
  config <- journal$config$publish
  outcome <- function(status, reason = NULL) {
    commit <- if (status != "blocked" && has_ref(root, "HEAD")) git_lines(root, "rev-parse", "--short", "HEAD")
    invisible(list(status = status, reason = reason, commit = commit))
  }
  plan <- publish_plan(journal)
  if (git_busy(root)) {
    return(outcome("blocked", "A merge or a rebase is in progress in the journal. Finish it first."))
  }
  branch <- current_branch(root)
  if (!identical(branch, config$branch)) {
    on <- if (is.na(branch)) "no branch" else sprintf("the branch \u201c%s\u201d", branch)
    return(outcome("blocked", sprintf("The journal is on %s. It is published from \u201c%s\u201d.", on, config$branch)))
  }

  files <- files %||% plan$files$path[plan$files$publish]
  unknown <- setdiff(files, plan$files$path)
  if (length(unknown)) {
    cli::cli_abort("{.file {unknown}} {?is/are} not {?a changed file/changed files} of the journal.")
  }
  bad <- plan$problems[plan$problems$blocking & plan$problems$path %in% files, ]
  if (nrow(bad)) {
    return(outcome("blocked", paste0(bad$path, ": ", bad$problem, collapse = "\n")))
  }
  if (length(files)) {
    if (isTRUE(config$render)) {
      progress("Rendering with Quarto")
      failed <- tryCatch({
        unlink(dirname(render_journal(journal)), recursive = TRUE)
        NULL
      }, error = function(e) rlang::cnd_message(e))
      if (!is.null(failed)) return(outcome("blocked", failed))
    }
    progress("Committing")
    message <- message %||% default_message(files)
    periods <- unlist(lapply(files, path_period))
    if (is.null(agent) && any(was_drafted(journal, periods))) agent <- journal$config$editorial$co_author
    if (!is.null(agent)) message <- paste0(message, "\n\nCo-authored-by: ", agent)
    failed <- tryCatch({
      git(root, "add", "--", files)
      git(root, "commit", "--quiet", "-m", message, "--", files)
      NULL
    }, colette_git_error = function(e) rlang::cnd_message(e))
    if (!is.null(failed)) return(outcome("blocked", failed))
    forget_drafted(journal, periods)
  }

  if (!config$remote %in% git_lines(root, "remote")) {
    if (!length(files)) return(outcome("unchanged"))
    return(outcome("committed", sprintf("The journal has no remote called \u201c%s\u201d to push to.", config$remote)))
  }
  progress("Fetching")
  fetched <- git(root, "fetch", "--quiet", config$remote, error = FALSE)
  if (!fetched$ok) {
    return(outcome("committed", paste("Could not reach the remote repository.", trimws(fetched$stderr))))
  }
  upstream <- paste0(config$remote, "/", config$branch)
  if (has_ref(root, upstream)) {
    distance <- ahead_behind(root, upstream)
    if (distance[["ahead"]] == 0L && distance[["behind"]] == 0L) return(outcome("unchanged"))
    if (distance[["behind"]] > 0L) {
      progress("Adding the changes made elsewhere")
      rebased <- rebase_onto(root, upstream)
      if (!is.null(rebased)) return(outcome("committed", rebased))
      if (distance[["ahead"]] == 0L) return(outcome("unchanged"))
    }
  }
  leaving <- find_forbidden(journal, outgoing_text(root, upstream))
  if (length(leaving)) {
    return(outcome("committed", paste(
      "A local commit contains something that must not be published, so nothing was pushed.",
      paste(sub("^Line [0-9]+ matches", "It matches", leaving), collapse = " ")
    )))
  }
  elsewhere <- visibility_problem(journal, api)
  if (!is.null(elsewhere)) return(outcome("committed", paste(elsewhere, "Nothing was pushed.")))
  progress("Pushing")
  pushed <- git(root, "push", "--quiet", config$remote, paste0("HEAD:refs/heads/", config$branch), error = FALSE)
  if (!pushed$ok) {
    return(outcome("committed", paste("The push was refused. Publish again to retry.", trimws(pushed$stderr))))
  }
  outcome("published")
}

# Why the journal must not be pushed where it would go, or NULL.
visibility_problem <- function(journal, api) {
  wanted <- journal$config$visibility
  if (is.null(wanted)) return(NULL)
  for (repo in push_repos(journal$root, journal$config$publish$remote)) {
    if (is.na(repo)) {
      return(sprintf("The journal is declared %s, and its remote is not on GitHub: this cannot be checked.", wanted))
    }
    private <- tryCatch(is_private_repo(repo, api), error = function(e) NA)
    if (is.na(private)) {
      return(sprintf("The journal is declared %s, and GitHub does not say whether %s is.", wanted, repo))
    }
    found <- if (private) "private" else "public"
    if (found != wanted) return(sprintf("The journal is declared %s, and %s is %s on GitHub.", wanted, repo, found))
  }
  NULL
}

default_message <- function(files) {
  periods <- unlist(lapply(files, path_period))
  if (length(periods)) paste("Journal:", paste(periods, collapse = ", ")) else "Journal: update activity"
}

# NULL when it worked, or why not. Leaves the branch as it was when it did not.
rebase_onto <- function(root, upstream) {
  dirty <- git_lines(root, "status", "--porcelain", "--untracked-files=no")
  if (length(dirty)) {
    return(paste(
      "The branch has new commits on the remote, and other files of the journal have changes that are not committed.",
      "Publish or undo those changes first."
    ))
  }
  if (git(root, "rebase", "--quiet", upstream, error = FALSE)$ok) return(NULL)
  conflicts <- git_lines(root, "diff", "--name-only", "--diff-filter=U", error = FALSE)
  if (git_busy(root)) git(root, "rebase", "--abort")
  where <- if (length(conflicts)) paste0(" in ", paste(conflicts, collapse = ", ")) else ""
  paste0(
    "The same text was changed here and on the remote", where,
    ". Your version is safe in a local commit. Combine them with Git, then publish again."
  )
}

# The lines and messages that a push would make public.
outgoing_text <- function(root, upstream) {
  range <- if (has_ref(root, upstream)) paste0(upstream, "..HEAD") else "HEAD"
  # Commit by commit: a line added and then removed is still in the history.
  messages <- git_lines(root, "log", "--format=%B%n%an <%ae>", range)
  changes <- git_lines(root, "log", "--patch", "--unified=0", "--no-color", "--no-ext-diff", "--format=", range)
  paste(c(messages, changes[!startsWith(changes, "-")]), collapse = "\n")
}

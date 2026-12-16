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
  # The files that colette writes, and not a copy of one next to it.
  written <- "^[0-9]{4}/(([0-9]{2}/)?github-events[.]csv|github-events-by-repo[.]csv|[0-9]{2}/activity[.]png)$"
  day_graph <- "^([0-9]{4})/([0-9]{2})/\\1-\\2-[0-9]{2}[.]png$"
  files$publish <- grepl(written, files$path) | (journal$config$graphs$days & grepl(day_graph, files$path)) |
    !vapply(files$path, function(path) is.null(path_period(path)), logical(1)) |
    files$path %in% journal$config$ads$file
  files <- files[order(!files$publish, files$path), ]
  rownames(files) <- NULL

  problems <- do.call(rbind, lapply(files$path[files$publish], function(path) {
    period <- path_period(path)
    file <- file.path(journal$root, path)
    if (is.null(period) || !file.exists(file)) return(NULL)
    found <- check_page(journal, period, read_text(file))
    if (nrow(found)) cbind(path = path, found)
  }))
  upstream <- tracking_ref(config)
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
  month <- regmatches(path, regexec("^([0-9]{4})/([0-9]{2})/index[.]q?md$", path))[[1]]
  if (length(month)) paste0(month[2], "-", month[3])
}

#' Publish a journal
#'
#' Commits changed files and pushes them to the journal's branch. There is no pull request: the
#' person who publishes has read what they publish, and Git keeps every version.
#'
#' The steps run in an order that cannot lose work:
#'
#' 1. Check the pages for what must never be published.
#' 2. Draw the graphs of the months that changed, and of the days if `colette.yml` has `graphs: {days: true}`. One that cannot be drawn is reported, and does not stop the words.
#' 3. Commit the files, and only them.
#' 4. Fetch. If the branch moved, replay the local commits on top of it. A conflict is undone, and
#'    the commit stays as it was.
#' 5. Check everything that is about to leave, older local commits and messages included, for what must never
#'    be published.
#' 6. Ask GitHub whether the repository is public or private. Nothing is pushed when it does not say, when the journal is not on GitHub or is pushed to another repository than it
#'    is fetched from, or when it was private and is public now, until you say that this is what you want: see [journal_visibility()].
#' 7. Push, never by force. If this fails, publishing again retries it.
#'
#' @param journal A [journal()], or its path.
#' @param files Paths relative to the journal, published as they are. By default, the changed pages, activity files and
#'   graphs, after the graphs were drawn again: see [publish_plan()].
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
#'   - `files`: the paths that were committed, or once published, all those that were pushed, earlier commits included.
#'   - `warnings`: why a graph was not drawn.
#' @export
publish_journal <- function(journal, files = NULL, message = NULL, agent = NULL, api = gh::gh,
                            progress = function(text) NULL) {
  journal <- journal(journal)
  root <- journal$root
  config <- journal$config$publish
  outcome <- function(status, reason = NULL) {
    commit <- if (status != "blocked" && has_ref(root, "HEAD")) git_lines(root, "rev-parse", "--short", "HEAD")
    invisible(list(
      status = status, reason = reason, commit = commit, files = if (status != "blocked") files, warnings = warnings
    ))
  }
  warnings <- character()
  plan <- publish_plan(journal)
  if (git_busy(root)) {
    return(outcome("blocked", "A merge or a rebase is in progress in the journal. Finish it first."))
  }
  branch <- current_branch(root)
  if (!identical(branch, config$branch)) {
    on <- if (is.na(branch)) "no branch" else sprintf("the branch \u201c%s\u201d", branch)
    return(outcome("blocked", sprintf("The journal is on %s. It is published from \u201c%s\u201d.", on, config$branch)))
  }

  if (is.null(files)) {
    progress("Drawing the graphs")
    warnings <- redraw_graphs(journal, plan$files$path[plan$files$publish])$problems
    plan <- publish_plan(journal)
    files <- plan$files$path[plan$files$publish]
  }
  unknown <- setdiff(files, plan$files$path)
  if (length(unknown)) {
    cli::cli_abort("{.file {unknown}} {?is/are} not {?a changed file/changed files} of the journal.")
  }
  bad <- plan$problems[plan$problems$blocking & plan$problems$path %in% files, ]
  if (nrow(bad)) {
    return(outcome("blocked", paste0(bad$path, ": ", bad$problem, collapse = "\n")))
  }
  if (length(files)) {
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

  committed <- files
  if (!config$remote %in% git_lines(root, "remote")) {
    if (!length(files)) return(outcome("unchanged"))
    return(outcome("committed", sprintf("The journal has no remote called \u201c%s\u201d to push to.", config$remote)))
  }
  progress("Fetching")
  upstream <- tracking_ref(config)
  fetched <- fetch_branch(root, config)
  if (!is.null(fetched)) return(outcome("committed", paste("Could not reach the remote repository.", fetched)))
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
  # What is checked is what is pushed, on top of what was there: the branch may move on either side meanwhile.
  base <- commit_of(root, upstream)
  tip <- commit_of(root, "HEAD")
  leaving <- find_forbidden(journal, outgoing_text(root, base, tip))
  if (length(leaving)) {
    return(outcome("committed", paste(
      "A local commit contains something that must not be published, so nothing was pushed.",
      paste(sub("^Line [0-9]+ matches", "It matches", leaving), collapse = " ")
    )))
  }
  elsewhere <- visibility_problem(journal, api)
  if (!is.null(elsewhere)) return(outcome("committed", paste(elsewhere, "Nothing was pushed.")))
  files <- outgoing_files(root, base, tip)
  progress("Pushing")
  # The lease refuses when the branch is not at `base` any more, or exists when it did not. It would also allow a push that is not a
  # fast-forward, hence the first check.
  if (!is.null(base) && !git(root, "merge-base", "--is-ancestor", base, tip, error = FALSE)$ok) {
    files <- committed
    return(outcome("committed", "The journal changed while it was being published. Publish again."))
  }
  there <- paste0("refs/heads/", config$branch)
  pushed <- git(
    # Only the branch: the message of a tag was not checked.
    root, "push", "--quiet", "--no-follow-tags", sprintf("--force-with-lease=%s:%s", there, base %||% ""), config$remote, paste0(tip, ":", there),
    error = FALSE
  )
  if (!pushed$ok) {
    files <- committed
    return(outcome("committed", paste("The push was refused. Publish again to retry.", trimws(pushed$stderr))))
  }
  outcome("published")
}

# Why the journal must not be pushed, or NULL.
visibility_problem <- function(journal, api) {
  found <- tryCatch(journal_visibility(journal, api), colette_visibility = function(e) e)
  if (inherits(found, "condition")) return(conditionMessage(found))
  if (length(unique(tolower(journal_repos(journal)))) > 1L) {
    # What one of them has, another may not: the commits checked above are those that the first one misses.
    return("The journal\u2019s remote is fetched from one repository and pushed to another. colette publishes to one only.")
  }
  if (is.na(found)) return("The journal\u2019s remote is not on GitHub: it is not known who can read it.")
  if (is_exposed(journal)) return(paste(exposure_warning(journal), "To publish it as a public journal, say so in the application or with accept_public()."))
  NULL
}

default_message <- function(files) {
  periods <- unlist(lapply(files, path_period))
  if (length(periods)) paste("Journal:", paste(periods, collapse = ", ")) else "Journal: update activity"
}

# Makes `remote/branch` what it is there now. NULL when it worked, or why not. A plain fetch keeps a branch that was deleted there, perhaps to
# take something out of its history: the commits that a push would bring back must be checked like new ones.
fetch_branch <- function(root, config) {
  remote <- config$remote
  branch <- config$branch
  there <- git(root, "ls-remote", "--exit-code", remote, paste0("refs/heads/", branch), error = FALSE)
  tracking <- tracking_ref(config)
  if (identical(there$status, 2L)) {
    if (has_ref(root, tracking)) git(root, "update-ref", "-d", tracking)
    return(NULL)
  }
  if (!there$ok) return(trimws(there$stderr))
  fetched <- git(root, "fetch", "--quiet", remote, sprintf("+refs/heads/%s:%s", branch, tracking), error = FALSE)
  if (!fetched$ok) trimws(fetched$stderr)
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

# The files that a push would change, relative to the journal.
outgoing_files <- function(root, base, tip) {
  quiet <- c("-c", "core.quotepath=off")
  if (!is.null(base)) git_lines(root, quiet, "diff", "--name-only", "--relative", base, tip)
  else git_lines(root, quiet, "ls-tree", "-r", "--name-only", tip, ".")
}

# The lines and messages that a push would make public.
outgoing_text <- function(root, base, tip) {
  range <- if (is.null(base)) tip else paste0(base, "..", tip)
  # Commit by commit: a line added and then removed is still in the history.
  messages <- git_lines(root, "log", "--format=%B%n%an <%ae>", range)
  # With -c, a merge shows what it has that none of its parents had, such as the way a conflict was resolved.
  changes <- git_lines(root, "log", "--patch", "-c", "--unified=0", "--no-color", "--no-ext-diff", "--no-textconv", "--format=", range)
  paste(c(messages, added_lines(changes)), collapse = "\n")
}

# The lines that a patch adds, as they are in their file, and the names of the files. In a hunk, each line starts with one character per parent of the
# commit, as many as the header of the hunk has @ but one.
added_lines <- function(patch) {
  if (!length(patch)) return(character())
  header <- startsWith(patch, "diff ")
  hunk <- grepl("^@@+ -", patch)
  parents <- ifelse(hunk, nchar(sub("^(@+).*$", "\\1", patch)) - 1L, 0L)
  parents <- c(0L, parents[header | hunk])[cumsum(header | hunk) + 1L]
  inside <- parents > 0L & !hunk
  added <- inside & !grepl("-", substr(patch, 1L, parents), fixed = TRUE)
  patch[inside] <- substring(patch, parents + 1L)[inside]
  patch[!inside] <- sub("^[+]{3} b/", "", patch[!inside])
  patch[added | (!inside & !hunk & !startsWith(patch, "---"))]
}

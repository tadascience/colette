# Whether the journal is public is decided on GitHub, not in a setting. It is asked each time it matters: before the activity is
# collected and before each push.
#
# What GitHub said last is kept in the private data, to notice a journal that was private and is not any more:
# - "private", "public";
# - "exposed": it was private, GitHub says that it is public, and the author has not said that this is what they want.

# owner/repo of every place that the journal comes from or goes to. NA for one that is not on github.com.
journal_repos <- function(journal) {
  if (!is_git_repo(journal$root)) return(character())
  remote <- journal$config$publish$remote
  if (!remote %in% git_lines(journal$root, "remote")) return(character())
  unique(c(github_remote(journal$root, remote) %||% NA_character_, push_repos(journal$root, remote)))
}

#' Whether a journal is public or private
#'
#' Asks GitHub about the repository of the journal. There is no setting for it: you decide on GitHub, and colette follows.
#'
#' - The activity of a public journal comes from public repositories only. A private one may read private repositories too, see
#'   [collect_activity()].
#' - Nothing is pushed when GitHub does not say, see [publish_journal()].
#'
#' @section When a private journal becomes public:
#' GitHub shows the whole history of a repository, not only its last version, and it does so as soon as you change its
#' visibility there. colette cannot prevent it, nor undo it. What it does is notice: the activity that it had collected is
#' forgotten, since it may name private repositories. Nothing more is pushed, and nothing of the journal is given to a model, until you have looked at the
#' journal and called `accept_public()`. The pages, the activity files with their counts per repository and the history are left as they are, for you to check. To tell the
#' work in public, starting another journal is safer.
#'
#' It can only notice what it saw: on a computer where the journal was never opened while it was private, it says nothing.
#'
#' @param journal A [journal()], or its path.
#' @param api A function called like [gh::gh()].
#' @return `journal_visibility()` returns `"public"` or `"private"`, or `NA` when the journal has no repository on GitHub. It is an error of
#'   class `colette_visibility` when GitHub does not say. When the journal is in several repositories, it is public as soon
#'   as one of them is. `accept_public()` returns the journal, invisibly.
#' @export
journal_visibility <- function(journal, api = gh::gh) {
  journal <- journal(journal)
  repos <- journal_repos(journal)
  if (!length(repos) || anyNA(repos)) return(NA_character_)
  private <- vapply(repos, function(repo) {
    tryCatch(is_private_repo(repo, api), error = function(e) cli::cli_abort(
      "GitHub does not say whether {.val {repo}}, the journal's repository, is public or private.",
      class = "colette_visibility", parent = e, call = NULL
    ))
  }, logical(1))
  found <- if (all(private)) "private" else "public"
  remember_visibility(journal, found)
  found
}

#' @rdname journal_visibility
#' @export
accept_public <- function(journal, api = gh::gh) {
  journal <- journal(journal)
  if (identical(journal_visibility(journal, api), "public")) write_text(visibility_path(journal), "public")
  invisible(journal)
}

visibility_path <- function(journal) data_file(journal, "visibility")

# What GitHub said last, or NULL. For labels, and to notice a change: what may be read or pushed is asked again.
known_visibility <- function(journal) {
  path <- visibility_path(journal)
  if (file.exists(path)) trimws(read_text(path)) else if (isTRUE(journal$config$was_private)) "private"
}

is_private <- function(journal) identical(known_visibility(journal), "private")
is_exposed <- function(journal) identical(known_visibility(journal), "exposed")

# Without a repository on GitHub, a journal is treated as public, whatever it was before.
reads_private <- function(journal) {
  if (!is_private(journal)) return(FALSE)
  repos <- journal_repos(journal)
  length(repos) > 0L && !anyNA(repos)
}

# The pages and the counts of a journal that was private may name private repositories. A model gets nothing of them until the author has
# looked, or GitHub says again that the journal is private. Asked each time: it may have changed while the application is open, and a new
# checkout knows nothing yet.
check_reviewed <- function(journal, api) {
  journal_visibility(journal, api)
  if (is_exposed(journal)) cli::cli_abort(c(
    "This journal was private, and is public now: Colette reads nothing of it until you have checked it.",
    i = "Then say so in the application, or with {.fn accept_public}."
  ))
  if (is_private(journal) && !reads_private(journal)) cli::cli_abort(c(
    "This journal was private, and has no repository on GitHub any more: Colette reads nothing of it.",
    i = "Give it a private repository on GitHub again."
  ))
}

remember_visibility <- function(journal, found) {
  before <- known_visibility(journal)
  if (found == "public" && isTRUE(before %in% c("private", "exposed"))) {
    # Collected when private repositories could be read. It can be collected again.
    # "activity" is where earlier versions kept it.
    unlink(file.path(journal$data, c("activity-private", "activity")), recursive = TRUE)
    found <- "exposed"
  }
  if (!identical(found, before) || !file.exists(visibility_path(journal))) write_text(visibility_path(journal), found)
}

exposure_warning <- function(journal) {
  paste(
    "GitHub says that this journal is public, and it was private before. Anybody can read its whole history there, whatever colette does.",
    "Its pages, activity files and earlier versions may name private repositories or tell what was said for yourself.",
    "Once you accept, they are used like any other: for graphs, for reviews of the month and by Colette.",
    "Look at them, and make the repository private again on GitHub if that is not what you want."
  )
}

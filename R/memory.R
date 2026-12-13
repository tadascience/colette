# The editorial memory: interview records. It is private, in a directory of its own named by
# `memory.path` in the private configuration, or in the private data directory.
#
# - `interviews/DATE-KIND.md`: the record.
# - `interviews/DATE-KIND.public.json`: the answers that the journal may quote, without their questions. In a private
#   journal, those for the team too. The only part
#   that may reach the journal. Edit it to withdraw a passage.
#
# A private journal keeps its records in a directory of its name, under the same one: several may share a memory. A public journal may name the same
# memory, and must not find there what was said for the private one, not even an answer marked public.

memory_path <- function(journal) {
  path <- journal$private$memory$path
  if (is.null(path)) return(file.path(journal$data, "memory"))
  if (is_private(journal)) file.path(path, basename(journal$root)) else path
}

previous_records <- function(journal, before, n = 3L) {
  files <- list.files(file.path(memory_path(journal), "interviews"), "^[0-9]{4}-[0-9]{2}-[0-9]{2}-.*[.]md$", full.names = TRUE)
  files <- sort(files[substr(basename(files), 1, 10) < format(as.Date(before))])
  files <- utils::tail(files, n)
  stats::setNames(vapply(files, read_text, ""), basename(files))
}

#' The passages of a day's interviews that the journal may quote
#'
#' The answers only: a question may repeat something said in private.
#'
#' @param journal A [journal()], or its path.
#' @param date The day.
#' @return A data frame with a row per passage, from an answer marked public, or team in a private journal: `answer`, and `said`, the day it was given (`NA` in older records).
#' @export
public_passages <- function(journal, date) {
  journal <- journal(journal)
  files <- list.files(
    file.path(memory_path(journal), "interviews"),
    paste0("^", format(as.Date(date)), "-.*[.]public[.]json$"), full.names = TRUE
  )
  passages <- lapply(sort(files), function(file) {
    found <- jsonlite::fromJSON(read_text(file))
    # Files written before may hold the questions too: they are left out.
    if (!length(found)) return(NULL)
    data.frame(answer = found$answer, said = found$said %||% NA_character_)
  })
  do.call(rbind, c(list(data.frame(answer = character(), said = character())), passages))
}

# The public passages of several days, with their date.
passages_between <- function(journal, from, to) {
  files <- list.files(file.path(memory_path(journal), "interviews"), "^[0-9]{4}-[0-9]{2}-[0-9]{2}-.*[.]public[.]json$")
  days <- sort(unique(substr(files, 1, 10)))
  days <- days[days >= format(from) & days <= format(to)]
  found <- lapply(days, function(day) {
    passages <- public_passages(journal, day)
    cbind(date = rep(day, nrow(passages)), passages)
  })
  do.call(rbind, c(list(data.frame(date = character(), answer = character(), said = character())), found))
}

# The passages as a model is given them. One said after the period is marked, so that it is not told as known then.
passages_markdown <- function(passages, last) {
  if (!nrow(passages)) return("(none)")
  when <- ifelse(is.na(passages$said), ", said on a day that was not kept", paste0(", said on ", passages$said))
  after <- !is.na(passages$said) & passages$said > format(last)
  paste0("About ", passages$date, when, ifelse(after, " (afterwards, looking back)", ""), ":\n", passages$answer, collapse = "\n\n")
}

# Commits the files, when `memory.commit` says so, and pushes them, when `memory.push` does and GitHub
# confirms that the repository is private. Returns what happened, as text.
keep_memory <- function(journal, files, message, api = gh::gh) {
  root <- memory_path(journal)
  settings <- journal$private$memory
  if (!isTRUE(settings$commit)) return("Saved. Not committed.")
  if (!is_git_repo(root)) return("Saved. Not committed: the memory is not a Git repository.")
  git(root, "add", "--", files)
  git(root, "commit", "--quiet", "-m", message, "--", files)
  if (!isTRUE(settings$push)) return("Saved and committed.")
  repo <- github_remote(root)
  private <- !is.null(repo) && tryCatch(is_private_repo(repo, api), error = function(e) FALSE)
  if (!private) {
    return("Saved and committed. Not pushed: GitHub does not confirm that the memory\u2019s repository is private.")
  }
  pushed <- git(root, "push", "--quiet", "origin", "HEAD", error = FALSE)
  if (pushed$ok) "Saved, committed and pushed." else "Saved and committed. The push failed."
}

# Git, through the `git` command: the user's own credentials, signing and hooks apply.

git <- function(root, ..., error = TRUE, timeout = 120) {
  args <- c(...)
  if (!nzchar(Sys.which("git"))) {
    cli::cli_abort("The {.code git} command is not installed, or not on the PATH.")
  }
  result <- processx::run(
    "git", args, wd = root, error_on_status = FALSE, timeout = timeout,
    # Nobody is there to type a password or to edit a message: fail instead of waiting.
    env = c("current", GIT_TERMINAL_PROMPT = "0", GIT_EDITOR = "true", LC_ALL = "C.UTF-8", LANGUAGE = "en")
  )
  result$ok <- !result$timeout && identical(result$status, 0L)
  if (error && !result$ok) {
    details <- trimws(if (result$timeout) "It took too long." else paste0(result$stderr, result$stdout))
    cli::cli_abort(
      c("{.code git {args[1]}} failed.", x = "{details}"),
      class = "colette_git_error"
    )
  }
  result
}

git_lines <- function(root, ..., error = TRUE) {
  out <- git(root, ..., error = error)$stdout
  lines <- strsplit(out, "\n")[[1]]
  lines[nzchar(lines)]
}

is_git_repo <- function(root) git(root, "rev-parse", "--git-dir", error = FALSE)$ok

has_ref <- function(root, ref) git(root, "rev-parse", "--verify", "--quiet", ref, error = FALSE)$ok

# The commit that a ref names now, or NULL.
commit_of <- function(root, ref) {
  found <- git(root, "rev-parse", "--verify", "--quiet", paste0(ref, "^{commit}"), error = FALSE)
  if (found$ok) trimws(found$stdout)
}

# In full: a local branch could be called origin/main too.
tracking_ref <- function(config) paste0("refs/remotes/", config$remote, "/", config$branch)

current_branch <- function(root) {
  branch <- git_lines(root, "symbolic-ref", "--short", "--quiet", "HEAD", error = FALSE)
  if (length(branch)) branch else NA_character_
}

git_busy <- function(root) {
  dir <- git_lines(root, "rev-parse", "--absolute-git-dir")
  any(file.exists(file.path(dir, c("rebase-merge", "rebase-apply", "MERGE_HEAD", "CHERRY_PICK_HEAD"))))
}

# Files changed or new, relative to `root`. NUL-separated, so that any name is read correctly. processx cannot
# return NUL in a string, hence the file.
git_changes <- function(root) {
  out <- tempfile()
  on.exit(unlink(out))
  processx::run(
    "git", c("status", "--porcelain=v1", "-z", "--no-renames", "--untracked-files=all", "--", "."),
    wd = root, stdout = out
  )
  raw <- readBin(out, "raw", file.size(out))
  if (!length(raw)) return(data.frame(status = character(), path = character()))
  ends <- which(raw == as.raw(0))
  starts <- c(1L, ends[-length(ends)] + 1L)
  entries <- mapply(function(a, b) rawToChar(raw[a:(b - 1L)]), starts, ends)
  Encoding(entries) <- "UTF-8"
  # Paths are relative to the top of the repository, which may be above the journal.
  prefix <- git_lines(root, "rev-parse", "--show-prefix")
  paths <- substring(entries, 4)
  if (length(prefix)) paths <- substring(paths, nchar(prefix) + 1L)
  data.frame(status = substr(entries, 1, 2), path = paths)
}

ahead_behind <- function(root, upstream) {
  counts <- git_lines(root, "rev-list", "--left-right", "--count", paste0("HEAD...", upstream))
  stats::setNames(as.integer(strsplit(counts, "\\s+")[[1]]), c("ahead", "behind"))
}

# owner/repo of a remote on github.com, or NULL.
github_remote <- function(root, remote = "origin") {
  url <- git_lines(root, "remote", "get-url", remote, error = FALSE)
  if (length(url)) github_repo(url[1])
}

# owner/repo of each place that a push goes to, which may not be where a fetch comes from. NA for one that is not on github.com.
push_repos <- function(root, remote = "origin") {
  urls <- git_lines(root, "remote", "get-url", "--push", "--all", remote, error = FALSE)
  vapply(urls, function(url) github_repo(url) %||% NA_character_, "", USE.NAMES = FALSE)
}

github_repo <- function(url) {
  found <- regmatches(url, regexec("^(?:https://(?:[^/@]+@)?|ssh://git@|git@)github[.]com[:/]([^/]+/[^/]+?)(?:[.]git)?/?$", url, perl = TRUE))[[1]]
  if (length(found)) found[2]
}

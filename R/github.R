# Reading GitHub. Nothing in this file writes to it.
#
# `api` is `gh::gh()`, or a function with the same arguments in tests. Credentials are
# the user's own, as gh finds them.

# Journals and their activity are on github.com, also for somebody whose GITHUB_API_URL names another server: there, the same owner/name may be
# another repository.
on_github <- function(api, ...) api(..., .api_url = "https://api.github.com")

# Search results come 100 at a time, and never more than 1000.
search_github <- function(what, query, api) {
  found <- list()
  page <- 1L
  repeat {
    reply <- on_github(api, paste0("GET /search/", what), q = query, per_page = 100L, page = page)
    if (isTRUE(reply$incomplete_results)) {
      cli::cli_abort("GitHub returned incomplete results for {.val {query}}. Try again in a minute.")
    }
    if (reply$total_count > 1000L) {
      cli::cli_abort(c(
        "GitHub has {reply$total_count} results for {.val {query}}, and gives 1000 at most.",
        i = "Collect a shorter period."
      ))
    }
    found <- c(found, reply$items)
    if (!length(reply$items) || length(found) >= reply$total_count) {
      return(found)
    }
    page <- page + 1L
  }
}

parse_github_time <- function(text) {
  as.POSIXct(sub("(Z|[.][0-9]+Z)$", "", text), tz = "UTC", format = "%Y-%m-%dT%H:%M:%S")
}

# Commit dates carry the offset of the machine they were made on: 2026-12-11T09:30:00.000+01:00
parse_commit_time <- function(text) {
  text <- sub("Z$", "+00:00", sub("[.][0-9]+", "", text))
  as.POSIXct(sub(":([0-9]{2})$", "\\1", text), tz = "UTC", format = "%Y-%m-%dT%H:%M:%S%z")
}

# The first and last second of local calendar days, with their offset, as GitHub's search accepts.
search_range <- function(from, to, timezone) {
  at <- function(text) {
    offset <- format(as.POSIXct(text, tz = timezone), "%z")
    paste0(sub(" ", "T", text), substr(offset, 1, 3), ":", substr(offset, 4, 5))
  }
  paste0(at(paste(from, "00:00:00")), "..", at(paste(to, "23:59:59")))
}

# Who last closed an issue. NA when GitHub does not say.
closed_by <- function(repo, number, api) {
  events <- on_github(api, paste0("GET /repos/", repo, "/issues/", number, "/events"), per_page = 100L, .limit = Inf)
  closed <- Filter(function(e) identical(e$event, "closed"), events)
  if (!length(closed)) NA_character_ else closed[[length(closed)]]$actor$login %||% NA_character_
}

# TRUE or FALSE as GitHub says, and an error when it does not: callers fail closed.
is_private_repo <- function(repo, api = gh::gh) {
  # gh keeps answers for a minute. This one must be what GitHub says now.
  old <- options(gh_cache = FALSE)
  on.exit(options(old))
  private <- on_github(api, paste0("GET /repos/", repo))$private
  if (!rlang::is_bool(private)) {
    cli::cli_abort("GitHub does not say whether {.val {repo}} is private.")
  }
  private
}

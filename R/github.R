# Reading GitHub. Nothing in this file writes to it.
#
# `api` is `gh::gh()`, or a function with the same arguments in tests. Credentials are
# the user's own, as gh finds them.

# Journals and their activity are on github.com, also for somebody whose GITHUB_API_URL names another server: there, the same owner/name may be
# another repository.
on_github <- function(api, ...) {
  # GitHub says that asking again while it limits a client makes the limit last longer: until the time it gave, it is not asked.
  if (!is.null(github_pause$until) && Sys.time() < github_pause$until) github_pause_abort()
  tryCatch(
    api(..., .api_url = "https://api.github.com"),
    error = function(e) {
      wait <- github_wait(e)
      if (is.null(wait)) stop(e)
      github_pause$until <- Sys.time() + wait
      github_pause_abort()
    }
  )
}

github_pause <- new.env()

# Seconds to wait when GitHub refuses because it was asked too much, or NULL for any other error. gh already waits for the hourly limit
# when that is short; the secondary limit, for many requests in a short time, comes back here. Without a time from GitHub, its
# documentation says to wait at least a minute.
github_wait <- function(e) {
  status <- c(http_error_403 = 403L, http_error_429 = 429L)[intersect(class(e), c("http_error_403", "http_error_429"))]
  if (!length(status)) return(NULL)
  heads <- e$response_headers
  header <- function(name) {
    value <- heads[[name]]
    if (length(value)) suppressWarnings(as.numeric(value[[1]])) else NA_real_
  }
  after <- header("retry-after")
  if (!is.na(after)) return(max(after, 1))
  if (identical(as.character(heads[["x-ratelimit-remaining"]]), "0")) {
    reset <- header("x-ratelimit-reset")
    if (!is.na(reset)) return(max(reset - unclass(Sys.time()), 1))
  }
  if (status == 429L || grepl("rate limit", conditionMessage(e), ignore.case = TRUE)) 60 else NULL
}

# The time, and not GitHub's paragraph about its terms of service: that is all the author can act on.
github_pause_abort <- function() {
  cli::cli_abort(c(
    "GitHub was asked too much in a short time, and asks to wait.",
    i = "Try again after {format(github_pause$until, '%H:%M')}."
  ), class = "colette_github_pause", call = NULL)
}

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

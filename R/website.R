#' Make a website of a public journal
#'
#' Adds to a journal what it needs to be a website on GitHub Pages: a first page with the latest entry, the
#' graph of the month and the overviews, a calendar and a sidebar to go from day to day, a search, and an RSS feed. The entries stay as they are.
#'
#' GitHub makes the website with Quarto each time the journal is published. It needs neither R nor colette. The files are
#' written once and are yours to change: those that exist are left as they are.
#'
#' Nothing is sent anywhere. Publish the files, and choose *GitHub Actions* as the source in the settings of the
#' repository, under *Pages*. `quarto preview`, in the journal's directory, shows the website on your computer,
#' with Quarto 1.11 or later.
#'
#' An entry in Quarto's format (`.qmd`) that has code to run needs what runs it: add R to
#' `.github/workflows/website.yml`, or `engine: markdown` to the front matter of the entry to show the code only.
#'
#' Only a journal with `visibility: public` in its `colette.yml` can have a website: GitHub Pages can be read by
#' anybody, even those of a private repository.
#'
#' @param journal A [journal()], or its path.
#' @param url Where the website will be. By default, where GitHub puts it: `https://<owner>.github.io/<repository>`.
#'   Give it when the owner's GitHub Pages have a domain of their own.
#' @return The paths of the files that were written or changed, relative to the journal, invisibly. [publish_journal()]
#'   accepts them as `files`.
#' @examples
#' \dontrun{
#' files <- add_website("~/journal")
#' publish_journal("~/journal", files, message = "Make a website of the journal")
#' }
#' @export
add_website <- function(journal, url = NULL) {
  journal <- journal(journal)
  if (!identical(journal$config$visibility, "public")) {
    cli::cli_abort(c(
      "Only a public journal can have a website.",
      i = if (is.null(journal$config$visibility)) "If this one is public, say so in {.file colette.yml}: {.code visibility: public}."
    ))
  }
  if (is.null(journal$repo)) {
    cli::cli_abort(c(
      "The journal is not on GitHub yet: it has no remote called {.val {journal$config$publish$remote}} there.",
      i = "Create a repository and add it first."
    ))
  }
  url <- sub("/+$", "", url %||% pages_url(journal$repo))
  if (!rlang::is_string(url) || !grepl("^https?://[^/\\s]+", url, perl = TRUE)) {
    cli::cli_abort("{.arg url} must be an address, such as {.val https://example.org/journal}.")
  }

  branch <- journal$config$publish$branch
  # A JSON string is a YAML string too, whatever it contains.
  values <- lapply(
    list(title = journal$config$title, repo = paste0("https://github.com/", journal$repo), branch = branch, open = journal$config$entries$open_heading),
    function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE))
  )
  values$url <- url
  values$branch_expression <- paste0("'", branch, "'")

  templates <- c(
    "_quarto.yml" = "_quarto.yml", "index.qmd" = "index.qmd",
    "title.lua" = "_website/title.lua", "pages.lua" = "_website/pages.lua",
    "calendar.lua" = "_website/calendar.lua", "feed.lua" = "_website/feed.lua",
    "style.css" = "_website/style.css", "website.yml" = ".github/workflows/website.yml"
  )
  written <- character()
  for (template in names(templates)) {
    target <- templates[[template]]
    if (file.exists(file.path(journal$root, target))) {
      cli::cli_inform("{.file {target}} exists already. It is left as it is.")
      next
    }
    text <- read_text(system.file("templates", "website", template, package = "colette"))
    for (field in names(values)) text <- gsub(paste0("{{", field, "}}"), values[[field]], text, fixed = TRUE)
    write_text(file.path(journal$root, target), text)
    written <- c(written, target)
  }
  if (ignore_website(journal$root)) written <- c(written, ".gitignore")
  invisible(written)
}

# Where GitHub puts the website of a repository. The one called owner.github.io is at the top.
pages_url <- function(repo) {
  owner <- tolower(dirname(repo))
  host <- paste0(owner, ".github.io")
  paste0("https://", host, if (tolower(basename(repo)) != host) paste0("/", basename(repo)))
}

# What Quarto makes is not part of the journal. TRUE when the file changed.
ignore_website <- function(root) {
  file <- file.path(root, ".gitignore")
  text <- if (file.exists(file)) read_text(file) else ""
  missing <- setdiff(c("/.quarto/", "/_site/", "/_website/sidebar.yml", "/_website/front.md", "/_website/pages.txt"), strsplit(text, "\n")[[1]])
  if (!length(missing)) return(FALSE)
  if (nzchar(text) && !endsWith(text, "\n")) text <- paste0(text, "\n")
  write_text(file, paste0(text, paste0(missing, "\n", collapse = "")))
  TRUE
}

# ---- where a journal is read ----

website_settings <- function(journal) {
  file <- file.path(journal$root, "_quarto.yml")
  if (!identical(journal$config$visibility, "public") || !file.exists(file)) return(NULL)
  # Somebody may be editing it: a link is not worth an error.
  settings <- tryCatch(yaml::read_yaml(file), error = function(e) NULL)
  url <- if (is.list(settings) && is.list(settings$website)) settings$website$`site-url`
  if (!rlang::is_string(url) || !grepl("^https?://", url)) return(NULL)
  render <- if (is.list(settings$project)) as.character(unlist(settings$project$render))
  list(url = sub("/+$", "", url), without = sub("^!", "", grep("^!", render, value = TRUE)))
}

# The first page of a journal, as `url` and `on`, what it is: its website, or else its repository. NULL when it is only on this computer.
journal_home <- function(journal) {
  site <- website_settings(journal)
  if (!is.null(site)) return(list(url = site$url, on = "website"))
  if (!is.null(journal$repo)) list(url = paste0("https://github.com/", journal$repo), on = "GitHub")
}

# glob2rx() takes a bracket for itself, and Quarto reads "0[1-9]" as one of these.
glob_pattern <- function(glob) gsub("\\[", "[", utils::glob2rx(gsub("**", "*", glob, fixed = TRUE)), fixed = TRUE)

# The page of a period where it can be read, or NULL when it was not published. Read from what was last pushed or fetched: nothing is
# asked of GitHub. A page that the website leaves out is in the repository.
published_page <- function(journal, period) {
  if (is.null(journal$repo)) return(NULL)
  path <- page_path(journal, period)
  publish <- journal$config$publish
  there <- git(journal$root, "cat-file", "-e", paste0(publish$remote, "/", publish$branch, ":", path), error = FALSE)
  if (!there$ok) return(NULL)
  site <- website_settings(journal)
  left_out <- any(vapply(site$without, function(glob) grepl(glob_pattern(glob), path), logical(1)))
  if (is.null(site) || left_out) {
    return(list(url = paste0("https://github.com/", journal$repo, "/blob/", publish$branch, "/", path), on = "GitHub"))
  }
  list(url = paste0(site$url, "/", sub("(index)?[.]q?md$", "", path), if (!grepl("index[.]q?md$", path)) ".html"), on = "website")
}

# A link that leaves the application. The arrow says so.
link_out <- function(to, text, ...) {
  if (is.null(to)) return(NULL)
  htmltools::a(href = to$url, target = "_blank", rel = "noopener", ..., paste(text, "\u2197"))
}
read_on <- function(page) if (page$on == "GitHub") "Read it on GitHub" else "Read it on the website"

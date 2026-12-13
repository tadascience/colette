# Two ways to see a page: a quick preview of its Markdown, as it is typed, and Quarto, which
# runs the code it contains and so only ever runs when asked to.

strip_front_matter <- function(text) sub("^---\n.*?\n(---|[.]{3})[ \t]*(\n|$)", "", text, perl = TRUE)

# A complete HTML document. It is shown in a sandboxed frame without scripts, so whatever HTML the page
# contains cannot act on the application.
preview_html <- function(journal, period, text) {
  body <- commonmark::markdown_html(strip_front_matter(text), extensions = TRUE)
  folder <- file.path(journal$root, dirname(page_path(journal, period)))
  paste0(
    "<!DOCTYPE html><html lang='en'><head><meta charset='utf-8'><base target='_blank'><style>",
    "body{font:16px/1.6 system-ui,sans-serif;color:#1f2933;margin:1rem 1.25rem;max-width:46rem}",
    "img{max-width:100%}a{color:#1d5fa8}h1,h2,h3{line-height:1.25}",
    "blockquote{border-left:4px solid #cbd5e1;margin-left:0;padding-left:1rem;color:#475569}",
    "code{background:#f1f5f9;padding:.1em .3em;border-radius:3px}pre code{display:block;padding:.75rem;overflow:auto}",
    "table{border-collapse:collapse}td,th{border:1px solid #d5dbe1;padding:.3rem .6rem}",
    "</style></head><body>", embed_images(body, folder, journal$root), "</body></html>"
  )
}

# Images next to the page, as data: the frame has no access to the journal's files.
embed_images <- function(html, folder, root) {
  sources <- unique(regmatches(html, gregexpr('(?<=<img src=")[^":]+[.](png|jpe?g|gif|webp)(?=")', html, perl = TRUE))[[1]])
  for (src in sources) {
    file <- normalizePath(file.path(folder, utils::URLdecode(src)), winslash = "/", mustWork = FALSE)
    # Nothing from outside the journal.
    if (!startsWith(file, paste0(root, "/")) || !file.exists(file)) next
    type <- sub("jpg", "jpeg", tolower(tools::file_ext(file)))
    data <- jsonlite::base64_enc(readBin(file, "raw", file.size(file)))
    html <- gsub(
      paste0('<img src="', src, '"'),
      paste0('<img src="data:image/', type, ";base64,", gsub("\n", "", data), '"'),
      html, fixed = TRUE
    )
  }
  html
}

#' Render a journal with Quarto
#'
#' `render_page()` renders one saved page to a self-contained HTML file. `render_journal()`
#' renders the whole journal, when it is a Quarto project.
#'
#' Both write to a directory outside the journal, and leave no file in it. Quarto runs the
#' code in the pages.
#'
#' @param journal A [journal()], or its path.
#' @param period The page's period.
#' @return The path to the HTML file, or to the directory of the rendered site.
#' @export
render_page <- function(journal, period) {
  journal <- journal(journal)
  page <- read_page(journal, period)
  if (!page$exists) cli::cli_abort("{.file {page$path}} does not exist yet. Save it first.")
  # A copy of the page's directory: Quarto writes next to what it renders.
  copy <- tempfile("colette-render-")
  dir.create(copy)
  folder <- file.path(journal$root, dirname(page$path))
  file.copy(list.files(folder, full.names = TRUE), copy, recursive = TRUE)
  quarto(copy, "render", basename(page$path), "--to", "html", "--metadata", "embed-resources:true")
  file.path(copy, sub("[.]q?md$", ".html", basename(page$path)))
}

#' @rdname render_page
#' @export
render_journal <- function(journal) {
  journal <- journal(journal)
  if (!any(file.exists(file.path(journal$root, c("_quarto.yml", "_quarto.yaml"))))) {
    cli::cli_abort(c(
      "The journal is not a Quarto project: it has no {.file _quarto.yml}.",
      i = "Set {.field publish.render} to {.val {FALSE}} in {.file colette.yml}, or add one."
    ))
  }
  copy <- tempfile("colette-render-")
  dir.create(copy)
  files <- setdiff(list.files(journal$root, all.files = TRUE, no.. = TRUE), c(".git", ".quarto"))
  file.copy(file.path(journal$root, files), copy, recursive = TRUE)
  quarto(copy, "render", "--output-dir", "_colette")
  file.path(copy, "_colette")
}

quarto <- function(wd, ...) {
  if (!nzchar(Sys.which("quarto"))) {
    cli::cli_abort("The {.code quarto} command is not installed, or not on the PATH.")
  }
  result <- processx::run("quarto", c(...), wd = wd, error_on_status = FALSE, timeout = 600)
  if (!identical(result$status, 0L)) {
    details <- utils::tail(strsplit(cli::ansi_strip(result$stderr), "\n")[[1]], 15)
    cli::cli_abort(
      c("Quarto could not render.", x = "{paste(details, collapse = '\n')}"),
      class = "colette_render_error"
    )
  }
  invisible(result)
}

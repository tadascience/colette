# A quick preview of the Markdown of a page, as it is typed. Nothing in it is run.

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

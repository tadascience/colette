# Who Colette is: Markdown files, read and passed on to the model. The package has a short generic persona;
# `persona.path` in the private configuration names a directory with another one.

persona_files <- list(
  interview = c("README.md", "principles.md", "methods/interview.md", "methods/investigate.md"),
  chronicle = c("README.md", "principles.md", "methods/chronicle.md")
)

read_persona <- function(journal, task) {
  path <- journal$private$persona$path
  if (is.null(path)) path <- system.file("persona", package = "colette")
  files <- persona_files[[task]]
  files <- files[file.exists(file.path(path, files))]
  if (!"README.md" %in% files) {
    cli::cli_abort(c("The persona has no {.file README.md}.", i = "Looked in {.path {path}}."))
  }
  paste(vapply(file.path(path, files), function(file) trimws(read_text(file)), ""), collapse = "\n\n")
}

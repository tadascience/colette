# Who Colette is: Markdown files, read and passed on to the model. The package has a short generic persona;
# `persona.path` in the private configuration names a directory with another one.

persona_files <- list(
  interview = c("README.md", "principles.md", "methods/interview.md", "methods/investigate.md", "interview-format.md"),
  chronicle = c("README.md", "principles.md", "methods/chronicle.md")
)

read_persona <- function(journal, task) {
  path <- journal$private$persona$path
  own <- !is.null(path)
  if (!own) path <- system.file("persona", package = "colette")
  files <- persona_files[[task]]
  files <- files[file.exists(file.path(path, files))]
  if (!"README.md" %in% files) {
    cli::cli_abort(c("The persona has no {.file README.md}.", i = "Looked in {.path {path}}."))
  }
  text <- vapply(file.path(path, files), function(file) trimws(read_text(file)), "")
  list(text = paste(text, collapse = "\n\n"), version = persona_version(path, own))
}

# Which revision of the persona wrote something: kept in interview records.
persona_version <- function(path, own) {
  if (!own) return(paste("colette", utils::packageVersion("colette")))
  commit <- tryCatch(git_lines(path, "rev-parse", "--short=12", "HEAD", error = FALSE), error = function(e) NULL)
  name <- basename(path)
  if (!length(commit)) return(name)
  changed <- length(git_lines(path, "status", "--porcelain", "--", ".")) > 0
  paste0(name, "@", commit, if (changed) " (modified)")
}

# Two files configure a journal, because the journal may be public:
#
# - `colette.yml`, in the journal: what anybody may read (author, calendar, sources, graphs).
# - a private file in the user's configuration directory: which AI provider to use, which patterns must never be
#   published.
#
# A setting belongs to exactly one of them. Finding a private one in `colette.yml` is an
# error, so that nobody publishes it by accident.

shared_defaults <- function() {
  list(
    title = "Journal",
    organisation = NULL,
    author = list(github = NULL, name = NULL, short_name = NULL),
    timezone = "UTC",
    sources = list(repos = character(), renamed = list()),
    entries = list(format = "md", summary_heading = "summary", open_heading = "Still open"),
    editorial = list(
      agent = "Colette (AI)",
      # "first": drafts say "I". "named": they say who did what. A journal that does not choose names people.
      voice = "named",
      co_author = NULL,
      conventions = c("AGENTS.md", "README.md"),
      status_line = TRUE
    ),
    graphs = list(
      workstreams = list(),
      other = "#98A2AD",
      line = "#315CB2",
      # past, past alternate (weekends), future, future alternate
      bands = c("#E9EFF5", "#F4F7FA", "#F8FAFC", "#FCFDFE"),
      # Whether the graph of a day, which shows its hours, is published with the entry.
      days = FALSE
    ),
    publish = list(remote = "origin", branch = "main"),
    # A list of ads, for a journal whose website shows one on each page: Colette chooses one when drafting.
    ads = list(file = NULL)
  )
}

private_defaults <- function() {
  list(
    persona = list(path = NULL),
    ai = list(model = NULL),
    privacy = list(forbidden = character())
  )
}

# Settings that did something before. A file that has one still opens, and the setting does nothing.
retired_settings <- c("visibility", "editorial.readers", "publish.render", "memory", "interview")

# Settings from the file over the defaults. An unknown name is most often a typo, and a
# typo in a privacy setting must not pass silently.
merge_settings <- function(defaults, given, file, prefix = "") {
  # An empty file is no setting, not a mistake.
  if (!length(given)) {
    return(defaults)
  }
  if (!is.list(given) || is.null(names(given))) {
    cli::cli_abort("{.file {file}}: {.field {prefix}} must be a set of named settings.")
  }
  given <- given[!paste0(prefix, names(given)) %in% retired_settings]
  unknown <- setdiff(names(given), names(defaults))
  if (length(unknown)) {
    cli::cli_abort(c(
      "{.file {file}}: unknown setting{?s} {.field {paste0(prefix, unknown)}}.",
      i = "Known here: {.field {paste0(prefix, names(defaults))}}."
    ))
  }
  free_form <- c("sources.renamed", "graphs.workstreams")
  for (name in names(given)) {
    full <- paste0(prefix, name)
    nested <- is.list(defaults[[name]]) && !full %in% free_form
    value <- if (nested) {
      merge_settings(defaults[[name]], given[[name]], file, paste0(full, "."))
    } else {
      given[[name]]
    }
    defaults[name] <- list(value)
  }
  defaults
}

read_yaml_file <- function(path) {
  tryCatch(
    yaml::read_yaml(path, eval.expr = FALSE) %||% list(),
    error = function(e) {
      cli::cli_abort("{.file {path}} is not valid YAML.", parent = e)
    }
  )
}

read_shared_config <- function(path) {
  given <- read_yaml_file(path)
  misplaced <- intersect(names(given), c(names(private_defaults()), "memory", "interview"))
  if (length(misplaced)) {
    cli::cli_abort(c(
      "{.file {path}}: {.field {misplaced}} {?is a/are} private setting{?s}.",
      i = "This file is published with the journal. Use the file given by {.fn private_config_path}."
    ))
  }
  config <- merge_settings(shared_defaults(), given, path)
  check_string(config$author$github, "author.github", path)
  config$author$name <- config$author$name %||% config$author$github
  config$author$short_name <- config$author$short_name %||% strsplit(config$author$name, " ")[[1]][1]
  config$organisation <- config$organisation %||% config$title
  # GitHub says what the journal is. But a journal that was declared private, before that, is not published for the first time
  # without a word if GitHub says that it is public: see known_visibility().
  config$was_private <- identical(given$visibility, "private")
  if (!isTRUE(config$timezone %in% OlsonNames())) {
    cli::cli_abort("{.file {path}}: {.field timezone} {.val {config$timezone}} is not a known time zone.")
  }
  if (!isTRUE(config$entries$format %in% c("md", "qmd"))) {
    cli::cli_abort("{.file {path}}: {.field entries.format} must be {.val md} or {.val qmd}.")
  }
  repos <- as.character(unlist(config$sources$repos))
  bad <- repos[!grepl("^[A-Za-z0-9_.-]+/([A-Za-z0-9_.-]+|[*])$", repos)]
  if (length(bad)) {
    cli::cli_abort(c(
      "{.file {path}}: {.field sources.repos} has {.val {bad}}.",
      i = "Use {.val owner/name}, or {.val owner/*} for every repository of an owner (only the public ones, unless the journal is private)."
    ))
  }
  if (!length(repos)) {
    cli::cli_abort(c(
      "{.file {path}} lists no repository in {.field sources.repos}.",
      i = "Only the repositories listed there are read: {.val owner/name}, or {.val owner/*}."
    ))
  }
  config$sources$repos <- repos
  config$sources$renamed <- unlist(config$sources$renamed)
  if (!is.null(config$editorial$co_author) && !isTRUE(grepl("^[^<>\n]+ <[^<>@\\s]+@[^<>\\s]+>$", config$editorial$co_author, perl = TRUE))) {
    cli::cli_abort("{.file {path}}: {.field editorial.co_author} must look like {.val Name <email>}.")
  }
  if (!isTRUE(config$editorial$voice %in% c("first", "named"))) {
    cli::cli_abort("{.file {path}}: {.field editorial.voice} must be {.val first} or {.val named}.")
  }
  config$editorial$conventions <- as.character(unlist(config$editorial$conventions))
  config$graphs$bands <- as.character(unlist(config$graphs$bands))
  if (length(config$graphs$bands) != 4L) {
    cli::cli_abort("{.file {path}}: {.field graphs.bands} must have four colours.")
  }
  if (!rlang::is_bool(config$graphs$days)) {
    cli::cli_abort("{.file {path}}: {.field graphs.days} must be {.val true} or {.val false}.")
  }
  ads <- config$ads$file
  if (!is.null(ads) && !(rlang::is_string(ads) && grepl("^[^/\\\\][^\\\\]*$", ads) && !grepl("(^|/)[.][.](/|$)", ads))) {
    cli::cli_abort("{.file {path}}: {.field ads.file} must be a path inside the journal, such as {.val _website/ads.yml}.")
  }
  for (ws in config$graphs$workstreams) {
    if (is.null(ws$name) || is.null(ws$colour) || is.null(ws$repos)) {
      cli::cli_abort("{.file {path}}: each of {.field graphs.workstreams} needs {.field name}, {.field colour} and {.field repos}.")
    }
  }
  config
}

read_private_config <- function(path) {
  config <- private_defaults()
  if (file.exists(path)) {
    config <- merge_settings(config, read_yaml_file(path), path)
  }
  config$privacy$forbidden <- as.character(unlist(config$privacy$forbidden))
  for (pattern in config$privacy$forbidden) {
    # A pattern that cannot be used must stop everything, not be skipped at publication.
    tryCatch(
      suppressWarnings(grepl(pattern, "", perl = TRUE)),
      error = function(e) cli::cli_abort("{.file {path}}: {.val {pattern}} is not a valid regular expression.")
    )
  }
  if (!is.null(config$persona$path)) config$persona$path <- path.expand(config$persona$path)
  config
}

# Whether drafts are written as the author, "I".
in_first_person <- function(journal) identical(journal$config$editorial$voice, "first")

check_string <- function(x, name, path) {
  if (!rlang::is_string(x) || !nzchar(x)) {
    cli::cli_abort("{.file {path}}: {.field {name}} is required.")
  }
}

# One directory per journal, named after it. The hash keeps two journals called "journal" apart.
journal_id <- function(root) {
  paste0(basename(root), "-", substr(rlang::hash(root), 1, 8))
}

colette_dir <- function(which) {
  home <- Sys.getenv("COLETTE_HOME")
  if (nzchar(home)) file.path(path.expand(home), which) else tools::R_user_dir("colette", which)
}

#' Where the private configuration and data of a journal are
#'
#' A journal's `colette.yml` is published with it. Private settings (the AI provider, patterns that must never be
#' published) are kept in a file outside the journal, and so is what is not meant to be published: interviews,
#' unsaved text and the collected activity.
#'
#' Both are under [tools::R_user_dir()], or under the directory named by the
#' `COLETTE_HOME` environment variable when it is set.
#'
#' @param path The journal's directory.
#' @return A path, which may not exist yet.
#' @export
private_config_path <- function(path = ".") {
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  file.path(colette_dir("config"), paste0(journal_id(root), ".yml"))
}

#' @rdname private_config_path
#' @export
private_data_path <- function(path = ".") {
  root <- normalizePath(path, winslash = "/", mustWork = TRUE)
  file.path(colette_dir("data"), journal_id(root))
}

data_file <- function(journal, ...) {
  path <- file.path(journal$data, ...)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE, mode = "0700")
  path
}

# The application under test, with a fake model and a fake GitHub.
source_dir <- Sys.getenv("TEST_SOURCE")
if (nzchar(source_dir)) pkgload::load_all(source_dir, quiet = TRUE, helpers = FALSE) else library(colette)
`%||%` <- rlang::`%||%`
source("../helper.R", local = TRUE)
# Its remote is a directory, which plays ada/log on GitHub.
utils::assignInNamespace("journal_repos", function(...) "ada/log", "colette")

n <- 0L
ai <- custom_ai(function(system, prompt, fields) {
  if ("text" %in% names(fields)) return(writes("Tightened the gears, which were loose."))
  n <<- n + 1L
  asks(paste0("Question ", n, "?"), if ("needed" %in% names(fields)) FALSE)
})
github <- fake_github(prs = list(gh_item("ada/engine", 1, "Gears", paste0(Sys.getenv("TEST_DAY"), "T09:00:00Z"))))
colette:::colette_app(Sys.getenv("TEST_JOURNAL"), ai, github)

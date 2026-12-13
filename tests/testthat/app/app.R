# The application under test, with a fake model and a fake GitHub.
source_dir <- Sys.getenv("TEST_SOURCE")
if (nzchar(source_dir)) pkgload::load_all(source_dir, quiet = TRUE, helpers = FALSE) else library(colette)
`%||%` <- rlang::`%||%`
source("../helper.R", local = TRUE)

replies <- list(
  list(message = "Why gears?", finished = FALSE), list(message = "Thanks.", finished = TRUE),
  list(summary = "You tightened the gears."),
  list(interpretation = "Gears matter.", later = "- Gears"), list(text = "Tightened them.", note = "Shorter.")
)
n <- 0L
ai <- custom_ai(function(...) {
  n <<- n + 1L
  replies[[n]]
})
github <- fake_github(prs = list(gh_item("ada/engine", 1, "Gears", paste0(Sys.getenv("TEST_DAY"), "T09:00:00Z"))))
# Several journals are separated by line breaks.
colette:::colette_app(strsplit(Sys.getenv("TEST_JOURNAL"), "\n")[[1]], ai, github)

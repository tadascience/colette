ads_yml <- c(
  "# The ads of the website: written by hand.",
  "ads:",
  "  - id: engine",
  "    title: \"The engine\"",
  "    text: \"Gears and levers.\"",
  "  - id: services",
  "    title: \"Work with us\""
)
with_ads <- function(env = parent.frame(), ...) {
  j <- local_journal(list(ads = list(file = "_website/ads.yml")), env = env, ...)
  dir.create(file.path(j$root, "_website"))
  writeLines(ads_yml, file.path(j$root, "_website/ads.yml"))
  j
}
day <- "2026-12-10"

test_that("a journal without ads is drafted as before", {
  j <- local_journal()
  expect_null(read_ads(j))
  request <- draft_request(j, day, entry())
  expect_named(request$fields, c("text", "note"))
  expect_no_match(request$prompt, "The ads", fixed = TRUE)
  expect_null(receive_draft(j, day, entry(), writes("Gears."))$ad)
})

test_that("Colette chooses an ad from the list when drafting", {
  j <- with_ads()
  request <- draft_request(j, day, entry())
  expect_named(request$fields, c("text", "note", "ad"))
  expect_match(request$prompt, "- `engine`: The engine. Gears and levers.", fixed = TRUE)
  expect_match(request$system, "never for its reader", fixed = TRUE)
  draft <- receive_draft(j, day, entry(), c(writes("Gears."), list(ad = "`engine`")))
  expect_equal(draft$ad, "engine")
  expect_true(draft$usable)
  # Nothing is written by a draft.
  expect_equal(readLines(file.path(j$root, "_website/ads.yml")), ads_yml)

  draft <- receive_draft(j, day, entry(), c(writes("Gears."), list(ad = "nope")))
  expect_null(draft$ad)
  expect_true(draft$usable)
  expect_match(draft$problems$problem, "not in the list")
})

test_that("the choice is written in the list, one line per page, and the rest is kept", {
  j <- with_ads()
  path <- file.path(j$root, "_website/ads.yml")
  choose_ad(j, day, "engine")
  expect_equal(readLines(path), c(ads_yml, "", "pages:", "  \"2026-12-10\": engine"))
  choose_ad(j, "2026-12-11", "services")
  choose_ad(j, day, "services")
  choose_ad(j, "2026-12", "engine")
  expect_equal(utils::tail(readLines(path), 4), c("pages:", "  \"2026-12-10\": services", "  \"2026-12-11\": services", "  \"2026-12\": engine"))
  expect_equal(yaml::read_yaml(path)$pages[["2026-12-11"]], "services")
  expect_error(choose_ad(j, day, "nope"), "not an ad")

  # A list of pages before something else.
  writeLines(c("pages:", "  \"2026-12-01\": engine", "", ads_yml), path)
  choose_ad(j, day, "engine")
  expect_equal(readLines(path)[1:3], c("pages:", "  \"2026-12-01\": engine", "  \"2026-12-10\": engine"))
  expect_equal(nrow(read_ads(j)), 2L)

  expect_error(local_journal(list(ads = list(file = "../ads.yml"))), "inside the journal")
  expect_error(choose_ad(local_journal(), day, "engine"), "no ads")
})

test_that("the ad of a draft is kept when its page is saved, and published", {
  j <- with_ads(git = TRUE)
  keep_pending_ad(j, day, "engine")
  expect_equal(take_pending_ad(j, day), "engine")
  expect_null(take_pending_ad(j, day))
  plan <- publish_plan(j)
  expect_true(plan$files$publish[plan$files$path == "_website/ads.yml"])
  keep_pending_ad(j, day, "services")
  keep_pending_ad(j, day, NULL)
  expect_null(take_pending_ad(j, day))
})

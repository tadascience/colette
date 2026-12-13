test_that("what the models used is counted, without what was said", {
  j <- local_journal()
  expect_null(usage_text(j))
  fake <- function(cost) list(
    get_model = function() "some-model",
    get_tokens = function() data.frame(input = 1000, output = 200, cached_input = 34, cost = cost, input_preview = "a secret")
  )
  month <- format(Sys.Date(), "%Y-%m")
  log_chat(j, "openai", fake(0.001))
  expect_equal(usage_text(j, month), "This month: 1 request, 1,234 tokens, less than $0.01.")
  log_chat(j, "openai", fake(0.25))
  expect_match(usage_text(j, month), "2 requests, 2,468 tokens, about $0.25.", fixed = TRUE)
  # A price that is not known is said, not counted as nothing.
  log_chat(j, "other", fake(NA))
  expect_match(usage_text(j, month), "about $0.25, 1 of unknown price", fixed = TRUE)
  expect_null(usage_text(j, "2001-01"))
  expect_no_match(read_text(usage_path(j)), "secret")
})

test_that("a local model is free, and an unknown price is not", {
  fake <- list(get_model = function() "m", get_tokens = function() data.frame(input = 1, output = 1, cached_input = 0, cost = NA_real_))
  j <- local_journal()
  log_chat(j, "ollama", fake)
  expect_match(usage_text(j), "free")
  j <- local_journal()
  log_chat(j, "openai", fake)
  expect_match(usage_text(j), "of unknown price")
})

test_that("requests on a plan are told apart from those that are charged", {
  j <- local_journal()
  log_usage(j, "codex", "default", 10, 2, 0)
  expect_match(usage_text(j), "1 request, 12 tokens, on your plan.", fixed = TRUE)
  log_usage(j, "openai", "m", 10, 2, 0.5)
  expect_match(usage_text(j), "about $0.50, 1 on your plan.", fixed = TRUE)
})

test_that("who bills is said before connecting", {
  withr::local_envvar(OPENAI_API_KEY = "x", ANTHROPIC_API_KEY = "")
  for (service in c("openai", "anthropic")) expect_match(as.character(service_view(service, NULL)), "charged to the account")
  expect_match(as.character(service_view("ollama", NULL, "m")), "Free")
})

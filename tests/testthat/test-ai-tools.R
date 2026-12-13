# Programs that say what they were given, in place of the real ones.
local_tool <- function(program, script, env = parent.frame()) {
  skip_on_os("windows")
  bin <- withr::local_tempdir(.local_envir = env)
  path <- file.path(bin, program)
  writeLines(c("#!/bin/sh", script), path)
  Sys.chmod(path, "0755")
  withr::local_envvar(PATH = paste(bin, Sys.getenv("PATH"), sep = ":"), .local_envir = env)
  bin
}

fake_claude <- c(
  'if [ "$1" = auth ]; then echo \'{"loggedIn":true,"authMethod":"claude.ai","subscriptionType":"pro"}\'; exit 0; fi',
  'here=$(dirname "$0")',
  'printf "%s\\n" "$@" > "$here/args"; cat > "$here/prompt"; env > "$here/env"; ls -A > "$here/files"',
  'echo \'{"is_error":false,"structured_output":{"ready":true},"total_cost_usd":0.5,"usage":{"input_tokens":2,"cache_creation_input_tokens":10,"cache_read_input_tokens":0,"output_tokens":5},"modelUsage":{"some-model":{}}}\''
)

fake_codex <- c(
  'here=$(dirname "$0")',
  'if [ "$1" = login ]; then echo "Logged in using ChatGPT" >&2; exit 0; fi',
  'if [ "$1" = features ]; then echo "shell_tool   stable   true"; echo "apps   stable   true"; exit 0; fi',
  'printf "%s\\n" "$@" > "$here/args"; cat > "$here/prompt"; env > "$here/env"; ls "$CODEX_HOME" > "$here/home"',
  'echo \'{"type":"item.completed","item":{"type":"agent_message","text":"Looking."}}\'',
  'echo \'{"type":"item.completed","item":{"type":"agent_message","text":"{\\"ready\\":true}"}}\'',
  'echo \'{"type":"turn.completed","usage":{"input_tokens":100,"output_tokens":7}}\''
)

test_that("Claude Code answers on the plan, without tools nor keys", {
  bin <- local_tool("claude", fake_claude)
  withr::local_envvar(ANTHROPIC_API_KEY = "sk-secret", GITHUB_TOKEN = "gh-secret")
  j <- local_journal(private = list(ai = list(model = "claude-code/haiku")))
  ai <- ai_provider(j)
  expect_true(run_request(ai, hello_request())$ready)
  args <- readLines(file.path(bin, "args"))
  expect_equal(args[which(args == "--tools") + 1L], "")
  expect_true(all(c("--safe-mode", "--strict-mcp-config", "--no-session-persistence") %in% args))
  expect_equal(args[which(args == "--model") + 1L], "haiku")
  expect_equal(read_text(file.path(bin, "prompt")), hello_request()$prompt)
  expect_no_match(read_text(file.path(bin, "env")), "secret")
  expect_length(readLines(file.path(bin, "files")), 0)
  expect_match(usage_text(j), "1 request, 17 tokens, on your plan", fixed = TRUE)
})

test_that("Codex is not given the person's own instructions", {
  bin <- local_tool("codex", fake_codex)
  theirs <- withr::local_tempdir()
  withr::local_envvar(CODEX_HOME = theirs)
  j <- local_journal()
  ai <- tool_ai("codex", j)
  expect_error(run_request(ai, hello_request()), "codex login")
  writeLines("{}", file.path(theirs, "auth.json"))
  writeLines("Private.", file.path(theirs, "AGENTS.md"))
  expect_true(run_request(ai, hello_request())$ready)
  expect_equal(readLines(file.path(bin, "home")), "auth.json")
  args <- readLines(file.path(bin, "args"))
  expect_equal(args[which(args == "--disable") + 1L], c("shell_tool", "apps"))
  expect_equal(args[which(args == "--sandbox") + 1L], "read-only")
  expect_match(read_text(file.path(bin, "prompt")), hello_request()$prompt, fixed = TRUE)
  expect_match(usage_text(j), "107 tokens, on your plan")
  expect_error(codex_args("d", "s", "apps"), "running commands")
})

test_that("a program that fails says why, and one that hangs is stopped", {
  j <- local_journal()
  local_tool("claude", c('echo "a warning"', 'echo \'{"is_error":true,"result":"No such {model}"}\'; exit 1'))
  expect_error(run_request(tool_ai("claude-code", j), hello_request()), "No such {model}", fixed = TRUE)
  expect_null(usage_text(j))
  said <- NULL
  promises::catch(run_request_async(tool_ai("claude-code", j), hello_request()), function(e) said <<- conditionMessage(e))
  for (i in 1:50) if (is.null(said)) later::run_now(0.1)
  expect_match(said, "did not answer")
  local_tool("claude", "exec sleep 30")
  expect_error(run_request(tool_ai("claude-code", j, limit = 0.5), hello_request()), "within")
})

test_that("a login with a key is not a plan", {
  local_tool("codex", 'echo "Logged in using an API key"')
  expect_equal(tool_status("codex"), list(signed_in = TRUE, plan = FALSE))
  local_tool("codex", 'echo "Not logged in"; exit 1')
  expect_equal(tool_status("codex"), list(signed_in = FALSE, plan = FALSE))
})

test_that("each service says what it needs and links to its prices", {
  withr::local_envvar(OPENAI_API_KEY = "x")
  signed <- list(signed_in = TRUE, plan = TRUE)
  expect_match(as.character(service_view("codex", NULL)), "Install Codex")
  expect_match(as.character(service_view("codex", NULL, status = list(signed_in = FALSE, plan = FALSE))), "codex login")
  expect_match(as.character(service_view("codex", NULL, status = signed)), "uses the plan")
  expect_match(as.character(service_view("claude-code", NULL, status = list(signed_in = TRUE, plan = FALSE))), "without a plan")
  for (name in names(ai_services)) {
    view <- as.character(service_view(name, NULL, "m", if (is_tool(name)) signed))
    expect_match(view, ai_services[[name]]$prices[[1]], fixed = TRUE)
  }
})

# What the models used, so that it is never a surprise. One line for each reply, in the private data: when, which model,
# how many tokens, and the list price in dollars when ellmer knows it. Nothing of what was said.

usage_path <- function(journal) file.path(journal$data, "ai-usage.csv")

# A reply is not lost because it could not be counted.
count_usage <- function(count) {
  tryCatch(count, error = function(e) cli::cli_warn("Could not count what the model used: {error_text(e)}"))
  invisible(NULL)
}

log_chat <- function(journal, service, chat) {
  tokens <- chat$get_tokens()
  log_usage(
    journal, service, chat$get_model(), sum(tokens$input, tokens$cached_input, na.rm = TRUE),
    sum(tokens$output, na.rm = TRUE), if (service == "ollama") 0 else sum(as.numeric(tokens$cost))
  )
}

# A cost of 0 is a local model, or a plan.
log_usage <- function(journal, service, model, input, output, cost) {
  line <- data.frame(
    at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S"), service = service, model = model,
    input = input, output = output, cost = cost
  )
  path <- data_file(journal, "ai-usage.csv")
  new <- !file.exists(path)
  utils::write.table(line, path, append = !new, col.names = new, row.names = FALSE, sep = ",", qmethod = "double")
}

read_usage <- function(journal) {
  path <- usage_path(journal)
  if (!file.exists(path)) return(NULL)
  utils::read.csv(path, colClasses = c("character", "character", "character", "numeric", "numeric", "numeric"))
}

# The month so far, in a sentence. NULL when nothing was asked.
usage_text <- function(journal, month = format(Sys.Date(), "%Y-%m")) {
  used <- read_usage(journal)
  used <- used[startsWith(as.character(used$at), month), ]
  if (!NROW(used)) return(NULL)
  n <- nrow(used)
  tokens <- format(sum(used$input, used$output), big.mark = ",", scientific = FALSE)
  known <- sum(used$cost, na.rm = TRUE)
  unknown <- sum(is.na(used$cost))
  plan <- sum(is_tool(used$service) & used$cost %in% 0)
  local <- sum(used$service == "ollama")
  part <- function(some, text) if (some == n) text else if (some > 0) paste(some, text)
  price <- c(
    if (known >= 0.01) sprintf("about $%.2f", known) else if (known > 0) "less than $0.01",
    part(plan, "on your plan"), part(local, "free"), part(unknown, "of unknown price")
  )
  sprintf(
    "This month: %d %s, %s tokens, %s.", n, if (n == 1) "request" else "requests", tokens, paste(price, collapse = ", ")
  )
}

# Who bills, said before a model is chosen. `plan`: a program is signed in with a subscription.
billing_text <- function(name, plan = FALSE) {
  if (is_tool(name) && plan) {
    return(paste(
      "It uses the plan that you signed in with, and counts towards its limits.",
      "Beyond them, the service may charge you if you allowed it in your account there."
    ))
  }
  if (is_tool(name)) return("You are signed in without a plan: each request is charged to the account that you signed in with.")
  if (name == "ollama") return("Free: it runs on this computer, and no account is billed.")
  paste(
    "Each request is charged to the account that the key belongs to, at the prices of the service.",
    "A subscription to its chat application, such as ChatGPT or Claude, is usually separate and does not cover it."
  )
}

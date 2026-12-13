# What the models used, so that it is never a surprise. One line for each reply, in the private data: when, which model,
# how many tokens, and the list price in dollars when ellmer knows it. Nothing of what was said.

usage_path <- function(journal) file.path(journal$data, "ai-usage.csv")

log_usage <- function(journal, service, chat) {
  tokens <- chat$get_tokens()
  line <- data.frame(
    at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S"), service = service, model = chat$get_model(),
    input = sum(tokens$input, tokens$cached_input, na.rm = TRUE), output = sum(tokens$output, na.rm = TRUE),
    cost = if (service == "ollama") 0 else sum(as.numeric(tokens$cost))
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
  price <- if (unknown == n) "price not known"
    else if (known == 0) "free"
    else if (known < 0.01) "less than $0.01"
    else sprintf("about $%.2f", known)
  if (unknown > 0 && unknown < n) price <- sprintf("%s, and %d of unknown price", price, unknown)
  sprintf("This month: %d %s, %s tokens, %s.", n, if (n == 1) "request" else "requests", tokens, price)
}

# Who bills, said before a model is chosen.
billing_text <- function(name) {
  if (name == "ollama") return("Free: it runs on this computer, and no account is billed.")
  paste(
    "Each request is charged to the account that the key belongs to, at the prices of the service.",
    "A subscription to its chat application, such as ChatGPT or Claude, is usually separate and does not cover it."
  )
}

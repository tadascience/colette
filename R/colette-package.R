#' @keywords internal
#' @importFrom rlang .data %||%
"_PACKAGE"

# Who signs what the AI writes, in status lines and commit messages.
agent_name <- function(journal) journal$config$editorial$agent

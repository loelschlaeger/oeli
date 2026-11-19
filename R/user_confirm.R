#' User confirmation
#'
#' @description
#' This function asks the user a binary question in an interactive R session.
#' Note that the question is not asked in a non-interactive session, in which
#' case the default decision is returned.
#'
#' @param question \[`character(1)`\]\cr
#' The binary question to ask. It should end with a question mark.
#'
#' @param default \[`logical(1)`\]\cr
#' The default decision, which applies if the user confirms without an answer
#' and in non-interactive sessions.
#'
#' @return
#' Either \code{TRUE} or \code{FALSE}.
#'
#' @keywords validation
#' @family package helpers
#' @export
#'
#' @examples
#' if (interactive()) {
#'   user_confirm("Do you like this function?", default = TRUE)
#' }

user_confirm <- function(question = "Question?", default = FALSE) {
  checkmate::assert_string(question)
  checkmate::assert_flag(default)
  if (!interactive()) {
    return(default)
  }
  repeat {
    selection <- ifelse(default, "[Y/n]", "[y/N]")
    cli::cli_inform("{question} {selection}:")
    response <- tryCatch(
      tolower(trimws(readline())),
      interrupt = identity
    )
    if (inherits(response, "interrupt")) {
      stop()
    }
    if (!nzchar(response)) {
      return(default)
    }
    if (response %in% c("y", "yes")) {
      return(TRUE)
    }
    if (response %in% c("n", "no")) {
      return(FALSE)
    }
    cli::cli_inform("Please enter 'y' or 'n'.")
  }
}

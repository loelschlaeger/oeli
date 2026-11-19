#' Handling of an unexpected error
#'
#' @description
#' This function reacts to an unexpected error by throwing an error and linking
#' to an issue site with the request to submit an issue.
#'
#' @param msg \[`character(1)`\]\cr
#' An error message.
#'
#' @param issue_link \[`character(1)`\]\cr
#' The URL to the issues site of a GitHub repository (of the form
#' \code{"https://github.com/<user>/<repository>/issues"}).
#'
#' @return
#' No return value, but it throws an error.
#'
#' @keywords packaging
#' @family package helpers
#' @export
#'
#' @examples
#' try(unexpected_error())
#' try(unexpected_error(msg = "This case should not occur."))

unexpected_error <- function(
    msg = "Oops, an unexpected error occurred.",
    issue_link = "https://github.com/loelschlaeger/oeli/issues") {
  checkmate::assert_string(msg, min.chars = 1)
  checkmate::assert_string(
    issue_link,
    pattern = "^https://github.com/[[:alnum:]._-]+/[[:alnum:]._-]+/issues$"
  )

  link <- cli::style_hyperlink(issue_link, issue_link)
  cli::cli_abort(
    c("{msg}", "i" = "Please submit an issue here: {link}"),
    call = NULL
  )
}

#' Extract function body
#'
#' @description
#' This function extracts the body of a function as a single \code{character}.
#'
#' @param fun \[`function`\]\cr
#' A \code{function}.
#'
#' @param braces \[`logical(1)`\]\cr
#' Keep the curly brackets that enclose the body (if any)?
#'
#' @param nchar \[`integer(1)`\]\cr
#' The maximum number of characters before abbreviation, at least \code{3}.
#'
#' @return
#' A \code{character}, the body of \code{fun}.
#'
#' @keywords functional
#' @family function helpers
#' @export
#'
#' @examples
#' fun <- mean.default
#' function_body(fun)
#' function_body(fun, braces = TRUE)
#' function_body(fun, nchar = 30)

function_body <- function(fun, braces = FALSE, nchar = getOption("width") - 4) {
  checkmate::assert_function(fun)
  checkmate::assert_flag(braces)
  checkmate::assert_int(nchar, lower = 3)
  fun_body <- body(fun)
  out <- trimws(deparse(fun_body, width.cutoff = 500L))
  if (!braces && is.call(fun_body) && identical(fun_body[[1]], as.name("{"))) {
    out <- out[-c(1, length(out))]
  }
  out <- paste(out, collapse = " ")
  if (nchar(out) > nchar) out <- paste0(strtrim(out, nchar - 3), "...")
  out
}

#' Get default function arguments
#'
#' @description
#' This function returns the default function arguments (if any).
#'
#' @param f \[`function`\]\cr
#' A \code{function}.
#'
#' @param exclude \[`NULL` | `character()`\]\cr
#' Argument names to exclude.
#'
#' Can be \code{NULL} (default) to not exclude any argument names.
#'
#' @return
#' A named \code{list} of the default values as (unevaluated) expressions,
#' which is empty if no argument of \code{f} has a default value.
#'
#' @keywords functional
#' @family function helpers
#' @export
#'
#' @examples
#' f <- function(a, b = 1, c = "", ...) { }
#' function_defaults(f)
#' function_defaults(f, exclude = "b")

function_defaults <- function(f, exclude = NULL) {
  input_check_response(
    checkmate::check_function(f),
    "f"
  )
  input_check_response(
    checkmate::check_character(exclude, null.ok = TRUE),
    "exclude"
  )
  if (is.primitive(f)) {
    f <- args(f)
  }
  formals_f <- if (is.null(f)) list() else as.list(formals(f))
  no_default <- vapply(formals_f, function(arg) {
    is.symbol(arg) && !nzchar(as.character(arg))
  }, logical(1))
  formals_f <- formals_f[!no_default]
  formals_f <- formals_f[!names(formals_f) %in% exclude]
  return(formals_f)
}

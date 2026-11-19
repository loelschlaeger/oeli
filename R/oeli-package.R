#' @keywords internal
#' @encoding UTF-8
#' @useDynLib oeli, .registration=TRUE
"_PACKAGE"

## usethis namespace: start
#' @importFrom checkmate assert
#' @importFrom checkmate assert_atomic_vector
#' @importFrom checkmate assert_character
#' @importFrom checkmate assert_choice
#' @importFrom checkmate assert_count
#' @importFrom checkmate assert_data_frame
#' @importFrom checkmate assert_flag
#' @importFrom checkmate assert_function
#' @importFrom checkmate assert_int
#' @importFrom checkmate assert_integerish
#' @importFrom checkmate assert_list
#' @importFrom checkmate assert_matrix
#' @importFrom checkmate assert_names
#' @importFrom checkmate assert_number
#' @importFrom checkmate assert_numeric
#' @importFrom checkmate assert_string
#' @importFrom checkmate assert_subset
#' @importFrom checkmate assert_vector
#' @importFrom checkmate check_atomic_vector
#' @importFrom checkmate check_character
#' @importFrom checkmate check_choice
#' @importFrom checkmate check_class
#' @importFrom checkmate check_count
#' @importFrom checkmate check_data_frame
#' @importFrom checkmate check_directory_exists
#' @importFrom checkmate check_flag
#' @importFrom checkmate check_function
#' @importFrom checkmate check_int
#' @importFrom checkmate check_integerish
#' @importFrom checkmate check_list
#' @importFrom checkmate check_matrix
#' @importFrom checkmate check_names
#' @importFrom checkmate check_number
#' @importFrom checkmate check_numeric
#' @importFrom checkmate check_path_for_output
#' @importFrom checkmate check_string
#' @importFrom checkmate check_subset
#' @importFrom checkmate makeAssertion
#' @importFrom checkmate makeAssertionFunction
#' @importFrom checkmate makeTestFunction
#' @importFrom checkmate test_atomic_vector
#' @importFrom checkmate test_class
#' @importFrom checkmate test_int
#' @importFrom checkmate test_list
#' @importFrom checkmate test_matrix
#' @importFrom checkmate test_string
#' @importFrom checkmate vname
#' @importFrom cli cli_abort
#' @importFrom cli cli_inform
#' @importFrom cli cli_text
#' @importFrom cli cli_warn
#' @importFrom cli style_hyperlink
#' @importFrom mvtnorm GenzBretz
#' @importFrom R6 R6Class
#' @importFrom Rcpp compileAttributes
#' @importFrom stats cor
#' @importFrom stats dist
#' @importFrom stats dnorm
#' @importFrom stats rnorm
#' @importFrom stats runif
#' @importFrom utils combn
#' @importFrom utils head
#' @importFrom utils tail
## usethis namespace: end
NULL

#' @keywords internal
#' @noRd

require_packages <- function(packages, what) {
  installed <- vapply(packages, requireNamespace, logical(1), quietly = TRUE)
  if (!all(installed)) {
    not_installed <- packages[!installed]
    cli::cli_abort(
      c(
        "{what} needs the package{cli::qty(not_installed)}{?s}
        {.pkg {not_installed}}.",
        "i" = "Please install {cli::qty(not_installed)}{?it/them} first."
      ),
      call = NULL
    )
  }
  invisible(TRUE)
}

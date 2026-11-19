#' Generate a Latin hypercube sample
#'
#' @description
#' This function draws a random Latin hypercube sample from the unit cube,
#' i.e., the unit interval is divided into `n` intervals of equal length in
#' each dimension, and each of them contains exactly one of the `n` points.
#'
#' @inheritParams halton_points
#'
#' @return
#' A `matrix` with `n` rows and `dim` columns, where each row is a point in the
#' unit cube.
#'
#' @references
#' McKay, M. D., Beckman, R. J. and Conover, W. J. (1979). A comparison of
#' three methods for selecting values of input variables in the analysis of
#' output from a computer code. Technometrics 21(2), 239--245.
#' \doi{10.1080/00401706.1979.10489755}
#'
#' @keywords simulation
#' @family simulation helpers
#' @export
#'
#' @examples
#' set.seed(1)
#' lhs_points(n = 5, dim = 2)

lhs_points <- function(n, dim) {
  input_check_response(
    check = checkmate::check_count(n),
    var_name = "n"
  )
  input_check_response(
    check = checkmate::check_count(dim, positive = TRUE),
    var_name = "dim"
  )
  out <- matrix(0, nrow = n, ncol = dim)
  for (j in seq_len(dim)) {
    out[, j] <- (sample.int(n) - stats::runif(n)) / n
  }
  out
}

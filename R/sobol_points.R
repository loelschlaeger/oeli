#' Generate points of the Sobol sequence
#'
#' @description
#' This function generates (deterministic) points of the Sobol sequence, which
#' is a low-discrepancy sequence that covers the unit cube more evenly than
#' random points.
#'
#' @param n \[`integer(1)`\]\cr
#' The number of points.
#'
#' @param dim \[`integer(1)`\]\cr
#' The dimension, at most `1111`.
#'
#' @param start \[`integer(1)`\]\cr
#' The number of points to skip at the beginning of the sequence, which allows
#' to generate the sequence in several parts.
#'
#' @param shift \[`character(1)` | `numeric(dim)`\]\cr
#' The digital shift, either
#'
#' - `"none"` (default) for the plain Sobol sequence,
#' - `"fixed"` for a shift vector that is always the same (derived from the
#'   multiples of the golden ratio),
#' - `"random"` for a shift vector drawn uniformly from the unit cube,
#' - or the shift vector itself with values in the unit interval.
#'
#' @return
#' A `matrix` with `n` rows and `dim` columns, where each row is a point in the
#' unit cube.
#'
#' @references
#' Joe, S. and Kuo, F. Y. (2008). Constructing Sobol sequences with better
#' two-dimensional projections. SIAM Journal on Scientific Computing 30(5),
#' 2635--2654. \doi{10.1137/070709359}
#'
#' @keywords simulation
#' @family simulation helpers
#' @export
#'
#' @examples
#' # first points of the sequence in two dimensions
#' sobol_points(n = 5, dim = 2)
#'
#' # next points
#' sobol_points(n = 3, dim = 2, start = 5)
#'
#' # with a digital shift
#' sobol_points(n = 5, dim = 2, shift = "fixed")

sobol_points <- function(n, dim, start = 0, shift = "none") {

  ### input checks
  bits <- 30L
  input_check_response(
    check = checkmate::check_count(n),
    var_name = "n"
  )
  input_check_response(
    check = checkmate::check_int(
      dim, lower = 1, upper = length(sobol_direction_numbers) + 1
    ),
    var_name = "dim"
  )
  input_check_response(
    check = checkmate::check_int(start, lower = 0, upper = 2^bits - n - 1),
    var_name = "start"
  )
  n <- as.integer(n)
  dim <- as.integer(dim)
  start <- as.integer(start)
  if (is.character(shift)) {
    shift <- match_arg(shift, c("none", "fixed", "random"))
    shift <- switch(
      shift,
      none = rep(0, dim),
      fixed = (seq_len(dim) * (sqrt(5) - 1) / 2) %% 1,
      random = stats::runif(dim)
    )
  }
  input_check_response(
    check = checkmate::check_numeric(
      shift, lower = 0, upper = 1, any.missing = FALSE, len = dim
    ),
    var_name = "shift"
  )
  shift <- as.integer(pmin(floor(shift * 2^bits), 2^bits - 1))
  if (n == 0L) {
    return(matrix(numeric(), nrow = 0L, ncol = dim))
  }

  ### build direction numbers
  directions <- matrix(0L, nrow = dim, ncol = bits)
  directions[1L, ] <- bitwShiftL(1L, bits - seq_len(bits))
  for (j in seq_len(dim - 1L)) {
    entry <- sobol_direction_numbers[[j]]
    s <- entry[1L]
    a <- entry[2L]
    m <- entry[-(1:2)]
    v <- integer(bits)
    v[seq_len(s)] <- bitwShiftL(m, bits - seq_len(s))
    for (i in seq.int(s + 1L, bits)) {
      value <- bitwXor(v[i - s], bitwShiftR(v[i - s], s))
      for (k in seq_len(s - 1L)) {
        if (bitwAnd(bitwShiftR(a, s - 1L - k), 1L) == 1L) {
          value <- bitwXor(value, v[i - k])
        }
      }
      v[i] <- value
    }
    directions[j + 1L, ] <- v
  }

  ### first point from the Gray code of its index
  out <- matrix(0L, nrow = n, ncol = dim)
  x <- integer(dim)
  gray <- bitwXor(start, bitwShiftR(start, 1L))
  bit <- 1L
  while (gray > 0L) {
    if (gray %% 2L == 1L) {
      x <- bitwXor(x, directions[, bit])
    }
    gray <- gray %/% 2L
    bit <- bit + 1L
  }
  out[1L, ] <- x

  ### each further point flips one direction number
  if (n > 1L) {
    index <- seq.int(start, length.out = n - 1L) + 1L
    position <- as.integer(round(log2(bitwAnd(index, -index)))) + 1L
    for (i in seq_len(n - 1L)) {
      x <- bitwXor(x, directions[, position[i]])
      out[i + 1L, ] <- x
    }
  }

  ### apply digital shift
  if (any(shift != 0L)) {
    out <- matrix(bitwXor(out, rep(shift, each = n)), nrow = n, ncol = dim)
  }
  out / 2^bits
}

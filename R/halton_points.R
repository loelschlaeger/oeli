#' Generate points of the Halton sequence
#'
#' @description
#' This function generates (deterministic) points of the Halton sequence, which
#' is a low-discrepancy sequence that covers the unit cube more evenly than
#' random points.
#'
#' @inheritParams sobol_points
#'
#' @param dim \[`integer(1)`\]\cr
#' The dimension.
#'
#' @param start \[`integer(1)`\]\cr
#' The index of the first point. By default, the sequence starts with index
#' one, since the point with index zero is the origin.
#'
#' @return
#' A `matrix` with `n` rows and `dim` columns, where each row is a point in the
#' unit cube.
#'
#' @references
#' Halton, J. H. (1960). On the efficiency of certain quasi-random sequences of
#' points in evaluating multi-dimensional integrals. Numerische Mathematik 2,
#' 84--90. \doi{10.1007/BF01386213}
#'
#' @keywords simulation
#' @family simulation helpers
#' @export
#'
#' @examples
#' halton_points(n = 5, dim = 2)

halton_points <- function(n, dim, start = 1) {

  ### input checks
  input_check_response(
    check = checkmate::check_count(n),
    var_name = "n"
  )
  input_check_response(
    check = checkmate::check_count(dim, positive = TRUE),
    var_name = "dim"
  )
  input_check_response(
    check = checkmate::check_count(start),
    var_name = "start"
  )

  ### radical inverse of the indices in the base of the j-th prime number
  primes <- first_primes(dim)
  out <- matrix(0, nrow = n, ncol = dim)
  for (j in seq_len(dim)) {
    index <- seq.int(start, length.out = n)
    fraction <- 1 / primes[j]
    while (any(index > 0)) {
      out[, j] <- out[, j] + fraction * (index %% primes[j])
      index <- index %/% primes[j]
      fraction <- fraction / primes[j]
    }
  }
  out
}

#' @keywords internal
#' @noRd

first_primes <- function(n) {
  limit <- max(30, ceiling(n * (log(n + 1) + log(log(n + 2)) + 2)))
  repeat {
    is_prime <- rep(TRUE, limit)
    is_prime[1L] <- FALSE
    for (i in seq_len(floor(sqrt(limit)))[-1L]) {
      if (is_prime[i]) {
        is_prime[seq.int(i * i, limit, by = i)] <- FALSE
      }
    }
    primes <- which(is_prime)
    if (length(primes) >= n) {
      return(primes[seq_len(n)])
    }
    limit <- 2 * limit
  }
}

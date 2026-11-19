#' Multivariate normal distribution
#'
#' @description
#' The function `dmvnorm()` computes the density of a multivariate normal
#' distribution.
#'
#' The function `pmvnorm()` computes the cumulative distribution function of a
#' multivariate normal distribution, or the probability of a rectangle if
#' `lower` is specified.
#'
#' The function `rmvnorm()` samples from a multivariate normal distribution.
#'
#' The functions with suffix `_cpp` perform no input checks, hence are faster.
#'
#' The univariate normal distribution is available as the special case `p = 1`.
#'
#' @details
#' For `p <= 3`, `pmvnorm()` computes the probability exactly: the bivariate
#' case uses the algorithm of Genz (2004) and the trivariate case integrates
#' the bivariate probability conditional on the third component.
#'
#' For `p > 3`, the argument `method` selects the approximation:
#'
#' * `"genz"` uses the randomized Quasi-Monte-Carlo procedure by Genz and
#'   Bretz of the `mvtnorm` package. The argument `abseps` controls the
#'   accuracy of the Gaussian integral approximation.
#'
#' * `"ghk"` uses the Geweke-Hajivassiliou-Keane simulator on `draws`
#'   quasi-random Halton points. The result is deterministic and smooth in
#'   `x`, `mean`, and `Sigma`, which makes it suitable for likelihood
#'   evaluations, and its accuracy increases with `draws`.
#'
#' @param x \[`numeric()`\]\cr
#' A quantile vector of length `p`.
#'
#' @param mean \[`numeric()`\]\cr
#' The mean vector of length `p`.
#'
#' For the functions without suffix `_cpp`, it can also be of length `1` for
#' convenience, then `rep(mean, p)` is considered.
#'
#' @param Sigma \[`matrix()`\]\cr
#' The covariance matrix of dimension `p`.
#'
#' For `dmvnorm()`, it must be positive definite.
#'
#' For `rmvnorm()`, arbitrary dimensions (i.e., full rows and corresponding
#' columns) of `Sigma` can be `0`, and the remaining dimensions must be
#' positive definite.
#'
#' For the functions without suffix `_cpp` and if `p = 1`, it can also be a
#' single `numeric` for convenience. Note that `Sigma` in this case is a
#' variance, which is a different format than in `stats::dnorm()` or
#' `stats::rnorm()`, which require a standard deviation.
#'
#' @param log \[`logical(1)`\]\cr
#' For `dmvnorm()`, return the logarithm of the density value?
#'
#' For `rmvnorm()`, return the exponential of the draw, which is a draw from
#' the log-normal distribution?
#'
#' @param abseps \[`numeric(1)`\]\cr
#' The absolute error tolerance for `method = "genz"`.
#'
#' @param lower \[`numeric()` | `NULL`\]\cr
#' Optionally lower limits of length `p`, where `NULL` corresponds to `-Inf`.
#'
#' For the functions without suffix `_cpp`, it can also be of length `1` for
#' convenience, then `rep(lower, p)` is considered.
#'
#' @param method \[`character(1)`\]\cr
#' Either `"genz"` or `"ghk"`, see the details.
#'
#' @param draws \[`integer(1)`\]\cr
#' The number of Halton points for `method = "ghk"`.
#'
#' @param n \[`integer(1)`\]\cr
#' The number of requested samples.
#'
#' @return
#' For `dmvnorm()`: The density value.
#'
#' For `pmvnorm()`: The value of the distribution function or the rectangle
#' probability.
#'
#' For `rmvnorm()`: If \code{n = 1} a \code{vector} of length \code{p} (note
#' that it is a column vector for `rmvnorm_cpp()`), else
#' a \code{matrix} of dimension \code{n} times \code{p} with samples as rows.
#'
#' @keywords distribution
#' @family simulation helpers
#' @export
#'
#' @examples
#' x <- c(0, 0)
#' mean <- c(0, 0)
#' Sigma <- diag(2)
#'
#' # compute density
#' dmvnorm(x = x, mean = mean, Sigma = Sigma)
#' dmvnorm(x = x, mean = mean, Sigma = Sigma, log = TRUE)
#'
#' # compute CDF
#' pmvnorm(x = x, mean = mean, Sigma = Sigma)
#'
#' # compute rectangle probability
#' pmvnorm(x = x, mean = mean, Sigma = Sigma, lower = -1)
#'
#' # simulate in higher dimensions
#' pmvnorm(x = rep(0, 5), mean = 0, Sigma = diag(5), method = "ghk")
#'
#' # sample
#' rmvnorm(n = 3, mean = mean, Sigma = Sigma)
#' rmvnorm(mean = mean, Sigma = Sigma, log = TRUE)

dmvnorm <- function(x, mean, Sigma, log = FALSE) {
  input_check_response(
    check = check_numeric_vector(x, any.missing = FALSE, min.len = 1),
    var_name = "x"
  )
  dim <- length(x)
  if (checkmate::test_atomic_vector(mean, len = 1)) {
    mean <- rep(mean, dim)
  }
  input_check_response(
    check = check_numeric_vector(mean, any.missing = FALSE, len = dim),
    var_name = "mean"
  )
  if (dim == 1 && checkmate::test_atomic_vector(Sigma, len = 1)) {
    Sigma <- as.matrix(Sigma)
  }
  input_check_response(
    check = check_covariance_matrix(Sigma, dim = dim),
    var_name = "Sigma"
  )
  input_check_response(
    check = check_positive_definite(Sigma),
    var_name = "Sigma"
  )
  input_check_response(
    check = checkmate::check_flag(log),
    var_name = "log"
  )
  dmvnorm_cpp(x, mean, Sigma, log)
}

#' @rdname dmvnorm
#' @export

pmvnorm <- function(
    x, mean, Sigma, abseps = 1e-3, lower = NULL, method = "genz", draws = 500
) {
  input_check_response(
    check = check_numeric_vector(x, any.missing = FALSE, min.len = 1),
    var_name = "x"
  )
  dim <- length(x)
  if (checkmate::test_atomic_vector(mean, len = 1)) {
    mean <- rep(mean, dim)
  }
  input_check_response(
    check = check_numeric_vector(mean, any.missing = FALSE, len = dim),
    var_name = "mean"
  )
  if (dim == 1 && checkmate::test_atomic_vector(Sigma, len = 1)) {
    Sigma <- as.matrix(Sigma)
  }
  input_check_response(
    check = check_covariance_matrix(Sigma, dim = dim),
    var_name = "Sigma"
  )
  input_check_response(
    check = checkmate::check_number(abseps, lower = 0, finite = TRUE),
    var_name = "abseps"
  )
  if (checkmate::test_atomic_vector(lower, len = 1)) {
    lower <- rep(lower, dim)
  }
  input_check_response(
    check = check_numeric_vector(
      lower, any.missing = FALSE, len = dim, null.ok = TRUE
    ),
    var_name = "lower"
  )
  input_check_response(
    check = checkmate::check_choice(method, c("genz", "ghk")),
    var_name = "method"
  )
  input_check_response(
    check = checkmate::check_int(draws, lower = 2),
    var_name = "draws"
  )
  pmvnorm_cpp(x, mean, Sigma, abseps, lower, method, draws)
}

#' @rdname dmvnorm
#' @export

rmvnorm <- function(n = 1, mean, Sigma, log = FALSE) {

  ### input checks
  input_check_response(
    check = checkmate::check_int(n, lower = 1),
    var_name = "n"
  )
  if (checkmate::test_atomic_vector(Sigma, len = 1)) {
    Sigma <- as.matrix(Sigma)
  }
  input_check_response(
    check = checkmate::check_matrix(Sigma, mode = "numeric"),
    var_name = "Sigma"
  )
  dim <- nrow(Sigma)
  if (checkmate::test_atomic_vector(mean, len = 1)) {
    mean <- rep(mean, dim)
  }
  input_check_response(
    check = check_numeric_vector(mean, any.missing = FALSE, len = dim),
    var_name = "mean"
  )
  input_check_response(
    check = checkmate::check_flag(log),
    var_name = "log"
  )

  ### zero dimensions case
  zero_dims <- which(
    apply(Sigma, 1, function(row) all(row == 0)) &
    apply(Sigma, 2, function(col) all(col == 0))
  )
  if (length(zero_dims) == dim) {
    ### the case where Sigma = 0 is handled in rmvnorm_cpp
    zero_dims <- integer()
  }
  if (length(zero_dims) > 0) {
    mean_det <- mean[zero_dims]
    mean <- mean[-zero_dims]
    Sigma <- Sigma[-zero_dims, -zero_dims, drop = FALSE]
  }
  input_check_response(
    check = check_covariance_matrix(Sigma),
    var_name = "Sigma"
  )
  if (any(Sigma != 0)) {
    input_check_response(
      check = if (isTRUE(check_positive_definite(Sigma))) {
        TRUE
      } else {
        "Must be positive definite apart from rows and columns of zeros"
      },
      var_name = "Sigma"
    )
  }

  ### sample
  sample <- replicate(n = n, rmvnorm_cpp(mean, Sigma, log), simplify = TRUE)
  if (n == 1) {
    if (length(zero_dims) > 0) {
      out <- numeric(dim)
      out[-zero_dims] <- drop(sample)
      out[zero_dims] <- mean_det
      if (log) out[zero_dims] <- exp(out[zero_dims])
    } else {
      out <- drop(sample)
    }
  } else if (dim == 1) {
    out <- as.matrix(sample)
  } else {
    if (length(zero_dims) > 0) {
      out <- matrix(0, nrow = n, ncol = dim)
      out[, -zero_dims] <- t(sample)
      out[, zero_dims] <- matrix(
        mean_det, nrow = n, ncol = length(zero_dims), byrow = TRUE
      )
      if (log) out[, zero_dims] <- exp(out[, zero_dims])
    } else {
      out <- t(sample)
    }
  }

  ### return
  return(out)
}

# Multivariate normal distribution

The function `dmvnorm()` computes the density of a multivariate normal
distribution.

The function `pmvnorm()` computes the cumulative distribution function
of a multivariate normal distribution, or the probability of a rectangle
if `lower` is specified.

The function `rmvnorm()` samples from a multivariate normal
distribution.

The functions with suffix `_cpp` perform no input checks, hence are
faster.

The univariate normal distribution is available as the special case
`p = 1`.

## Usage

``` r
dmvnorm_cpp(x, mean, Sigma, log = FALSE)

pmvnorm_cpp(
  x,
  mean,
  Sigma,
  abseps = 0.001,
  lower = NULL,
  method = "genz",
  draws = 500L
)

rmvnorm_cpp(mean, Sigma, log = FALSE)

dmvnorm(x, mean, Sigma, log = FALSE)

pmvnorm(
  x,
  mean,
  Sigma,
  abseps = 0.001,
  lower = NULL,
  method = "genz",
  draws = 500
)

rmvnorm(n = 1, mean, Sigma, log = FALSE)
```

## Arguments

- x:

  \[[`numeric()`](https://rdrr.io/r/base/numeric.html)\]  
  A quantile vector of length `p`.

- mean:

  \[[`numeric()`](https://rdrr.io/r/base/numeric.html)\]  
  The mean vector of length `p`.

  For the functions without suffix `_cpp`, it can also be of length `1`
  for convenience, then `rep(mean, p)` is considered.

- Sigma:

  \[[`matrix()`](https://rdrr.io/r/base/matrix.html)\]  
  The covariance matrix of dimension `p`.

  For `dmvnorm()`, it must be positive definite.

  For `rmvnorm()`, arbitrary dimensions (i.e., full rows and
  corresponding columns) of `Sigma` can be `0`, and the remaining
  dimensions must be positive definite.

  For the functions without suffix `_cpp` and if `p = 1`, it can also be
  a single `numeric` for convenience. Note that `Sigma` in this case is
  a variance, which is a different format than in
  [`stats::dnorm()`](https://rdrr.io/r/stats/Normal.html) or
  [`stats::rnorm()`](https://rdrr.io/r/stats/Normal.html), which require
  a standard deviation.

- log:

  \[`logical(1)`\]  
  For `dmvnorm()`, return the logarithm of the density value?

  For `rmvnorm()`, return the exponential of the draw, which is a draw
  from the log-normal distribution?

- abseps:

  \[`numeric(1)`\]  
  The absolute error tolerance for `method = "genz"`.

- lower:

  \[[`numeric()`](https://rdrr.io/r/base/numeric.html) \| `NULL`\]  
  Optionally lower limits of length `p`, where `NULL` corresponds to
  `-Inf`.

  For the functions without suffix `_cpp`, it can also be of length `1`
  for convenience, then `rep(lower, p)` is considered.

- method:

  \[`character(1)`\]  
  Either `"genz"` or `"ghk"`, see the details.

- draws:

  \[`integer(1)`\]  
  The number of Halton points for `method = "ghk"`.

- n:

  \[`integer(1)`\]  
  The number of requested samples.

## Value

For `dmvnorm()`: The density value.

For `pmvnorm()`: The value of the distribution function or the rectangle
probability.

For `rmvnorm()`: If `n = 1` a `vector` of length `p` (note that it is a
column vector for `rmvnorm_cpp()`), else a `matrix` of dimension `n`
times `p` with samples as rows.

## Details

For `p <= 3`, `pmvnorm()` computes the probability exactly: the
bivariate case uses the algorithm of Genz (2004) and the trivariate case
integrates the bivariate probability conditional on the third component.

For `p > 3`, the argument `method` selects the approximation:

- `"genz"` uses the randomized Quasi-Monte-Carlo procedure by Genz and
  Bretz of the `mvtnorm` package. The argument `abseps` controls the
  accuracy of the Gaussian integral approximation.

- `"ghk"` uses the Geweke-Hajivassiliou-Keane simulator on `draws`
  quasi-random Halton points. The result is deterministic and smooth in
  `x`, `mean`, and `Sigma`, which makes it suitable for likelihood
  evaluations, and its accuracy increases with `draws`.

## See also

Other simulation helpers:
[`Simulator`](http://loelschlaeger.de/oeli/reference/Simulator.md),
[`correlated_regressors()`](http://loelschlaeger.de/oeli/reference/correlated_regressors.md),
[`ddirichlet_cpp()`](http://loelschlaeger.de/oeli/reference/ddirichlet.md),
[`dmixnorm_cpp()`](http://loelschlaeger.de/oeli/reference/dmixnorm.md),
[`dtnorm_cpp()`](http://loelschlaeger.de/oeli/reference/dtnorm.md),
[`dwishart_cpp()`](http://loelschlaeger.de/oeli/reference/dwishart.md),
[`gaussian_tv()`](http://loelschlaeger.de/oeli/reference/gaussian_tv.md),
[`halton_points()`](http://loelschlaeger.de/oeli/reference/halton_points.md),
[`lhs_points()`](http://loelschlaeger.de/oeli/reference/lhs_points.md),
[`simulate_markov_chain()`](http://loelschlaeger.de/oeli/reference/simulate_markov_chain.md),
[`sobol_points()`](http://loelschlaeger.de/oeli/reference/sobol_points.md)

## Examples

``` r
x <- c(0, 0)
mean <- c(0, 0)
Sigma <- diag(2)

# compute density
dmvnorm(x = x, mean = mean, Sigma = Sigma)
#> [1] 0.1591549
dmvnorm(x = x, mean = mean, Sigma = Sigma, log = TRUE)
#> [1] -1.837877

# compute CDF
pmvnorm(x = x, mean = mean, Sigma = Sigma)
#> [1] 0.25

# compute rectangle probability
pmvnorm(x = x, mean = mean, Sigma = Sigma, lower = -1)
#> [1] 0.1165162

# simulate in higher dimensions
pmvnorm(x = rep(0, 5), mean = 0, Sigma = diag(5), method = "ghk")
#> [1] 0.03125

# sample
rmvnorm(n = 3, mean = mean, Sigma = Sigma)
#>            [,1]       [,2]
#> [1,] -0.3310116  0.6295526
#> [2,] -0.2075124 -1.6936109
#> [3,] -2.4179433  0.8202115
rmvnorm(mean = mean, Sigma = Sigma, log = TRUE)
#> [1] 0.2355629 0.8860431
```

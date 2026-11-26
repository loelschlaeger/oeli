# Gaussian total variation

Computes the total variation (TV) between two multivariate Gaussian
distributions \\f_1,f_2\\: \$\$\mathrm{TV}(f_1, f_2) = \tfrac{1}{2}
\int\_{\mathbb{R}^p} \lvert f_1(x) - f_2(x) \rvert \\ dx.\$\$ The value
ranges from 0 (identical distributions) to 1 (no overlap).

## Usage

``` r
gaussian_tv(
  mean1,
  mean2,
  Sigma1,
  Sigma2,
  method = c("auto", "mc", "cubature"),
  n = 10000,
  tol_equal = 1e-06,
  eps = 1e-06
)
```

## Arguments

- mean1, mean2:

  \[`numeric(p)`\]  
  The mean vectors.

- Sigma1, Sigma2:

  \[`matrix(nrow = p, ncol = p)`\]  
  The positive definite covariance matrices.

  If `p = 1`, they can also be single `numeric` values for convenience.
  Note that they are variances in this case.

- method:

  \[`character(1)`\]  
  Computation method. One of:

  - `"auto"`: use closed-form formula when covariances are equal,
    otherwise use `"cubature"` for \\p \le 2\\ and `"mc"` for higher
    dimensions.

  - `"mc"`: estimate via Monte Carlo importance sampling from the
    mixture \\0.5 (f_1 + f_2)\\.

  - `"cubature"`: compute overlap via adaptive cubature integration over
    a bounding box, then convert to TV. Accurate but slow in higher
    dimensions. Requires the `{cubature}` package to be installed.

- n:

  \[`integer(1)`\]  
  Only relevant for the Monte Carlo method. The number of samples to
  draw, at least `2`.

- tol_equal:

  \[`numeric(1)`\]  
  Numerical tolerance used to decide whether `Sigma1` and `Sigma2` are
  considered equal (enabling the closed-form formula in `"auto"` mode).

- eps:

  \[`numeric(1)`\]  
  Only relevant for the cubature method. A number between `0` and `1`
  that specifies the total probability mass allowed to lie outside the
  integration hyper-rectangle across all dimensions. This determines the
  numerical integration bounds: the function chooses limits so that the
  probability of a point from either Gaussian falling outside the box is
  at most `eps`. The bound is split evenly across dimensions via a union
  bound, so the per-dimension tail probability is approximately
  `eps / p`. Smaller values produce wider bounds (slower but more
  accurate integration), while larger values yield narrower bounds
  (faster but potentially less accurate).

## Value

The total variation in \[0, 1\].

For the Monte Carlo method, the output is an estimate, which has the
attribute `"se"` with its standard error.

## See also

Other simulation helpers:
[`Simulator`](http://loelschlaeger.de/oeli/reference/Simulator.md),
[`correlated_regressors()`](http://loelschlaeger.de/oeli/reference/correlated_regressors.md),
[`ddirichlet_cpp()`](http://loelschlaeger.de/oeli/reference/ddirichlet.md),
[`dmixnorm_cpp()`](http://loelschlaeger.de/oeli/reference/dmixnorm.md),
[`dmvnorm_cpp()`](http://loelschlaeger.de/oeli/reference/dmvnorm.md),
[`dtnorm_cpp()`](http://loelschlaeger.de/oeli/reference/dtnorm.md),
[`dwishart_cpp()`](http://loelschlaeger.de/oeli/reference/dwishart.md),
[`halton_points()`](http://loelschlaeger.de/oeli/reference/halton_points.md),
[`lhs_points()`](http://loelschlaeger.de/oeli/reference/lhs_points.md),
[`simulate_markov_chain()`](http://loelschlaeger.de/oeli/reference/simulate_markov_chain.md),
[`sobol_points()`](http://loelschlaeger.de/oeli/reference/sobol_points.md)

## Examples

``` r
### univariate case
mean1 <- 0
mean2 <- 1
Sigma1 <- Sigma2 <- matrix(1)
gaussian_tv(mean1, mean2, Sigma1, Sigma2)
#> [1] 0.3829249

### bivariate case
mean1 <- c(0, 0)
mean2 <- c(1, 1)
Sigma1 <- matrix(c(1, 0.2, 0.2, 1), ncol = 2)
Sigma2 <- matrix(c(1.5, -0.3, -0.3, 1), ncol = 2)
gaussian_tv(mean1, mean2, Sigma1, Sigma2, method = "mc", n = 1e3)
#> [1] 0.5243052
#> attr(,"se")
#> [1] 0.009292566
```

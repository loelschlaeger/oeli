# Dirichlet distribution

The function `ddirichlet()` computes the density of a Dirichlet
distribution.

The function `rdirichlet()` samples from a Dirichlet distribution.

The functions with suffix `_cpp` perform no input checks, hence are
faster.

## Usage

``` r
ddirichlet_cpp(x, concentration, log = FALSE)

rdirichlet_cpp(concentration)

ddirichlet(x, concentration, log = FALSE)

rdirichlet(n = 1, concentration)
```

## Arguments

- x:

  \[[`numeric()`](https://rdrr.io/r/base/numeric.html)\]  
  A probability vector.

- concentration:

  \[[`numeric()`](https://rdrr.io/r/base/numeric.html)\]  
  A vector of positive concentration parameters (of the same length as
  `x` for `ddirichlet()`).

- log:

  \[`logical(1)`\]  
  Return the logarithm of the density value?

- n:

  \[`integer(1)`\]  
  The number of requested samples.

## Value

For `ddirichlet()`: The density value.

For `rdirichlet()`: If `n = 1` a `vector` of length `p`, else a `matrix`
of dimension `n` times `p` with samples as rows, where `p` is the length
of `concentration`.

## See also

Other simulation helpers:
[`Simulator`](http://loelschlaeger.de/oeli/reference/Simulator.md),
[`correlated_regressors()`](http://loelschlaeger.de/oeli/reference/correlated_regressors.md),
[`dmixnorm_cpp()`](http://loelschlaeger.de/oeli/reference/dmixnorm.md),
[`dmvnorm_cpp()`](http://loelschlaeger.de/oeli/reference/dmvnorm.md),
[`dtnorm_cpp()`](http://loelschlaeger.de/oeli/reference/dtnorm.md),
[`dwishart_cpp()`](http://loelschlaeger.de/oeli/reference/dwishart.md),
[`gaussian_tv()`](http://loelschlaeger.de/oeli/reference/gaussian_tv.md),
[`halton_points()`](http://loelschlaeger.de/oeli/reference/halton_points.md),
[`lhs_points()`](http://loelschlaeger.de/oeli/reference/lhs_points.md),
[`simulate_markov_chain()`](http://loelschlaeger.de/oeli/reference/simulate_markov_chain.md),
[`sobol_points()`](http://loelschlaeger.de/oeli/reference/sobol_points.md)

## Examples

``` r
x <- c(0.5, 0.3, 0.2)
concentration <- 1:3

# compute density
ddirichlet(x = x, concentration = concentration)
#> [1] 0.72
ddirichlet(x = x, concentration = concentration, log = TRUE)
#> [1] -0.3285041

# sample
rdirichlet(concentration = 1:3)
#> [1] 0.2512504 0.2939780 0.4547716
rdirichlet(n = 4, concentration = 1:2)
#>           [,1]      [,2]
#> [1,] 0.2182627 0.7817373
#> [2,] 0.2689416 0.7310584
#> [3,] 0.8662345 0.1337655
#> [4,] 0.2356817 0.7643183
```

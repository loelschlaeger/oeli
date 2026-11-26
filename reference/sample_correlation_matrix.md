# Sample correlation matrix

This function samples a correlation matrix by sampling a covariance
matrix from an inverse Wishart distribution and transforming it to a
correlation matrix.

## Usage

``` r
sample_correlation_matrix(dim, df = dim, scale = diag(dim))
```

## Arguments

- dim:

  \[`integer(1)`\]  
  The dimension.

- df:

  \[`numeric(1)`\]  
  The degrees of freedom of the inverse Wishart distribution greater or
  equal `dim`.

- scale:

  \[[`matrix()`](https://rdrr.io/r/base/matrix.html)\]  
  The positive definite scale covariance matrix of the inverse Wishart
  distribution of dimension `dim`.

## Value

A correlation `matrix`.

## See also

Other matrix helpers:
[`check_correlation_matrix()`](http://loelschlaeger.de/oeli/reference/check_correlation_matrix.md),
[`check_covariance_matrix()`](http://loelschlaeger.de/oeli/reference/check_covariance_matrix.md),
[`check_one_hot_matrix()`](http://loelschlaeger.de/oeli/reference/check_one_hot_matrix.md),
[`check_transition_probability_matrix()`](http://loelschlaeger.de/oeli/reference/check_transition_probability_matrix.md),
[`cov_to_chol()`](http://loelschlaeger.de/oeli/reference/cov_to_chol.md),
[`diff_cov()`](http://loelschlaeger.de/oeli/reference/diff_cov.md),
[`insert_matrix_column()`](http://loelschlaeger.de/oeli/reference/insert_matrix_column.md),
[`matrix_diagonal_indices()`](http://loelschlaeger.de/oeli/reference/matrix_diagonal_indices.md),
[`matrix_indices()`](http://loelschlaeger.de/oeli/reference/matrix_indices.md),
[`sample_covariance_matrix()`](http://loelschlaeger.de/oeli/reference/sample_covariance_matrix.md),
[`sample_transition_probability_matrix()`](http://loelschlaeger.de/oeli/reference/sample_transition_probability_matrix.md),
[`stationary_distribution()`](http://loelschlaeger.de/oeli/reference/stationary_distribution.md)

## Examples

``` r
sample_correlation_matrix(dim = 3)
#>            [,1]       [,2]       [,3]
#> [1,]  1.0000000 -0.9974547 -0.9959783
#> [2,] -0.9974547  1.0000000  0.9975421
#> [3,] -0.9959783  0.9975421  1.0000000
```

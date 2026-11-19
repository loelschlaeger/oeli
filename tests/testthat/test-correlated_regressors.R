test_that("simulating normal regressors works", {
  labels <- c("N1", "N2", "N3")
  n <- 100
  data <- correlated_regressors(labels, n, verbose = FALSE)
  checkmate::expect_data_frame(data, col.names = "strict", nrows = n)
  expect_named(data, labels)
  data <- correlated_regressors("N", n = 1)
  checkmate::expect_data_frame(data, nrows = 1, ncols = 1)
  data <- correlated_regressors(labels, n = 1)
  checkmate::expect_data_frame(data, nrows = 1, ncols = 3)
})

test_that("simulating regressors with custom marginals works", {
  skip_if_not_installed("SimMultiCorrData")
  set.seed(1)
  labels <- c("P", "C", "N1", "N2", "U")
  n <- 100
  marginals <- list(
    "P" = list(type = "poisson", lambda = 1),
    "C" = list(type = "categorical", p = c(0.2, 0.3, 0.5)),
    "N1" = list(type = "normal", mean = -1, sd = 2),
    "U" = list(type = "uniform", min = -2, max = -1)
  )
  correlation <- matrix(
    c(1, 0.44, -0.67, 0.23, 0.17,
      0.44, 1, -0.59, 0.17, -0.21,
      -0.67, -0.59, 1, -0.18, -0.13,
      0.23, 0.17, -0.18, 1, -0.56,
      0.17, -0.21, -0.13, -0.56, 1),
    nrow = 5, ncol = 5
  )
  data <- correlated_regressors(
    labels = labels, n = n, marginals = marginals, correlation = correlation,
    verbose = FALSE
  )
  checkmate::expect_data_frame(data, col.names = "strict", nrows = n)
})

test_that("input checks for marginal distributions work", {
  skip_if_not_installed("SimMultiCorrData")
  labels <- c("a", "b")
  expect_error(
    correlated_regressors(labels, marginals = list(a = "poisson")),
    "Input `marginals` is bad"
  )
  expect_error(
    correlated_regressors(labels, marginals = list(a = list(type = "other"))),
    "Element \"type\" of element \"a\" in input `marginals` is bad"
  )
  expect_error(
    correlated_regressors(
      labels, marginals = list(a = list(type = "poisson", lambda = 0))
    ),
    "Element \"lambda\" of element \"a\" in input `marginals` is bad"
  )
  expect_error(
    correlated_regressors(
      labels, marginals = list(a = list(type = "normal", mean = 0, sd = 0))
    ),
    "Element \"sd\" of element \"a\" in input `marginals` is bad"
  )
  expect_error(
    correlated_regressors(
      labels, marginals = list(a = list(type = "uniform", min = 1, max = 1))
    ),
    "Element \"max\" of element \"a\" in input `marginals` is bad"
  )
})

test_that("reporting impossible correlations works", {
  skip_if_not_installed("SimMultiCorrData")
  set.seed(1)
  labels <- c("pois", "norm", "cat")
  marginals <- list(
    pois = list(type = "poisson", lambda = 0.1),
    cat = list(type = "categorical", p = c(0.9, 0.1))
  )
  correlation <- matrix(c(1, 0.99, 0, 0.99, 1, 0, 0, 0, 1), nrow = 3)
  expect_warning(
    data <- correlated_regressors(
      labels = labels, n = 10, marginals = marginals, correlation = correlation
    ),
    "correlation[1,2] = 0.99",
    fixed = TRUE
  )
  checkmate::expect_data_frame(data, nrows = 10, ncols = 3)
  expect_named(data, labels)
})

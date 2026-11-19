test_that("(Inverse-) Wishart density can be computed", {
  x <- diag(2)
  df <- 4
  scale <- matrix(c(1, 0.2, 0.2, 2), 2, 2)
  factor <- 1000
  expect_equal(
    round(dwishart(x = x, df = df, scale = scale, log = FALSE, inv = FALSE) * factor) / factor,
    0.005
  )
  expect_equal(
    round(dwishart(x = x, df = df, scale = scale, log = TRUE, inv = FALSE) * factor) / factor,
    -5.335
  )
  expect_equal(
    round(dwishart(x = x, df = df, scale = scale, log = FALSE, inv = TRUE) * factor) / factor,
    0.034
  )
  expect_equal(
    round(dwishart(x = x, df = df, scale = scale, log = TRUE, inv = TRUE) * factor) / factor,
    -3.378
  )
  expect_error(
    dwishart(x = x, df = 1, scale = scale),
    "Input `df` is bad"
  )
})

test_that("(Inverse-) Wishart can be drawn", {
  df <- 4
  scale <- matrix(c(1, 0.2, 0.2, 2), 2, 2)
  expect_equal(dim(rwishart(df = df, scale = scale, inv = FALSE)), c(2, 2))
  expect_equal(dim(rwishart(df = df, scale = scale, inv = TRUE)), c(2, 2))
  expect_equal(dim(rwishart(n = 3, df = df, scale = scale)), c(2, 2, 3))
  expect_error(rwishart(df = 1, scale = numeric(3)), "Input `scale` is bad")
})


test_that("(Inverse-) Wishart draws are an array also in one dimension", {
  draws <- rwishart(n = 3, df = 2, scale = matrix(2))
  expect_identical(dim(draws), c(1L, 1L, 3L))
  expect_true(all(draws > 0))
  expect_identical(dim(rwishart(df = 2, scale = matrix(2))), c(1L, 1L))
  set.seed(1)
  draws <- rwishart(n = 2, df = 3, scale = diag(2))
  set.seed(1)
  expect_identical(draws[, , 1], rwishart(df = 3, scale = diag(2)))
})

test_that("Singular matrices are rejected for the (Inverse-) Wishart", {
  expect_error(
    dwishart(x = matrix(0, 2, 2), df = 4, scale = diag(2)),
    "Input `x` is bad: Must be positive definite"
  )
  expect_error(
    dwishart(x = diag(2), df = 4, scale = matrix(1, 2, 2)),
    "Input `scale` is bad: Must be positive definite"
  )
  expect_error(
    rwishart(df = 4, scale = matrix(0, 2, 2)),
    "Input `scale` is bad: Must be positive definite"
  )
})

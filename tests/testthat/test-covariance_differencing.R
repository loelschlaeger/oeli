test_that("differencing works", {
  expect_error(
    delta(0, 3),
    "Input `ref` is bad: Element 1 is not >= 1"
  )
  expect_equal(
    delta(1, 3),
    structure(c(-1, -1, 1, 0, 0, 1), dim = 2:3)
  )
  expect_equal(
    delta(2, 3),
    structure(c(1, 0, -1, -1, 0, 1), dim = 2:3)
  )
  expect_equal(
    delta(3, 3),
    structure(c(1, 0, 0, 1, -1, -1), dim = 2:3)
  )
  expect_error(
    delta(4, 3),
    "Input `ref` is bad: Element 1 is not <= 3"
  )
  n <- sample(2:10, 1)
  ref <- sample.int(n, 1)
  Sigma0 <- sample_covariance_matrix(dim = n)
  expect_silent(assert_covariance_matrix(Sigma0))
  Sigma_diff0 <- diff_cov(Sigma0, ref = ref)
  expect_silent(assert_covariance_matrix(Sigma_diff0))
  Sigma1 <- undiff_cov(Sigma_diff0, ref = ref)
  expect_silent(assert_covariance_matrix(Sigma1))
  Sigma_diff1 <- diff_cov(Sigma1, ref = ref)
  expect_silent(assert_covariance_matrix(Sigma_diff1))
  expect_equal(Sigma_diff0, Sigma_diff1)
})

test_that("matrix M works", {
  dim <- 4
  x <- rnorm(4)
  ranking <- order(x, decreasing = TRUE)
  expect_true(
    all(M(ranking = ranking, dim = dim) %*% x < 0)
  )
})

test_that("differencing works in edge cases", {
  expect_error(
    diff_cov(matrix(1)),
    "Input `cov` is bad: Must have at least two rows and columns"
  )
  expect_equal(diff_cov(diag(2), ref = 2), matrix(2))
  expect_equal(undiff_cov(matrix(2), ref = 2), matrix(c(2, 0, 0, 0), 2, 2))
  expect_equal(undiff_cov(matrix(numeric(), 0, 0)), matrix(0))
})

test_that("Cholesky decomposition works", {
  cov <- sample_covariance_matrix(5)
  chol <- cov_to_chol(cov)
  expect_true(all.equal(cov, chol_to_cov(chol)))
  chol <- cov_to_chol(cov)
  expect_true(all.equal(cov, chol_to_cov(chol)))
  expect_equal(unique_chol(numeric()), numeric())
})

test_that("Edge cases in Cholesky decomposition work", {
  expect_equal(cov_to_chol(matrix(0, 0, 0)), numeric())
  expect_equal(cov_to_chol(matrix(0, 2, 2)), c(0, 0, 0))
  expect_equal(chol_to_cov(numeric()), matrix(0, 0, 0))
})

test_that("Input checks for Cholesky decomposition work", {
  expect_error(
    cov_to_chol(matrix(1, 2, 2)),
    "Input `cov` is bad: Must be positive definite"
  )
  expect_error(
    chol_to_cov(1:2),
    "Input `chol` is bad: Must have length p * (p + 1) / 2 for an integer p",
    fixed = TRUE
  )
  expect_error(
    unique_chol(1:4),
    "Input `chol` is bad: Must have length p * (p + 1) / 2 for an integer p",
    fixed = TRUE
  )
})

test_that("Cholesky root can be made unique", {
  expect_equal(unique_chol(c(-1, 2, -3)), c(1, -2, 3))
  expect_equal(chol_to_cov(c(-1, 2, -3)), chol_to_cov(c(1, -2, 3)))
  expect_equal(cov_to_chol(matrix(4)), 2)
  expect_equal(chol_to_cov(-2), matrix(4))
})

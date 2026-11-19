test_that("correlation matrix can be sampled", {
  expect_true(
    check_correlation_matrix(sample_correlation_matrix(3))
  )
})

test_that("correlation matrix of dimension one can be sampled", {
  for (i in 1:20) {
    expect_equal(sample_correlation_matrix(1), matrix(1))
  }
})

test_that("getting matrix indices works", {
  M <- diag(3)
  expect_equal(
    matrix_indices(M),
    c("11", "21", "31", "12", "22", "32", "13", "23", "33")
  )
  expect_equal(
    matrix_indices(M, "M_"),
    c("M_11", "M_21", "M_31", "M_12", "M_22", "M_32", "M_13", "M_23", "M_33")
  )
  expect_equal(
    matrix_indices(M, "M_", TRUE),
    c("M_21", "M_31", "M_12", "M_32", "M_13", "M_23")
  )
})

test_that("getting matrix indices works without indices", {
  expect_identical(matrix_indices(matrix(1), "M_", TRUE), character())
  expect_identical(matrix_indices(matrix(numeric(), 0, 0), "M_"), character())
  expect_identical(matrix_indices(matrix(numeric(), 0, 2)), character())
  expect_equal(matrix_indices(matrix(0, 1, 2), "M_", TRUE), "M_12")
})

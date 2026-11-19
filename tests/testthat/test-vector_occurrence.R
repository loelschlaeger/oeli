test_that("finding occurrence in vector works", {
  x <- c("A", "A", "B", "C", "A")
  expect_equal(vector_occurrence(x, "first"), c(1L, 3L, 4L))
  expect_equal(vector_occurrence(x, "last"), c(5L, 3L, 4L))
})

test_that("finding occurrence in vector works in edge cases", {
  expect_identical(vector_occurrence(integer(), "first"), integer())
  expect_identical(vector_occurrence(integer(), "last"), integer())
  expect_identical(vector_occurrence(5, "first"), 1L)
  expect_identical(vector_occurrence(5, "last"), 1L)
  expect_identical(vector_occurrence(c(NA, 1, NA), "first"), c(1L, 2L))
  expect_identical(vector_occurrence(c(NA, 1, NA), "last"), c(3L, 2L))
  expect_identical(vector_occurrence(c(a = 1, b = 1, c = 2), "last"), c(2L, 3L))
  expect_identical(vector_occurrence(c(TRUE, FALSE, TRUE)), c(1L, 2L))
  x <- c(3, 1, 3, 2, 1)
  expect_identical(x[vector_occurrence(x, "first")], unique(x))
  expect_identical(x[vector_occurrence(x, "last")], unique(x))
})

test_that("input checks for finding occurrence in vector work", {
  expect_error(vector_occurrence(list(1, 2)), "Assertion on 'x' failed")
  expect_error(vector_occurrence(1:3, "middle"), "Assertion on 'type' failed")
})

test_that("check for numeric vector works", {
  # Test a valid numeric vector
  valid_numeric_vector <- 1:9
  expect_true(check_numeric_vector(valid_numeric_vector))

  # Test a non-numeric vector
  non_numeric_vector <- letters[1:9]
  expect_error(
    assert_numeric_vector(non_numeric_vector),
    "Must be of type 'numeric', not 'character'."
  )

  # Test a vector with bad elements
  vector_with_bad_elements <- 0:2
  expect_error(
    assert_numeric_vector(vector_with_bad_elements, lower = 1),
    "Assertion on 'vector_with_bad_elements' failed: Element 1 is not >= 1."
  )

  # Test a vector with bad class
  vector_with_bad_class <- diag(2)
  expect_error(
    assert_numeric_vector(vector_with_bad_class),
    "Assertion on 'vector_with_bad_class' failed: Must be of type 'atomic vector', not 'matrix'."
  )

  # Test NULL
  expect_true(
    test_numeric_vector(NULL, null.ok = TRUE)
  )
  expect_false(
    test_numeric_vector(NULL, null.ok = FALSE)
  )
})

test_that("check for numeric vector works in edge cases", {
  expect_true(test_numeric_vector(numeric()))
  expect_true(test_numeric_vector(1L))
  expect_true(test_numeric_vector(c(a = 1, b = 2), names = "named"))
  expect_false(test_numeric_vector(c(1, 2), names = "named"))
  expect_true(test_numeric_vector(c(1, NA)))
  expect_false(test_numeric_vector(c(1, NA), any.missing = FALSE))
  expect_false(test_numeric_vector(c(1, Inf), finite = TRUE))
  expect_false(test_numeric_vector(1:3, len = 2))
  expect_false(test_numeric_vector(1:3, min.len = 4))
  expect_false(test_numeric_vector(1:3, max.len = 2))
  expect_false(test_numeric_vector(c(1, 1), unique = TRUE))
  expect_false(test_numeric_vector(c(2, 1), sorted = TRUE))
  expect_false(test_numeric_vector(c(1, 5), upper = 2))
  expect_false(test_numeric_vector(TRUE))
  expect_false(test_numeric_vector(list(1)))
  expect_false(test_numeric_vector(factor(1)))

  # Test the return value of the assertion
  x <- c(1.5, 2)
  expect_invisible(assert_numeric_vector(x))
  expect_identical(assert_numeric_vector(x), x)
})

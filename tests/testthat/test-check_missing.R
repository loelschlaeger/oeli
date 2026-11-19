test_that("check for missing formal argument works", {

  f <- function(x, type) {
    switch(
      type,
      "check" = check_missing(x),
      "test" = test_missing(x),
      "assert" = assert_missing(x)
    )
  }

  expect_equal(f(type = "check"), "Argument needs a value")
  expect_true(f(1, type = "check"))

  expect_false(f(type = "test"))
  expect_true(f(1, type = "test"))

  expect_error(f(type = "assert"), "Assertion on 'x' failed: Argument needs a value.")
  expect_silent(f(1, type = "assert"))
})

test_that("check for missing formal argument works in edge cases", {
  ### default value
  f <- function(x = 1) check_missing(x)
  expect_true(f())

  ### argument is passed on
  g <- function(y) {
    inner <- function(x) check_missing(x)
    inner(y)
  }
  expect_equal(g(), "Argument needs a value")
  expect_true(g(NULL))

  ### assertion returns the value invisibly
  h <- function(x) assert_missing(x)
  expect_invisible(h(1))
  expect_identical(h(1), 1)

  ### standardized input check
  k <- function(x) input_check_response(check_missing(x), var_name = "x")
  expect_error(k(), "Input `x` is bad: Argument needs a value")
  expect_true(k(1))
})

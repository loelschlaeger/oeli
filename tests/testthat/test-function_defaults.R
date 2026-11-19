test_that("default values of a function can be returned", {
  f <- function(a, b = 1, c = "", ...) { }
  expect_equal(
    function_defaults(f),
    list(b = 1, c = "")
  )
  expect_equal(
    function_defaults(f, exclude = "b"),
    list(c = "")
  )
})

test_that("default values of a function can be returned in edge cases", {
  expect_identical(function_defaults(function() NULL), list())
  expect_length(function_defaults(function(x) NULL), 0)
  checkmate::expect_list(function_defaults(function(x) NULL))
  expect_equal(function_defaults(sum), list(na.rm = FALSE))
  expect_equal(
    function_defaults(function(x = NULL, y) NULL),
    list(x = NULL)
  )
})

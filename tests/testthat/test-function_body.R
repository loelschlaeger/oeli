test_that("extraction of function body as character works", {
  test_fun <- function(x) {
    stopifnot(is.numeric(x))
    {
      x + 1
    }
  }
  expect_equal(
    function_body(test_fun),
    "stopifnot(is.numeric(x)) { x + 1 }"
  )
  expect_equal(
    function_body(test_fun, braces = TRUE),
    "{ stopifnot(is.numeric(x)) { x + 1 } }"
  )
  expect_equal(
    function_body(test_fun, nchar = 20),
    "stopifnot(is.nume..."
  )
})

test_that("only enclosing curly brackets are removed from the function body", {
  expect_equal(
    function_body(function(x) if (x) { 1 } else { 2 }),
    "if (x) { 1 } else { 2 }"
  )
  expect_equal(
    function_body(function(x) { x } + 1),
    "{ x } + 1"
  )
  expect_equal(function_body(function(x) { }), "")
  expect_equal(function_body(function(x) { }, braces = TRUE), "{ }")
  expect_equal(function_body(function(x) x), "x")
  expect_equal(function_body(function(x) x, braces = TRUE), "x")
})

test_that("character constants in the function body are not changed", {
  expect_equal(
    function_body(function(x) "two  spaces"),
    "\"two  spaces\""
  )
  expect_equal(
    function_body(function(x) { paste(x, "  two  spaces") }),
    "paste(x, \"  two  spaces\")"
  )
})

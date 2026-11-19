test_that("response to input check works", {
  x <- "1"
  y <- 1
  expect_true(
    input_check_response(
      check = checkmate::check_character(x),
      var_name = "x",
      error = TRUE
    )
  )
  expect_true(
    input_check_response(
      check = checkmate::check_character(x),
      var_name = "x",
      error = FALSE
    )
  )
  expect_false(
    input_check_response(
      check = checkmate::check_character(y),
      var_name = "y",
      error = FALSE
    )
  )
  expect_error(
    input_check_response(
      check = checkmate::check_character(y),
      var_name = "y",
      error = TRUE
    ),
    "Input `y` is bad: Must be of type 'character', not 'double'"
  )
  expect_error(
    input_check_response(
      check = list(
        checkmate::check_flag(x),
        checkmate::check_character(y)
      ),
      var_name = "y",
      error = TRUE
    ),
    "Input `y` is bad: Either:"
  )
})

test_that("alternative checks can have messages with curly brackets", {
  x <- "c"
  expect_error(
    input_check_response(
      check = list(
        checkmate::check_choice(x, c("a", "b")),
        checkmate::check_flag(x)
      ),
      var_name = "x"
    ),
    paste(
      "Input `x` is bad: Either:",
      "- Must be element of set {'a','b'}, but is 'c'",
      "- Must be of type 'logical flag', not 'character'",
      sep = "\n"
    ),
    fixed = TRUE
  )
  expect_false(
    input_check_response(
      check = list("Must be {a}", "Must be {b}"),
      var_name = "x",
      error = FALSE
    )
  )
  expect_true(
    input_check_response(
      check = list("Must be {a}", TRUE),
      var_name = "x"
    )
  )
})

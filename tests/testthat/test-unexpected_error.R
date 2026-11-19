test_that("handling of an unknown error works", {
  expect_error(
    unexpected_error(issue_link = "bad_link"),
    "Assertion on 'issue_link' failed"
  )
  expect_error(
    unexpected_error(
      msg = "upps",
      issue_link = "https://github.com/loelschlaeger/oeli/issues"
    ),
    "upps"
  )
})

test_that("curly brackets in the error message are kept", {
  expect_error(
    unexpected_error(msg = "Value {x} is bad"),
    "Value {x} is bad",
    fixed = TRUE
  )
  expect_error(
    unexpected_error(msg = "Unbalanced { bracket"),
    "Unbalanced { bracket",
    fixed = TRUE
  )
  expect_error(
    unexpected_error(),
    "https://github.com/loelschlaeger/oeli/issues"
  )
})

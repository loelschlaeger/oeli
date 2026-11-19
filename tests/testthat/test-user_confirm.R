test_that("user confirmation returns the default without interaction", {
  skip_if(interactive())
  expect_false(user_confirm())
  expect_true(user_confirm("Continue?", default = TRUE))
})

test_that("input checks for user confirmation work", {
  expect_error(user_confirm(question = 1), "Assertion on 'question' failed")
  expect_error(user_confirm(default = NA), "Assertion on 'default' failed")
})

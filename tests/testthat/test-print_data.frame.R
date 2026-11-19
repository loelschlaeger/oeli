test_that("printing abbreviated data.frames works", {
  set.seed(1)
  x <- data.frame(1:10, LETTERS[1:10], stats::rnorm(10))
  expect_snapshot(
    print_data.frame(x, rows = 7)
  )
  expect_snapshot(
    print_data.frame(x, rows = 7, cols = 2)
  )
  expect_snapshot(
    print_data.frame(x, rows = 7, cols = 2, digits = 1)
  )
  expect_snapshot(
    print_data.frame(x, rows = 7, cols = 2, digits = 1, row.names = FALSE)
  )
  expect_snapshot(
    print_data.frame(x, rows = 7, cols = 2, digits = 1, col.names = FALSE)
  )
  expect_snapshot(
    print_data.frame(data.frame())
  )
  expect_snapshot(
    print_data.frame(data.frame(x = numeric()))
  )
})

test_that("printing returns the input unchanged", {
  x <- data.frame(a = c(1.234, 2.345, 3.456), b = c("u", "v", "w"))
  utils::capture.output(
    out <- print_data.frame(x, digits = 1, col.names = FALSE)
  )
  expect_identical(out, x)
  expect_invisible(suppressMessages(print_data.frame(data.frame())))
})

test_that("row names are printed if rows are hidden", {
  x <- data.frame(
    value = 1:6,
    row.names = c("first", "second", "third", "fourth", "fifth", "sixth")
  )
  expect_snapshot(
    print_data.frame(x, rows = 4)
  )
  expect_snapshot(
    print_data.frame(x, rows = 4, row.names = FALSE)
  )
})

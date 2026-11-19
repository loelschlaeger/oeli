test_that("can group data.frame", {
  df <- data.frame("label" = c("A", "B"), "number" = 1:10)
  expect_equal(
    group_data.frame(df = df, by = "label"),
    list(
      A = structure(
        list(label = c("A", "A", "A", "A", "A"), number = c(1L, 3L, 5L, 7L, 9L)),
        row.names = c(1L, 3L, 5L, 7L, 9L), class = "data.frame"
      ),
      B = structure(
        list(label = c("B", "B", "B", "B", "B"), number = c(2L, 4L, 6L, 8L, 10L)),
        row.names = c(2L, 4L, 6L, 8L, 10L), class = "data.frame"
      )
    )
  )
  expect_equal(
    group_data.frame(df = df, by = "label", keep_by = FALSE),
    list(
      A = structure(
        list(number = c(1L, 3L, 5L, 7L, 9L)),
        row.names = c(1L, 3L, 5L, 7L, 9L),
        class = "data.frame"
      ),
      B = structure(
        list(number = c(2L, 4L, 6L, 8L, 10L)),
        row.names = c(2L, 4L, 6L, 8L, 10L),
        class = "data.frame"
      )
    )
  )
})


test_that("input checks for grouping column work", {
  df <- data.frame("label" = c("A", "B"), "number" = 1:10)
  expect_error(
    group_data.frame(df = df, by = c("label", "number")),
    "Assertion on 'by' failed"
  )
  expect_error(
    group_data.frame(df = df, by = "other"),
    "Assertion on 'by' failed"
  )
})

test_that("rows with a missing value in the grouping column are dropped", {
  df <- data.frame("label" = c("A", NA, "B"), "number" = 1:3)
  groups <- group_data.frame(df = df, by = "label")
  expect_named(groups, c("A", "B"))
  expect_equal(groups$A$number, 1L)
  expect_equal(groups$B$number, 3L)
})

test_that("can group tibble", {
  skip_if_not_installed("tibble")
  df <- tibble::tibble("label" = c("A", "B", "A"), "number" = 1:3)
  groups <- group_data.frame(df = df, by = "label", keep_by = FALSE)
  expect_named(groups, c("A", "B"))
  expect_equal(groups$A$number, c(1L, 3L))
  expect_named(groups$A, "number")
})

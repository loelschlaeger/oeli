test_that("silencing R code works", {
  f <- function() {
    warning("warning")
    message("message")
    cat("cat")
    print("print")
  }
  quiet({
    expect_warning(
      quiet(f(), TRUE, FALSE, FALSE),
      "warning"
    )
    quiet(f(), TRUE, FALSE, TRUE)
    expect_warning(
      quiet(f(), TRUE, TRUE, FALSE),
      "warning"
    )
    quiet(f(), TRUE, TRUE, TRUE)
    expect_warning(
      quiet(f(), FALSE, FALSE, FALSE),
      "warning"
    )
    quiet(f(), FALSE, FALSE, TRUE)
    expect_warning(
      quiet(f(), FALSE, TRUE, FALSE),
      "warning"
    )
    quiet(f(), FALSE, TRUE, TRUE)
  })
})

test_that("silencing R code returns the value and leaves no files", {
  files <- list.files(tempdir(), all.files = TRUE)
  expect_equal(
    quiet({
      cat("cat")
      1 + 1
    }),
    2
  )
  expect_identical(list.files(tempdir(), all.files = TRUE), files)
  expect_error(quiet(stop("error")), "error")
  expect_identical(sink.number(), 0L)
})

test_that("interruption of long evaluations works", {
  foo <- function(x) {
    for (i in 1:10) Sys.sleep(x / 10)
    return(x)
  }
  expect_error(
    timed(foo(0.5), "1"),
    "Assertion on 'seconds' failed: Must be of type 'number', not 'character'."
  )
  expect_equal(
    timed(foo(0.5), 5),
    0.5
  )
  expect_null(
    timed(foo(5), 1, "silent")
  )
  expect_warning(
    timed(foo(5), 1, "warning"),
    "time limit exceeded"
  )
  expect_error(
    timed(foo(5), 1, "error"),
    "time limit exceeded"
  )
})

test_that("errors of the expression are passed on", {
  expect_error(timed(stop("my error"), 5), "my error")
  custom_error <- structure(
    class = c("custom_error", "error", "condition"),
    list(message = "custom", call = NULL)
  )
  caught <- tryCatch(
    timed(stop(custom_error), 5),
    custom_error = function(e) e
  )
  expect_s3_class(caught, "custom_error")
})

test_that("time limits are detected if R does not run in English", {
  skip_if_not(exists("Sys.setLanguage", envir = baseenv()))
  skip_if_not(capabilities("NLS"))
  old_language <- suppressWarnings(Sys.setLanguage("de"))
  on.exit(suppressWarnings(Sys.setLanguage(old_language)), add = TRUE)
  message_english <- "reached elapsed time limit"
  skip_if(
    identical(gettext(message_english, domain = "R"), message_english),
    "no German translations of R available"
  )
  foo <- function(x) {
    for (i in 1:10) Sys.sleep(x / 10)
    return(x)
  }
  expect_null(timed(foo(5), 0.5, "silent"))
  expect_warning(timed(foo(5), 0.5, "warning"), "time limit exceeded")
  expect_error(timed(foo(5), 0.5, "error"), "time limit exceeded")
})

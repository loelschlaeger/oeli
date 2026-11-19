test_that("Hermannslauf data has the documented format", {
  expect_s3_class(hermann, "data.frame")
  expect_identical(dim(hermann), c(54L, 8L))
  expect_named(
    hermann,
    c(
      "edition", "year", "date", "temp", "winner_men", "seconds_men",
      "winner_women", "seconds_women"
    )
  )
  expect_identical(range(hermann$year), c(1972, 2025))
})

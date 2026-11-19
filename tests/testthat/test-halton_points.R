test_that("Halton points can be generated", {
  expect_equal(
    halton_points(n = 5, dim = 3),
    cbind(
      c(1 / 2, 1 / 4, 3 / 4, 1 / 8, 5 / 8),
      c(1 / 3, 2 / 3, 1 / 9, 4 / 9, 7 / 9),
      c(1 / 5, 2 / 5, 3 / 5, 4 / 5, 1 / 25)
    )
  )
  expect_equal(halton_points(n = 3, dim = 2, start = 0)[1, ], c(0, 0))
  expect_equal(
    halton_points(n = 2, dim = 2, start = 4), halton_points(n = 5, dim = 2)[4:5, ]
  )
  expect_identical(dim(halton_points(n = 0, dim = 4)), c(0L, 4L))
  points <- halton_points(n = 100, dim = 50)
  expect_true(all(points > 0 & points < 1))
})

test_that("first prime numbers can be found", {
  expect_equal(first_primes(10), c(2, 3, 5, 7, 11, 13, 17, 19, 23, 29))
  expect_equal(first_primes(1), 2)
  expect_equal(first_primes(1000)[1000], 7919)
})

test_that("input checks for Halton points work", {
  expect_error(halton_points(n = -1, dim = 2), "Input `n` is bad")
  expect_error(halton_points(n = 5, dim = 0), "Input `dim` is bad")
  expect_error(halton_points(n = 5, dim = 2, start = -1), "Input `start` is bad")
})

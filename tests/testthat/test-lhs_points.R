test_that("Latin hypercube sample can be drawn", {
  set.seed(1)
  n <- 20
  points <- lhs_points(n = n, dim = 4)
  expect_identical(dim(points), c(20L, 4L))
  expect_true(all(points >= 0 & points < 1))

  ### each interval contains one point
  cells <- apply(points, 2, function(x) sort(floor(x * n)))
  expect_identical(cells, matrix(as.numeric(0:(n - 1)), n, 4))

  ### sample is random
  expect_false(identical(points, lhs_points(n = n, dim = 4)))
  set.seed(1)
  expect_identical(points, lhs_points(n = n, dim = 4))
  expect_identical(dim(lhs_points(n = 0, dim = 3)), c(0L, 3L))
})

test_that("input checks for Latin hypercube sample work", {
  expect_error(lhs_points(n = -1, dim = 2), "Input `n` is bad")
  expect_error(lhs_points(n = 5, dim = 0), "Input `dim` is bad")
})

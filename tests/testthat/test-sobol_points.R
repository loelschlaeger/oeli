test_that("Sobol direction numbers are complete and valid", {
  expect_length(sobol_direction_numbers, 1110)
  valid <- vapply(sobol_direction_numbers, function(entry) {
    m <- entry[-(1:2)]
    length(m) == entry[1] && all(m %% 2 == 1) && all(m < 2^seq_along(m))
  }, logical(1))
  expect_true(all(valid))

  ### first and last entry of the file by Joe and Kuo
  expect_identical(sobol_direction_numbers[[1]], c(1L, 0L, 1L))
  expect_identical(
    sobol_direction_numbers[[1110]],
    c(13L, 4094L, 1L, 1L, 5L, 15L, 19L, 1L, 7L, 211L, 157L, 603L, 403L, 1387L, 1583L)
  )
})

test_that("Sobol points are evenly distributed", {
  ### each of the 2^m intervals contains one of the first 2^m points
  m <- 6
  points <- sobol_points(n = 2^m, dim = 1111)
  cells <- apply(points, 2, function(x) sort(floor(x * 2^m)))
  expect_identical(cells, matrix(as.numeric(0:(2^m - 1)), 2^m, 1111))

  ### first two dimensions form a net
  points <- sobol_points(n = 2^m, dim = 2)
  for (k in 0:m) {
    cell <- floor(points[, 1] * 2^k) * 2^(m - k) + floor(points[, 2] * 2^(m - k))
    expect_identical(sort(cell), as.numeric(0:(2^m - 1)))
  }

  ### each of the 2^dim subcubes contains one of the first 2^dim points
  dim <- 10
  points <- sobol_points(n = 2^dim, dim = dim)
  cube <- as.vector((points >= 0.5) %*% 2^(0:(dim - 1)))
  expect_identical(sort(cube), as.numeric(0:(2^dim - 1)))
})

test_that("Sobol points can be generated in parts", {
  all_points <- sobol_points(n = 50, dim = 7)
  expect_identical(sobol_points(n = 20, dim = 7, start = 30), all_points[31:50, ])
  expect_identical(sobol_points(n = 1, dim = 7, start = 49), all_points[50, , drop = FALSE])
  expect_identical(dim(sobol_points(n = 0, dim = 7)), c(0L, 7L))
})

test_that("Sobol points can be shifted", {
  plain <- sobol_points(n = 64, dim = 5)
  fixed <- sobol_points(n = 64, dim = 5, shift = "fixed")
  expect_identical(sobol_points(n = 64, dim = 5, shift = "none"), plain)
  expect_identical(sobol_points(n = 64, dim = 5, shift = rep(0, 5)), plain)
  expect_identical(sobol_points(n = 64, dim = 5, shift = "fixed"), fixed)
  expect_false(identical(fixed, plain))
  expect_true(all(fixed >= 0 & fixed < 1))

  ### first point is the shift vector
  golden_ratio <- (sqrt(5) - 1) / 2
  expect_equal(fixed[1, ], (1:5 * golden_ratio) %% 1, tolerance = 1e-8)
  shift <- c(0.1, 0.2, 0.3, 0.4, 0.5)
  expect_equal(sobol_points(n = 1, dim = 5, shift = shift)[1, ], shift, tolerance = 1e-8)

  ### shift keeps the even distribution
  cells <- apply(fixed, 2, function(x) sort(floor(x * 64)))
  expect_identical(cells, matrix(as.numeric(0:63), 64, 5))

  ### shifted points do not lie on a coarse grid
  expect_false(any(fixed * 2^10 == round(fixed * 2^10)))

  ### random shift depends on the seed
  set.seed(1)
  first <- sobol_points(n = 8, dim = 3, shift = "random")
  second <- sobol_points(n = 8, dim = 3, shift = "random")
  set.seed(1)
  third <- sobol_points(n = 8, dim = 3, shift = "random")
  expect_false(identical(first, second))
  expect_identical(first, third)
})

test_that("input checks for Sobol points work", {
  expect_error(sobol_points(n = -1, dim = 2), "Input `n` is bad")
  expect_error(sobol_points(n = 1.5, dim = 2), "Input `n` is bad")
  expect_error(sobol_points(n = 5, dim = 0), "Input `dim` is bad")
  expect_error(sobol_points(n = 5, dim = 1112), "Input `dim` is bad")
  expect_error(sobol_points(n = 5, dim = 2, start = -1), "Input `start` is bad")
  expect_error(sobol_points(n = 5, dim = 2, shift = "other"))
  expect_error(sobol_points(n = 5, dim = 2, shift = 0.5), "Input `shift` is bad")
  expect_error(sobol_points(n = 5, dim = 2, shift = c(0.5, 2)), "Input `shift` is bad")
})

test_that("univariate truncated normal density can be computed", {
  x <- 1.0
  mean <- 0.0
  sd <- 1.0
  point <- 0.0
  factor <- 1000

  density_b <- dtnorm(x, mean, sd, point, FALSE, FALSE)
  density_b_rounded <- round(density_b * factor) / factor
  expect_equal(density_b_rounded, 0.484)

  density_b_log <- dtnorm(x, mean, sd, point, FALSE, TRUE)
  density_b_log_rounded <- round(density_b_log * factor) / factor
  expect_equal(density_b_log_rounded, -0.726)

  density_a <- dtnorm(x, mean, sd, point, TRUE, FALSE)
  density_a_rounded <- round(density_a * factor) / factor
  expect_equal(density_a_rounded, 0)

  density_a_log <- dtnorm(x, mean, sd, point, TRUE, TRUE)
  expect_identical(density_a_log, -Inf)
  expect_equal(
    dtnorm(10, mean, sd, 9, FALSE, TRUE),
    dnorm(10, log = TRUE) - pnorm(9, lower.tail = FALSE, log.p = TRUE)
  )
})

test_that("univariate truncated normal can be drawn", {
  mean <- 0.0
  sd <- 1.0
  point <- 0.0

  draw_tb <- rtnorm(mean = mean, sd = sd, point = point, above = FALSE)
  expect_true(draw_tb > 0.0)

  draw_ta <- rtnorm(mean = mean, sd = sd, point = point, above = TRUE)
  expect_true(draw_ta < 0.0)

  draws <- rtnorm(n = 5, mean = mean, sd = sd, point = 9, above = FALSE)
  expect_length(draws, 5)
  draw_log <- rtnorm(mean = mean, sd = sd, point = 0, above = FALSE, log = TRUE)
  expect_true(draw_log > 1)
})

test_that("univariate doubly truncated normal density can be computed", {
  x_b <- -2.0
  x_m <- 0.0
  x_a <- 2.0
  mean <- 0.0
  sd <- 1.0
  lower <- -1.0
  upper <- 1.0
  factor <- 1000

  density_b <- dttnorm(x_b, mean, sd, lower, upper, FALSE)
  density_b_rounded <- round(density_b * factor) / factor
  expect_equal(density_b_rounded, 0)

  density_b_log <- dttnorm(x_b, mean, sd, lower, upper, TRUE)
  expect_identical(density_b_log, -Inf)

  density_m <- dttnorm(x_m, mean, sd, lower, upper, FALSE)
  density_m_rounded <- round(density_m * factor) / factor
  expect_equal(density_m_rounded, 0.584)

  density_m_log <- dttnorm(x_m, mean, sd, lower, upper, TRUE)
  density_m_log_rounded <- round(density_m_log * factor) / factor
  expect_equal(density_m_log_rounded, -0.537)

  density_a <- dttnorm(x_a, mean, sd, lower, upper, FALSE)
  density_a_rounded <- round(density_a * factor) / factor
  expect_equal(density_a_rounded, 0)

  density_a_log <- dttnorm(x_a, mean, sd, lower, upper, TRUE)
  expect_identical(density_a_log, -Inf)
  expect_equal(
    dttnorm(20.5, mean, sd, 20, 21, TRUE),
    dnorm(20.5, log = TRUE) - log(pnorm(-20) - pnorm(-21))
  )
  expect_equal(dttnorm(0.5, mean, sd, -Inf, Inf), dnorm(0.5))
})

test_that("univariate doubly truncated normal can be drawn", {
  mean <- 0.0
  sd <- 1.0
  lower <- -1.0
  upper <- 1.0

  draw <- rttnorm(mean = mean, sd = sd, lower = lower, upper = upper)
  expect_true(draw > -1.0)
  expect_true(draw < 1.0)

  draws <- rttnorm(n = 4, mean = mean, sd = sd, lower = 39, upper = 40)
  expect_length(draws, 4)
  expect_true(all(draws > 39 & draws < 40))
})

test_that("truncated normal with standard deviation zero is a point mass", {
  ### mean lies in the truncation region
  expect_equal(rtnorm(n = 2, mean = 0, sd = 0, point = -1, above = FALSE), c(0, 0))
  expect_equal(rtnorm(mean = 0, sd = 0, point = 0, above = FALSE), 0)
  expect_equal(rttnorm(mean = 0, sd = 0, lower = -1, upper = 1), 0)

  ### mean lies outside the truncation region
  expect_equal(rtnorm(mean = 0, sd = 0, point = 1, above = FALSE), 1)
  expect_equal(rtnorm(mean = 0, sd = 0, point = -1, above = TRUE), -1)
  expect_equal(rtnorm(mean = 0, sd = 0, point = 1, above = FALSE, log = TRUE), exp(1))
  expect_equal(rttnorm(mean = 0, sd = 0, lower = 1, upper = 2), 1)
  expect_equal(rttnorm(mean = 3, sd = 0, lower = 1, upper = 2), 2)

  ### density is infinite at the point mass and zero elsewhere
  expect_identical(dtnorm(1, mean = 0, sd = 0, point = 1, above = FALSE), Inf)
  expect_identical(dtnorm(0, mean = 0, sd = 0, point = 1, above = FALSE), 0)
  expect_identical(dtnorm(2, mean = 0, sd = 0, point = 1, above = FALSE), 0)
  expect_identical(
    dtnorm(2, mean = 0, sd = 0, point = 1, above = FALSE, log = TRUE), -Inf
  )
  expect_identical(dttnorm(0, mean = 0, sd = 0, lower = -1, upper = 1), Inf)
  expect_identical(dttnorm(0.5, mean = 0, sd = 0, lower = -1, upper = 1), 0)
  expect_identical(dttnorm(1, mean = 0, sd = 0, lower = 1, upper = 2), Inf)
})

test_that("empty truncation regions are rejected", {
  expect_error(
    rtnorm(mean = 0, sd = 1, point = Inf, above = FALSE),
    "Input `point` is bad: Must not be Inf"
  )
  expect_error(
    rtnorm(mean = 0, sd = 1, point = -Inf, above = TRUE),
    "Input `point` is bad: Must not be -Inf"
  )
  expect_error(
    dtnorm(0, mean = 0, sd = 1, point = Inf, above = FALSE),
    "Input `point` is bad: Must not be Inf"
  )
  expect_error(
    rttnorm(mean = 0, sd = 1, lower = Inf, upper = Inf),
    "Input `lower` is bad: Must not be Inf"
  )
  expect_error(
    dttnorm(0, mean = 0, sd = 1, lower = -Inf, upper = -Inf),
    "Input `upper` is bad: Must not be -Inf"
  )
  expect_error(
    rttnorm(mean = 0, sd = 1, lower = 1, upper = 0),
    "Input `upper` is bad"
  )

  ### unbounded truncation region
  expect_length(rtnorm(n = 3, mean = 0, sd = 1, point = -Inf, above = FALSE), 3)
  expect_equal(dtnorm(0.5, mean = 0, sd = 1, point = Inf, above = TRUE), dnorm(0.5))

  ### functions without input checks return NaN
  expect_identical(rtnorm_cpp(0, 1, Inf, FALSE), NaN)
  expect_identical(rtnorm_cpp(0, 1, -Inf, TRUE), NaN)
  expect_identical(rtnorm_cpp(NaN, 1, 0, FALSE), NaN)
  expect_identical(rtnorm_cpp(0, 1, 1e308, FALSE), 1e308)
})

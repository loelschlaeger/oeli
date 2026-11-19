test_that("chunking a vector works", {
  checkmate::expect_list(
    chunk_vector(LETTERS, n = 4), len = 4
  )
  expect_equal(
    chunk_vector(1:12, n = 3, type = 1),
    list("1" = 1:4, "2" = 5:8, "3" = 9:12)
  )
  expect_equal(
    chunk_vector(1:12, n = 3, type = 2),
    list("1" = 1:3, "2" = 4:6, "3" = 7:9, "4" = 10:12)
  )
  expect_error(
    chunk_vector(1:10, n = 4, strict = TRUE),
    "Input `n` is bad: Must be a divisor of 'length(x)'",
    fixed = TRUE
  )
  expect_error(
    chunk_vector(1:10, n = 4, type = 2, strict = TRUE),
    "Input `n` is bad"
  )
  checkmate::expect_list(
    chunk_vector(1:10, n = 5, strict = TRUE), len = 5
  )
})

test_that("chunking a vector works in edge cases", {
  expect_equal(chunk_vector(1:3, n = 1), list("1" = 1:3))
  expect_equal(chunk_vector(7, n = 1), list("1" = 7))
  expect_equal(
    chunk_vector(1:3, n = 1, type = 2),
    list("1" = 1L, "2" = 2L, "3" = 3L)
  )
  expect_length(chunk_vector(integer(), n = 2), 0)
  expect_length(chunk_vector(integer(), n = 1), 0)
  expect_length(chunk_vector(integer(), n = 2, type = 2), 0)

  ### chunk sizes differ by at most one
  for (n in 1:12) {
    sizes <- lengths(chunk_vector(1:12, n = n))
    expect_length(sizes, n)
    expect_lte(diff(range(sizes)), 1)
  }

  ### fewer elements than chunks
  expect_length(chunk_vector(1:2, n = 3), 2)
})

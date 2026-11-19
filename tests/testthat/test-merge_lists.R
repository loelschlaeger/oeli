test_that("lists can be merged", {
  expect_equal(
    merge_lists(list("a" = 1, "b" = 2, "z" = NULL)),
    list(a = 1, b = 2, z = NULL)
  )
  expect_equal(
    merge_lists(list("a" = 1, "b" = 2, "z" = NULL), list()),
    list(a = 1, b = 2, z = NULL)
  )
  expect_equal(
    merge_lists(list("a" = 1, "b" = 2, "z" = NULL), list("b" = 3, "c" = 4)),
    list(a = 1, b = 2, z = NULL, c = 4)
  )
  expect_equal(
    merge_lists(list("a" = 1, "b" = 2), list("b" = 3, "c" = 4, "z" = NULL)),
    list(a = 1, b = 2, c = 4, z = NULL)
  )
  expect_equal(
    merge_lists(list("a" = 1, "b" = 2), list("b" = 3, "c" = 4), list("d" = 5)),
    list(a = 1, b = 2, c = 4, d = 5)
  )
  expect_equal(
    merge_lists(list("a" = 1, "b" = 2), list("b" = 3, "c" = 4), list("z" = NULL)),
    list(a = 1, b = 2, c = 4, z = NULL)
  )
})

test_that("lists can be merged in edge cases", {
  expect_equal(merge_lists(), list())
  expect_equal(merge_lists(list()), list())
  expect_equal(merge_lists(list(), list("a" = 1)), list(a = 1))

  ### first list is decisive (also for NULL)
  expect_equal(
    merge_lists(list("a" = NULL), list("a" = 1)),
    list(a = NULL)
  )
  expect_equal(
    merge_lists(list("a" = list("b" = 1)), list("a" = list("c" = 2))),
    list(a = list(b = 1))
  )
})

test_that("input checks for merging lists work", {
  expect_error(merge_lists(list(1)), "Must have names")
  expect_error(merge_lists(list("a" = 1, "a" = 2)), "Must have unique names")
  expect_error(merge_lists(list("a" = 1), 2), "Must be of type 'list'")
})

test_that("basic Storage example works", {
  my_Storage <- Storage$new()
  checkmate::expect_r6(my_Storage, "Storage")
  my_Storage$
    add(42, c("number", "rational"))$
    add(pi, c("number", "!rational"))$
    add("fear of black cats", c("text", "!rational"))$
    add("wearing a seatbelt", c("text", "rational"))$
    add(mean, "function")
  expect_equal(
    my_Storage$get("rational"),
    list(42, "wearing a seatbelt")
  )
  expect_length(
    my_Storage$get("!rational"),
    2
  )
  expect_equal(
    my_Storage$get(c("text", "!rational")),
    list("fear of black cats")
  )
  expect_length(
    my_Storage$get(ids = 4:5, id_names = TRUE),
    2
  )
  expect_equal(
    my_Storage$get(c("text", "!text")),
    list()
  )
  expect_equal(
    my_Storage$indices(c("text", "!text"), logical = "or"),
    1:5
  )
  expect_equal(
    my_Storage$indices(c("all", "!rational"), logical = "or"),
    1:5
  )
  expect_equal(
    my_Storage$indices(identifier = c("all", "!rational"), logical = "and"),
    2:3
  )
  expect_equal(
    my_Storage$remove(ids = c(2, 4:5), shift_ids = TRUE)$get("all"),
    list(42, "fear of black cats")
  )
})

test_that("NULL can be stored", {
  storage <- Storage$new()
  storage$add(NULL, "empty")$add(1, "number")
  expect_equal(storage$number(), 2)
  expect_equal(storage$get("empty"), list(NULL))
  expect_equal(storage$get("number"), list(1))
})

test_that("removing without a match keeps the storage intact", {
  storage <- Storage$new()
  storage$add(1, "a")$add(2, "a")
  storage$remove("!a")
  expect_equal(storage$get("a"), list(1, 2))
  expect_equal(storage$indices("a"), 1:2)

  ### ids without an element are ignored
  storage$remove(ids = 7)
  expect_equal(storage$number(), 2)
  expect_equal(storage$get("all"), list(1, 2))
})

test_that("removing with and without shifting ids works", {
  storage <- Storage$new()
  storage$add(1, "a")$add(2, "b")$add(3, "a")
  storage$remove(ids = 1, shift_ids = FALSE)
  expect_equal(storage$get(ids = 1:3), list(NULL, 2, 3))
  expect_equal(storage$indices("a"), 3L)
  storage$remove(ids = 1, shift_ids = TRUE)
  expect_equal(storage$get("all"), list(2, 3))
  expect_equal(storage$indices("a"), 2L)
})

test_that("default for missing identifiers can be set per element", {
  storage <- Storage$new()
  storage$add(1, "a")
  storage$add(2, "b", missing_identifier = FALSE)
  expect_equal(storage$get("!a"), list(2))
  expect_equal(storage$get("!b"), list(1))

  ### global default applies otherwise
  storage <- Storage$new()
  storage$add(1, "a")$add(2, "b")
  expect_equal(storage$get("!a"), list())
  storage <- Storage$new()
  storage$missing_identifier <- FALSE
  storage$add(1, "a")$add(2, "b")
  expect_equal(storage$get("!a"), list(2))
})

test_that("unknown identifiers are reported correctly", {
  storage <- Storage$new()
  storage$add(1, "number")$add("text", "!number")
  expect_warning(
    expect_warning(
      out <- storage$get(c("number", "!number", "unknown"), logical = "or"),
      "I do not know the identifier(s) 'unknown'.",
      fixed = TRUE
    ),
    "I will ignore them"
  )
  expect_equal(out, list(1, "text"))
  storage$hide_warnings <- TRUE
  expect_silent(out <- storage$get("unknown"))
  expect_equal(out, list())
  expect_error(storage$hide_warnings <- NA, "Assertion on 'value' failed")
})

test_that("input checks for identifiers work", {
  storage <- Storage$new()
  expect_error(storage$add(1, ""), "an identifier must not be empty")
  expect_error(storage$add(1, "!"), "an identifier must not be empty")
  expect_error(storage$add(1, "all"), "the identifier \"all\" is reserved")
  expect_error(storage$add(1), "please specify at least one entry")
  expect_error(storage$add(), "please specify the object")
  expect_error(storage$get("!all"), "the identifier \"all\" cannot be negated")
  expect_equal(storage$number(), 0)
  expect_identical(storage$identifier, character())
})

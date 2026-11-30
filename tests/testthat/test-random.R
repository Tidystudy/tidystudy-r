# Tests the random values. They come from the operating system (ADR-0030, ADR-0054).
# These tests cannot show that the bytes are unpredictable. They show the
# shape of the result and that R's own random numbers stay as they are.

test_that("random_bytes returns the number of bytes asked for", {
  for (n in c(1L, 32L, 1000L)) {
    bytes <- random_bytes(n)
    expect_type(bytes, "raw")
    expect_length(bytes, n)
    expect_null(attributes(bytes))
  }
  expect_length(random_bytes(32), 32L)
})

test_that("random_bytes refuses a number that is not a count of at least 1", {
  for (n in list(0L, -1L, 1.5, NA_integer_, "32", c(16L, 16L), NULL)) {
    expect_error(random_bytes(n), "number of random bytes")
  }
})

test_that("a random value is 32 bytes and differs each time", {
  values <- replicate(100, random_value(), simplify = FALSE)
  expect_true(all(lengths(values) == 32L))
  expect_true(all(vapply(values, is.raw, logical(1))))
  expect_identical(anyDuplicated(values), 0L)
})

test_that("random bytes leave R's random numbers unchanged", {
  set.seed(1)
  expected <- runif(3)

  set.seed(1)
  seed_before <- .Random.seed
  random_value()
  random_bytes(1000L)
  expect_identical(.Random.seed, seed_before)
  expect_identical(runif(3), expected)
})

test_that("a fetch takes its random values from the operating system by default", {
  cells <- list(
    list(case = "A", variable = "q1", kind = "text", value = "yes"),
    list(case = "A", variable = "q2", kind = "none"),
    list(case = "B", variable = "q1", kind = "text", value = "no")
  )

  set.seed(1)
  seed_before <- .Random.seed
  first <- record_fetch(record_new(), "survey", cells)[["record"]]
  expect_identical(.Random.seed, seed_before)

  # Two cases and two variables give four cells: the fetch fills the grid.
  values <- first[["random_value"]]
  expect_length(values, 4L)
  expect_true(all(lengths(values) == 32L))
  expect_identical(anyDuplicated(values), 0L)

  # The same cells in a second record get other random values and therefore
  # other leaf hashes.
  second <- record_fetch(record_new(), "survey", cells)[["record"]]
  expect_false(identical(first[["leaf_hashes"]], second[["leaf_hashes"]]))
  for (index in 0:3) {
    leaf <- record_cell(first, index)
    value <- if (leaf[["kind"]] == "text") leaf[["value"]] else NULL
    expect_identical(
      leaf_hash(values[[index + 1L]], "survey", leaf[["case"]], leaf[["variable"]], leaf[["kind"]], value),
      first[["leaf_hashes"]][[index + 1L]]
    )
  }
})

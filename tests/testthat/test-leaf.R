# Tests the hash of one value (specification, section 3). The leaf input and the
# leaf hash match the test vectors. A random value of the wrong length, a kind
# that does not fit the value and a text that is not valid UTF-8 are refused.

test_that("leaf input and leaf hash match the vectors", {
  for (v in read_vectors("leaf.json")) {
    random_value <- hex_to_raw(v[["random_value"]])
    input <- leaf_input(random_value, v[["source"]], v[["case"]], v[["variable"]],
                        v[["kind"]], v[["value"]])
    hash <- leaf_hash(random_value, v[["source"]], v[["case"]], v[["variable"]],
                      v[["kind"]], v[["value"]])
    expect_identical(raw_to_hex(input), v[["leaf_input"]], info = v[["id"]])
    expect_identical(raw_to_hex(hash), v[["leaf_hash"]], info = v[["id"]])
  }
})

test_that("a random value that does not have 32 bytes is refused", {
  expect_error(leaf_hash(raw(31), "survey-1", "17", "age", "text", "34"), "32 bytes")
  expect_error(leaf_hash(raw(33), "survey-1", "17", "age", "text", "34"), "32 bytes")
})

test_that("the kind must fit the value", {
  random_value <- as.raw(0:31)
  expect_error(leaf_hash(random_value, "survey-1", "17", "age", "text", NULL), "kind")
  expect_error(leaf_hash(random_value, "survey-1", "17", "age", "none", ""), "kind")
  expect_error(leaf_hash(random_value, "survey-1", "17", "age", "number", "34"), "kind")
})

test_that("a text that is not valid is refused", {
  random_value <- as.raw(0:31)
  expect_error(leaf_hash(random_value, "survey-1", "17", "age", "text", NA_character_), "text")
  expect_error(leaf_hash(random_value, "survey-1", "17", "age", "text", c("a", "b")), "text")
  expect_error(leaf_hash(random_value, "survey-1", "17", "age", "text", 34), "text")
  not_utf8 <- rawToChar(as.raw(c(0x63, 0x61, 0x66, 0xe9)))
  expect_error(leaf_hash(random_value, "survey-1", "17", "age", "text", not_utf8), "text")
})

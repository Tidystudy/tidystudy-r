# Tests the Merkle tree (specification, section 4). The root hash matches the
# test vectors. Leaf hashes of the wrong length or type are refused.

test_that("the root hash matches the vectors", {
  for (v in read_vectors("tree.json")) {
    leaf_hashes <- lapply(v[["leaf_hashes"]], hex_to_raw)
    expect_identical(length(leaf_hashes), as.integer(v[["tree_size"]]), info = v[["id"]])
    expect_identical(raw_to_hex(root_hash(leaf_hashes)), v[["root_hash"]], info = v[["id"]])
  }
})

test_that("a leaf hash that does not have 32 bytes is refused", {
  expect_error(root_hash(list(raw(31))), "32 bytes")
  expect_error(root_hash(list(raw(32), "not raw")), "32 bytes")
})

test_that("only a list of leaf hashes is accepted", {
  for (leaf_hashes in list(NULL, raw(32), character(0))) {
    expect_error(root_hash(leaf_hashes), "list", info = deparse(leaf_hashes))
  }
})

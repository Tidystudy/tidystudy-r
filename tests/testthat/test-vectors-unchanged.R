# Tests that the copy of the test vectors in vectors/ is unchanged. Each file must
# match its SHA-256 sum in vectors/SOURCE, so the copy cannot be edited by hand.

test_that("the copy of the test vectors is unchanged", {
  lines <- readLines(test_path("vectors", "SOURCE"), encoding = "UTF-8")
  entries <- lines[grepl("^[0-9a-f]{64}  ", lines)]
  expected <- stats::setNames(substr(entries, 1, 64), substring(entries, 67))

  files <- sort(list.files(test_path("vectors"), pattern = "\\.json$"))
  expect_identical(sort(names(expected)), files)

  for (file in files) {
    actual <- unname(tools::sha256sum(test_path("vectors", file)))
    expect_identical(actual, expected[[file]], info = file)
  }
})

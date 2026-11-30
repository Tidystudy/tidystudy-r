# Tests the check of a part (specification, section 8). Parts are valid or not
# valid as the test vectors say, and a part that is not valid comes with a reason.
# One changed bit in a hash or random value, or a changed text or kind, makes a
# part not valid. A part that is not well formed is reported, not an error.

first_part <- function() {
  part_from_test_json(read_vectors("part.json")[[1]][["part"]])
}

test_that("parts are valid or not valid as the vectors say", {
  for (v in read_vectors("part.json")) {
    part <- part_from_test_json(v[["part"]])
    valid <- !is.null(part) && part_check(part)[["valid"]]
    expect_identical(valid, v[["valid"]], info = paste(v[["id"]], v[["note"]]))
  }
})

test_that("a part that is not valid comes with a reason", {
  for (v in read_vectors("part.json")) {
    part <- part_from_test_json(v[["part"]])
    if (is.null(part)) next
    result <- part_check(part)
    expect_type(result[["reason"]], "character")
    expect_identical(nzchar(result[["reason"]]), !result[["valid"]], info = v[["id"]])
  }
})

test_that("the first vector is a valid part before it is broken below", {
  expect_true(part_check(first_part())[["valid"]])
})

test_that("a part that is not well formed is not valid, and the check does not stop", {
  good <- first_part()
  cell <- good[["shared_cells"]][[1]]
  with_cell <- function(...) replace(good, "shared_cells", list(list(utils::modifyList(cell, list(...)))))
  without <- function(field) good[setdiff(names(good), field)]

  broken <- list(
    "not a list" = "part",
    "an empty list" = list(),
    "no tree size" = without("tree_size"),
    "tree size as text" = replace(good, "tree_size", list("25")),
    "tree size NA" = replace(good, "tree_size", list(NA_integer_)),
    "tree size with a fraction" = replace(good, "tree_size", list(2.5)),
    "two tree sizes" = c(good, list(tree_size = 999)),
    "no root hash" = without("root_hash"),
    "root hash as text" = replace(good, "root_hash", list("abc")),
    "no leaf hashes" = without("leaf_hashes"),
    "leaf hashes not a list" = replace(good, "leaf_hashes", list(good[["leaf_hashes"]][[1]])),
    "no shared cells" = without("shared_cells"),
    "shared cells not a list" = replace(good, "shared_cells", list("cells")),
    "a shared cell that is empty" = replace(good, "shared_cells", list(list(list()))),
    "a shared cell that is not a list" = replace(good, "shared_cells", list(list("cell"))),
    "index with a fraction" = with_cell(index = 1.5),
    "index NA" = with_cell(index = NA_integer_),
    "index as text" = with_cell(index = "1"),
    "random value as text" = with_cell(random_value = "abc"),
    "value NA" = with_cell(value = NA_character_),
    "case as a number" = with_cell(case = 1),
    "earlier states not a list" = replace(good, "earlier_states", list("states")),
    "an earlier state without a root hash" =
      replace(good, "earlier_states", list(list(list(tree_size = 1)))),
    "an earlier state with a tree size as text" =
      replace(good, "earlier_states", list(list(list(tree_size = "1", root_hash = raw(32)))))
  )
  for (name in names(broken)) {
    result <- part_check(broken[[name]])
    expect_false(result[["valid"]], info = name)
    # The reason must come from a check, not from a mistake in the code.
    expect_false(grepl("could not find|not found|subscript|argument", result[["reason"]]), info = name)
  }
})

test_that("a part without earlier states is valid", {
  good <- first_part()
  expect_true(part_check(good[setdiff(names(good), "earlier_states")])[["valid"]])
})

test_that("an index may be an integer or a whole double", {
  good <- first_part()
  as_double <- good
  as_double[["shared_cells"]] <- lapply(good[["shared_cells"]], function(cell) {
    cell[["index"]] <- as.numeric(cell[["index"]])
    cell
  })
  expect_true(part_check(as_double)[["valid"]])
  # The same index once as an integer and once as a double is still twice.
  twice <- good
  twice[["shared_cells"]] <- c(good[["shared_cells"]], as_double[["shared_cells"]][1])
  expect_false(part_check(twice)[["valid"]])
})

test_that("the test helper refuses JSON that does not follow the layout", {
  json <- read_vectors("part.json")[[1]][["part"]]
  expect_false(is.null(part_from_test_json(json)))
  none_at <- which(vapply(json[["shared_cells"]], function(cell) cell[["kind"]] == "none", logical(1)))[[1]]

  variants <- list(
    "tree size written as 25.0" = replace(json, "tree_size", list(as.numeric(json[["tree_size"]]))),
    "leaf hashes as one string" = replace(json, "leaf_hashes", list(json[["leaf_hashes"]][[1]])),
    "shared cells as an object" = replace(json, "shared_cells", list(list(a = json[["shared_cells"]][[1]]))),
    "an extra key in the part" = c(json, list(extra = 1L)),
    "an extra key in a cell" = {
      x <- json
      x[["shared_cells"]][[1]][["extra"]] <- 1L
      x
    },
    "the key value with null for the kind none" = {
      x <- json
      x[["shared_cells"]][[none_at]]["value"] <- list(NULL)
      x
    },
    "an upper-case random value" = {
      x <- json
      x[["shared_cells"]][[1]][["random_value"]] <- toupper(x[["shared_cells"]][[1]][["random_value"]])
      x
    }
  )
  for (name in names(variants)) {
    expect_null(part_from_test_json(variants[[name]]), info = name)
  }
})

# Every valid part of the vectors, with its id.
valid_parts <- function() {
  vectors <- Filter(function(v) isTRUE(v[["valid"]]), read_vectors("part.json"))
  parts <- lapply(vectors, function(v) part_from_test_json(v[["part"]]))
  names(parts) <- vapply(vectors, function(v) v[["id"]], "")
  parts
}

# The bytes with one bit of the byte at `position` changed.
flip <- function(bytes, position) {
  bytes[[position]] <- xor(bytes[[position]], as.raw(1L))
  bytes
}

expect_not_valid <- function(part, info) {
  result <- part_check(part)
  expect_false(result[["valid"]], info = info)
  expect_false(startsWith(result[["reason"]], "the check failed"), info = info)
}

test_that("one changed bit in any byte of any hash or random value makes a part not valid", {
  parts <- valid_parts()
  expect_gte(length(parts), 5L)
  for (id in names(parts)) {
    good <- parts[[id]]
    expect_true(part_check(good)[["valid"]], info = id)
    # A changed leaf hash costs a whole tree. To keep the test short, every
    # byte of every leaf hash is tried in the first part only, and the first
    # and the last byte in the others.
    leaf_positions <- if (identical(id, names(parts)[[1]])) 1:32 else c(1L, 32L)
    for (position in 1:32) {
      part <- good
      part[["root_hash"]] <- flip(good[["root_hash"]], position)
      expect_not_valid(part, paste(id, "root hash, byte", position))

      for (i in if (position %in% leaf_positions) seq_along(good[["leaf_hashes"]])) {
        part <- good
        part[["leaf_hashes"]][[i]] <- flip(good[["leaf_hashes"]][[i]], position)
        expect_not_valid(part, paste(id, "leaf hash", i, "byte", position))
      }
      for (i in seq_along(good[["shared_cells"]])) {
        part <- good
        part[["shared_cells"]][[i]][["random_value"]] <-
          flip(good[["shared_cells"]][[i]][["random_value"]], position)
        expect_not_valid(part, paste(id, "random value of cell", i, "byte", position))
      }
      for (i in seq_along(good[["earlier_states"]])) {
        part <- good
        part[["earlier_states"]][[i]][["root_hash"]] <-
          flip(good[["earlier_states"]][[i]][["root_hash"]], position)
        expect_not_valid(part, paste(id, "earlier state", i, "byte", position))
      }
    }
  }
})

test_that("a changed text or kind in a shared cell makes a part not valid", {
  parts <- valid_parts()
  for (id in names(parts)) {
    good <- parts[[id]]
    for (i in seq_along(good[["shared_cells"]])) {
      cell <- good[["shared_cells"]][[i]]
      fields <- intersect(c("source", "case", "variable", "value"), names(cell)[!vapply(cell, is.null, NA)])
      for (field in fields) {
        part <- good
        part[["shared_cells"]][[i]][[field]] <- paste0(cell[[field]], "x")
        expect_not_valid(part, paste(id, "cell", i, field))
      }
      part <- good
      if (identical(cell[["kind"]], "text")) {
        part[["shared_cells"]][[i]][["kind"]] <- "none"
        part[["shared_cells"]][[i]]["value"] <- list(NULL)
      } else {
        part[["shared_cells"]][[i]][["kind"]] <- "text"
        part[["shared_cells"]][[i]][["value"]] <- ""
      }
      expect_not_valid(part, paste(id, "cell", i, "kind"))
    }
  }
})

test_that("a mistake in the code does not look like a part that is not well formed", {
  local_mocked_bindings(leaf_hash = function(...) stop("boom"))
  result <- part_check(first_part())
  expect_false(result[["valid"]])
  expect_identical(result[["reason"]], "the check failed: boom")
})

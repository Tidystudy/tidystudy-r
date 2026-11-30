# Tests the record (specification, sections 5 to 7). A fetch adds only new and
# changed cells. A withdrawal deletes the kind, the value and the random value of
# its case and keeps the hashes. Input that breaks a rule stops with an error, and
# a mistake in the code is not mistaken for refused input.

cell <- function(case, variable, value = NULL) {
  if (is.null(value)) {
    list(case = case, variable = variable, kind = "none")
  } else {
    list(case = case, variable = variable, kind = "text", value = value)
  }
}

# A source of random values for tests. `count()` says how often it was asked.
counting_random <- function() {
  count <- 0L
  next_random <- function() {
    count <<- count + 1L
    as.raw(rep(count %% 256L, 32))
  }
  attr(next_random, "count") <- function() count
  next_random
}

# The same text, marked as plain bytes. R then treats it as another string,
# although its UTF-8 bytes are the same.
bytes_marked <- function(text) {
  text <- enc2utf8(text)
  Encoding(text) <- "bytes"
  text
}

test_that("a record follows the steps of the vector", {
  vector <- read_vectors("record.json")[[1]]
  record <- record_new()
  expect_identical(record_state(record)[["tree_size"]], 0L)

  for (step in vector[["steps"]]) {
    info <- step[["note"]]
    expect <- step[["expect"]]
    before <- record

    if (step[["step"]] %in% c("fetch", "import")) {
      result <- tryCatch(
        record_fetch(record, step[["source"]], step[["cells"]],
                     random_values_from(step[["random_values"]])),
        tidystudy_refused = function(e) NULL
      )
      if (isTRUE(expect[["refused"]])) {
        expect_null(result, info = info)
      } else {
        expect_false(is.null(result), info = info)
        record <- result[["record"]]
        new_leaves <- lapply(result[["new_indexes"]], function(index) {
          leaf <- record_cell(record, index)
          out <- list(index = index, case = leaf[["case"]], variable = leaf[["variable"]],
                      kind = leaf[["kind"]])
          if (identical(leaf[["kind"]], "text")) out[["value"]] <- leaf[["value"]]
          out[["leaf_hash"]] <- raw_to_hex(record[["leaf_hashes"]][[index + 1L]])
          out
        })
        expect_identical(new_leaves, expect[["new_leaves"]], info = info)
      }
    } else {
      result <- record_withdraw(record, step[["source"]], step[["case"]])
      record <- result[["record"]]
      expect_identical(as.list(result[["deleted_indexes"]]), expect[["deleted_indexes"]], info = info)
      # A withdrawal never changes a leaf hash.
      expect_identical(record[["leaf_hashes"]], before[["leaf_hashes"]], info = info)
    }

    state <- record_state(record)
    expect_identical(state[["tree_size"]], expect[["tree_size"]], info = info)
    expect_identical(raw_to_hex(state[["root_hash"]]), expect[["root_hash"]], info = info)
  }

  final <- vapply(record[["leaf_hashes"]], raw_to_hex, "")
  expect_identical(as.list(final), vector[["final_leaf_hashes"]])
})

test_that("a refused fetch asks for no random value and returns nothing", {
  random <- counting_random()
  record <- record_fetch(record_new(), "survey-1", list(cell("1", "age", "34")), random)[["record"]]
  asked <- attr(random, "count")()

  refused <- list(
    "the same case and variable twice" = list(cell("2", "age", "19"), cell("2", "age", "20")),
    "the kind none with a value" = list(list(case = "2", variable = "age", kind = "none", value = "19")),
    "the kind text without a value" = list(list(case = "2", variable = "age", kind = "text")),
    "an unknown kind" = list(list(case = "2", variable = "age", kind = "number", value = "19")),
    "a value that is not a text" = list(list(case = "2", variable = "age", kind = "text", value = NA_character_)),
    "a case that is not a text" = list(list(case = 2, variable = "age", kind = "text", value = "19")),
    "a field that the specification does not know" =
      list(list(case = "2", variable = "age", kind = "text", value = "19", source = "diary-1")),
    "a valid cell next to a cell that is not valid" =
      list(cell("3", "age", "50"), list(case = "2", variable = "age", kind = "text"))
  )
  for (name in names(refused)) {
    expect_error(record_fetch(record, "survey-1", refused[[name]], random),
                 class = "tidystudy_refused", info = name)
  }
  expect_error(record_fetch(record, NA_character_, list(cell("2", "age", "19")), random),
               class = "tidystudy_refused")

  expect_identical(attr(random, "count")(), asked)
})

# next_random is not input from a user. A wrong one is a mistake in the code
# that calls record_fetch(), so the fetch stops with an error. It is not
# refused, and it is not reported as input that is not valid.
expect_mistake_in_code <- function(expr, pattern, info = NULL) {
  condition <- tryCatch({
    expr
    NULL
  }, error = function(e) e)
  expect_s3_class(condition, "error")
  if (!inherits(condition, "error")) {
    return(invisible(NULL))
  }
  expect_match(conditionMessage(condition), pattern, info = info)
  expect_false(inherits(condition, "tidystudy_refused"), info = info)
  expect_false(inherits(condition, "tidystudy_not_valid"), info = info)
}

test_that("a fetch stops if next_random is not a function, also without new cells", {
  for (next_random in list(NULL, raw(32), "random_value")) {
    info <- deparse(next_random)
    expect_mistake_in_code(
      record_fetch(record_new(), "survey-1", list(cell("1", "age", "34")), next_random),
      "function", info = info
    )
    expect_mistake_in_code(record_fetch(record_new(), "survey-1", list(), next_random),
                           "function", info = info)
  }
})

test_that("a random value that is not a raw vector of 32 bytes stops the fetch", {
  wrong <- list(
    "31 bytes" = function() raw(31),
    "33 bytes" = function() raw(33),
    "nothing" = function() NULL,
    "32 texts" = function() rep("00", 32),
    "32 integers" = function() rep(0L, 32)
  )
  for (name in names(wrong)) {
    expect_mistake_in_code(
      record_fetch(record_new(), "survey-1", list(cell("1", "age", "34")), wrong[[name]]),
      "32 bytes", info = name
    )
  }
})

test_that("a random value that is used twice in a record stops the fetch", {
  # Specification, section 3: a random value must not be reused.
  same <- function() as.raw(rep(7L, 32))
  expect_mistake_in_code(
    record_fetch(record_new(), "survey-1", list(cell("1", "age", "34"), cell("2", "age", "19")), same),
    "random value"
  )

  # A second source of random values that starts again with the same value.
  record <- record_fetch(record_new(), "survey-1", list(cell("1", "age", "34")),
                         counting_random())[["record"]]
  expect_mistake_in_code(
    record_fetch(record, "survey-1", list(cell("2", "age", "19")), counting_random()),
    "random value"
  )
})

test_that("only a record is accepted as a record", {
  expect_error(record_fetch(NULL, "survey-1", list(cell("1", "age", "34")), counting_random()),
               "record")
  expect_error(record_state(list()), "record")
  expect_error(record_withdraw("no record", "survey-1", "1"), "record")
})

test_that("the same values in another source are new cells", {
  random <- counting_random()
  record <- record_fetch(record_new(), "survey-1", list(cell("1", "age", "34")), random)[["record"]]
  result <- record_fetch(record, "diary-1", list(cell("1", "age", "34")), random)
  expect_identical(result[["new_indexes"]], 1L)
})

test_that("an unchanged cell is not recorded again, whatever its encoding mark or names", {
  random <- counting_random()
  record <- record_fetch(record_new(), "survey-1",
                         list(cell("\u00e91", "note", "caf\u00e9")), random)[["record"]]

  marked <- list(cell(bytes_marked("\u00e91"), bytes_marked("note"), bytes_marked("caf\u00e9")))
  expect_identical(record_fetch(record, bytes_marked("survey-1"), marked, random)[["new_indexes"]],
                   integer(0))

  named <- list(cell(c(a = "\u00e91"), c(b = "note"), c(c = "caf\u00e9")))
  expect_identical(record_fetch(record, "survey-1", named, random)[["new_indexes"]], integer(0))

  latin1 <- iconv("caf\u00e9", "UTF-8", "latin1")
  expect_identical(Encoding(latin1), "latin1")
  expect_identical(
    record_fetch(record, "survey-1", list(cell("\u00e91", "note", latin1)), random)[["new_indexes"]],
    integer(0)
  )
})

test_that("the same case and variable twice is refused, whatever the encoding mark", {
  cells <- list(cell("\u00e91", "note", "a"), cell(bytes_marked("\u00e91"), "note", "b"))
  expect_error(record_fetch(record_new(), "survey-1", cells, counting_random()),
               class = "tidystudy_refused")
})

test_that("a value that changes back is recorded again", {
  random <- counting_random()
  record <- record_fetch(record_new(), "survey-1", list(cell("1", "age", "34")), random)[["record"]]
  record <- record_fetch(record, "survey-1", list(cell("1", "age", "35")), random)[["record"]]
  result <- record_fetch(record, "survey-1", list(cell("1", "age", "34")), random)
  expect_identical(result[["new_indexes"]], 2L)
})

test_that("a withdrawal only touches its own source and case", {
  random <- counting_random()
  record <- record_fetch(record_new(), "survey-1",
                         list(cell("1", "age", "34"), cell("2", "age", "19")), random)[["record"]]
  record <- record_fetch(record, "diary-1", list(cell("1", "mood", "7")), random)[["record"]]

  result <- record_withdraw(record, "survey-1", "1")
  expect_identical(result[["deleted_indexes"]], 0L)
  expect_identical(record_cell(result[["record"]], 1L)[["value"]], "19")
  expect_identical(record_cell(result[["record"]], 2L)[["value"]], "7")
})

test_that("a withdrawal deletes the kind, the value and the random value", {
  random <- counting_random()
  record <- record_fetch(record_new(), "survey-1",
                         list(cell("1", "age", "34"), cell("1", "note")), random)[["record"]]
  before <- record_cell(record, 0L)
  expect_identical(before[["value"]], "34")
  expect_length(before[["random_value"]], 32L)

  record <- record_withdraw(record, "survey-1", "1")[["record"]]
  for (index in 0:1) {
    leaf <- record_cell(record, index)
    expect_true(leaf[["deleted"]])
    expect_null(leaf[["kind"]])
    expect_null(leaf[["value"]])
    expect_null(leaf[["random_value"]])
  }
  # Nothing of the answer is left anywhere in the record.
  expect_false(any(grepl("34", unlist(record[setdiff(names(record), "leaf_hashes")]), fixed = TRUE)))
})

test_that("a withdrawal finds its case whatever the encoding mark", {
  random <- counting_random()
  record <- record_fetch(record_new(), "survey-\u00e4",
                         list(cell("\u00e91", "age", "34")), random)[["record"]]
  result <- record_withdraw(record, bytes_marked("survey-\u00e4"), bytes_marked("\u00e91"))
  expect_identical(result[["deleted_indexes"]], 0L)
})

test_that("a withdrawal is refused unless its source and case are texts", {
  record <- record_fetch(record_new(), "survey-1", list(cell("1", "age", "34")),
                         counting_random())[["record"]]
  expect_error(record_withdraw(record, "survey-1", NA_character_), "text", class = "tidystudy_refused")
  expect_error(record_withdraw(record, "survey-1", 1), "text", class = "tidystudy_refused")
  expect_error(record_withdraw(record, c("a", "b"), "1"), "text", class = "tidystudy_refused")
})

# The specification, version 0, does not say what a later fetch does with a
# withdrawn case that the source still delivers. Until that is decided, the
# package refuses such a fetch, so that it never records a withdrawn case
# again without anyone noticing.
test_that("a fetch that delivers a withdrawn case is refused for now", {
  random <- counting_random()
  record <- record_fetch(record_new(), "survey-\u00e4",
                         list(cell("1", "age", "34"), cell("2", "age", "19")), random)[["record"]]
  record <- record_withdraw(record, "survey-\u00e4", "1")[["record"]]

  expect_error(record_fetch(record, "survey-\u00e4", list(cell("1", "age", "34")), random),
               class = "tidystudy_refused")
  expect_error(record_fetch(record, bytes_marked("survey-\u00e4"), list(cell("1", "age", "34")), random),
               class = "tidystudy_refused")
  # Other cases of the same source are still recorded.
  result <- record_fetch(record, "survey-\u00e4", list(cell("2", "age", "20")), random)
  expect_identical(result[["new_indexes"]], 2L)
  # The same case number in another source is another case.
  result <- record_fetch(record, "diary-1", list(cell("1", "age", "34")), random)
  expect_identical(result[["new_indexes"]], 2L)
})

# A record with four leaves for the tests of the checks below, in this order:
# 1/age (text), 1/note (none), 2/age (text), 2/note (text).
four_leaves <- function() {
  cells <- list(cell("1", "age", "34"), cell("1", "note"), cell("2", "age", "19"),
                cell("2", "note", "late"))
  record_fetch(record_new(), "survey-1", cells, counting_random())[["record"]]
}

test_that("record_cell accepts only an index inside the record", {
  record <- four_leaves()
  expect_identical(record_cell(record, 0L)[["case"]], "1")
  expect_identical(record_cell(record, 3)[["variable"]], "note")

  for (index in list(1.5, -1L, 4L, NA_integer_, "1", c(0L, 1L), NULL)) {
    expect_error(record_cell(record, index), "index", info = deparse(index))
  }
  expect_error(record_cell(record_new(), 0L), "index")
})

test_that("a record that breaks a rule of its columns is not accepted", {
  good <- four_leaves()
  withdrawn <- record_withdraw(good, "survey-1", "2")[["record"]]
  expect_identical(which(withdrawn[["deleted"]]), c(3L, 4L))
  expect_identical(which(good[["kind"]] == "none"), 2L)
  change <- function(record, column, position, value) {
    record[[column]][position] <- value
    record
  }

  broken <- list(
    "a leaf hash of 31 bytes" = change(good, "leaf_hashes", 1L, list(raw(31))),
    "a leaf hash that is a text" = change(good, "leaf_hashes", 1L, list("abc")),
    "a source that is missing" = change(good, "source", 1L, NA_character_),
    "a case that is missing" = change(good, "case", 1L, NA_character_),
    "a variable that is missing" = change(good, "variable", 1L, NA_character_),
    "an unknown kind" = change(good, "kind", 1L, "number"),
    "the kind text without a value" = change(good, "value", 1L, NA_character_),
    "the kind none with a value" = change(good, "value", 2L, "x"),
    "a random value of 31 bytes" = change(good, "random_value", 1L, list(raw(31))),
    "a leaf that is not deleted and has no random value" = change(good, "random_value", 1L, list(NULL)),
    "a leaf that is not deleted and has no kind" = change(good, "kind", 1L, NA_character_),
    "a deleted leaf with a kind" = change(withdrawn, "kind", 3L, "text"),
    "a deleted leaf with a value" = change(withdrawn, "value", 3L, "19"),
    "a deleted leaf with a random value" = change(withdrawn, "random_value", 3L, list(raw(32))),
    "a deleted mark that is missing" = change(good, "deleted", 1L, NA),
    "a deleted mark that is a text" = replace(good, "deleted", list(rep("no", 4))),
    "columns in another order" = good[rev(names(good))],
    "columns of different length" = replace(good, "case", list(c("1", "1")))
  )
  expect_silent(record_state(good))
  expect_silent(record_state(withdrawn))
  for (name in names(broken)) {
    expect_error(record_state(broken[[name]]), "not a record", info = name)
    expect_error(record_cell(broken[[name]], 0L), "not a record", info = name)
  }
})

test_that("a fetch stops if its own result is not a record", {
  # A mistake in the code must not leave a broken record behind. Here the leaf
  # hash is replaced by a function that returns 31 bytes.
  local_mocked_bindings(leaf_hash = function(...) raw(31))
  expect_error(
    record_fetch(record_new(), "survey-1", list(cell("1", "age", "34")), counting_random()),
    "not a record"
  )
})

test_that("a mistake in the code is not a refused fetch", {
  local_mocked_bindings(as_text = function(...) stop("boom"))
  condition <- tryCatch(
    record_fetch(record_new(), "survey-1", list(cell("1", "age", "34")), counting_random()),
    error = function(e) e
  )
  expect_s3_class(condition, "error")
  expect_identical(conditionMessage(condition), "boom")
  expect_false(inherits(condition, "tidystudy_refused"))
})

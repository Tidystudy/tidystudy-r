# Reads the vectors of one file in tests/testthat/vectors/.
# The files are a copy of the test vectors of the specification.
read_vectors <- function(file) {
  path <- testthat::test_path("vectors", file)
  jsonlite::fromJSON(path, simplifyVector = FALSE)[["vectors"]]
}

# A function that hands out the given random values one by one.
# The vectors fix the random values, so the tests must supply them.
random_values_from <- function(hex_values) {
  position <- 0L
  function() {
    position <<- position + 1L
    if (position > length(hex_values)) {
      stop("the test asked for more random values than the vector has")
    }
    hex_to_raw(hex_values[[position]])
  }
}

# Turns a part in the JSON layout of the test vectors into the list that
# part_check() takes. Returns NULL if the JSON does not follow the layout of
# vectors/README.md in the specification: a byte string that is not lowercase
# hexadecimal, a field of the wrong JSON type, or a key that the layout does
# not know. The vectors count such a part as not valid.
#
# The helper checks the layout only. Lengths, indexes, kinds and hashes are
# left to part_check().
part_from_test_json <- function(json) {
  json_integer <- function(x) {
    stopifnot(is.integer(x), length(x) == 1L, !is.na(x))
    x
  }
  json_string <- function(x) {
    stopifnot(is.character(x), length(x) == 1L, !is.na(x))
    x
  }
  json_array <- function(x) {
    stopifnot(is.list(x), is.null(names(x)))
    x
  }
  json_object <- function(x, required, optional = character(0)) {
    stopifnot(is.list(x), !is.null(names(x)), !anyDuplicated(names(x)),
              all(required %in% names(x)), all(names(x) %in% c(required, optional)))
    x
  }
  bytes <- function(x) hex_to_raw(json_string(x))

  tryCatch({
    json_object(json, c("tree_size", "root_hash", "leaf_hashes", "shared_cells", "earlier_states"))
    cells <- lapply(json_array(json[["shared_cells"]]), function(cell) {
      json_object(cell, c("index", "source", "case", "variable", "kind", "random_value"), "value")
      # A JSON null for the value is not the same as no value.
      stopifnot(!("value" %in% names(cell)) || !is.null(cell[["value"]]))
      list(
        index = json_integer(cell[["index"]]),
        source = cell[["source"]],
        case = cell[["case"]],
        variable = cell[["variable"]],
        kind = cell[["kind"]],
        value = cell[["value"]],
        random_value = bytes(cell[["random_value"]])
      )
    })
    states <- lapply(json_array(json[["earlier_states"]]), function(state) {
      json_object(state, c("tree_size", "root_hash"))
      list(tree_size = json_integer(state[["tree_size"]]), root_hash = bytes(state[["root_hash"]]))
    })
    list(
      tree_size = json_integer(json[["tree_size"]]),
      root_hash = bytes(json[["root_hash"]]),
      leaf_hashes = lapply(json_array(json[["leaf_hashes"]]), bytes),
      shared_cells = cells,
      earlier_states = states
    )
  }, error = function(e) NULL)
}

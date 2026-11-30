# The check of a part (specification, section 8).
#
# A part in memory is a list:
#   tree_size       the number of leaf hashes
#   root_hash       a raw vector of 32 bytes
#   leaf_hashes     a list of raw vectors of 32 bytes, in order
#   shared_cells    a list of cells, each a list with index, source, case,
#                   variable, kind, value (if the kind is "text") and
#                   random_value. The list can be empty.
#   earlier_states  optional: a list of states, each a list with tree_size and
#                   root_hash
#
# The file format of a part is not defined yet. This function checks a part
# that is already in memory.

# A whole number of at least 0. The specification allows numbers below 2^63.
# R holds whole numbers exactly only below 2^53. That is far more than any
# record can have.
is_count <- function(x) {
  is.numeric(x) && length(x) == 1L && !is.na(x) && x >= 0 && x == floor(x) && x < 2^53
}

is_hash <- function(x) {
  is.raw(x) && length(x) == 32L
}

# A list in which no name occurs twice.
is_plain_list <- function(x) {
  is.list(x) && anyDuplicated(names(x)[nzchar(names(x))]) == 0L
}

# Returns a list with `valid` (TRUE or FALSE) and `reason` (empty if valid).
# A part that is not well formed is not valid. The function does not stop with
# an error. If the code itself fails, the reason carries the message, so that
# a mistake in the code does not look like a part that is not valid.
part_check <- function(part) {
  tryCatch(
    part_check_steps(part),
    error = function(e) {
      list(valid = FALSE, reason = paste("the check failed:", conditionMessage(e)))
    }
  )
}

part_check_steps <- function(part) {
  fail <- function(reason) list(valid = FALSE, reason = reason)
  if (!is_plain_list(part)) {
    return(fail("the part is not a list of fields"))
  }
  n <- part[["tree_size"]]
  hashes <- part[["leaf_hashes"]]
  cells <- part[["shared_cells"]]
  states <- part[["earlier_states"]]

  # 1. The list holds exactly n leaf hashes of 32 bytes each.
  if (!is_count(n)) {
    return(fail("the tree size is not a whole number of at least 0"))
  }
  if (!is.list(hashes) || length(hashes) != n) {
    return(fail("the number of leaf hashes differs from the tree size"))
  }
  if (!all(vapply(hashes, is_hash, logical(1)))) {
    return(fail("a leaf hash does not have 32 bytes"))
  }

  # 2. The root hash of the list equals the root hash of the part.
  if (!is_hash(part[["root_hash"]])) {
    return(fail("the root hash does not have 32 bytes"))
  }
  if (!identical(root_of(hashes), part[["root_hash"]])) {
    return(fail("the leaf hashes do not give the root hash"))
  }

  # 3. Each shared cell fits its leaf hash.
  if (!is.list(cells) || !all(vapply(cells, is_plain_list, logical(1)))) {
    return(fail("the shared cells are not a list of cells"))
  }
  indexes <- lapply(cells, function(cell) cell[["index"]])
  if (!all(vapply(indexes, function(index) is_count(index) && index < n, logical(1)))) {
    return(fail("an index is not a whole number inside the tree"))
  }
  for (cell in cells) {
    # Only a cell that is not valid counts as "not well formed". Any other
    # error is a mistake in the code and reaches part_check() as one.
    hash <- tryCatch(
      leaf_hash(cell[["random_value"]], cell[["source"]], cell[["case"]], cell[["variable"]],
                cell[["kind"]], cell[["value"]]),
      tidystudy_not_valid = function(e) NULL
    )
    if (is.null(hash)) {
      return(fail("a shared cell is not well formed"))
    }
    if (!identical(hash, hashes[[cell[["index"]] + 1]])) {
      return(fail("the leaf hash of a shared cell does not match"))
    }
  }

  # 4. No index occurs twice.
  if (anyDuplicated(as.numeric(unlist(indexes))) > 0L) {
    return(fail("an index occurs twice"))
  }

  # 5. Each earlier state is the root hash of the first m leaf hashes.
  if (!is.null(states) && (!is.list(states) || !all(vapply(states, is_plain_list, logical(1))))) {
    return(fail("the earlier states are not a list of states"))
  }
  for (state in states) {
    m <- state[["tree_size"]]
    if (!is_count(m) || m > n) {
      return(fail("an earlier state has a tree size outside the part"))
    }
    if (!is_hash(state[["root_hash"]])) {
      return(fail("the root hash of an earlier state does not have 32 bytes"))
    }
    if (!identical(root_of(hashes[seq_len(m)]), state[["root_hash"]])) {
      return(fail("an earlier state does not match the leaf hashes"))
    }
  }

  list(valid = TRUE, reason = "")
}

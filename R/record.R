# A record in memory: recording a fetch, the state, and withdrawal
# (specification, sections 5 to 7).
#
# A record is a list of columns. Position i + 1 of every column belongs to the
# leaf with the index i. Indexes count from 0, as in the specification.
#
#   leaf_hashes   list of raw vectors of 32 bytes
#   source, case, variable   texts
#   kind          "text" or "none". NA after a withdrawal.
#   value         the text. NA if the kind is "none" and after a withdrawal.
#   random_value  list of raw vectors of 32 bytes. NULL after a withdrawal.
#   deleted       TRUE after a withdrawal
#
# All texts in a record are UTF-8 strings made by as_text(). The functions
# here do not read or write files. They return a new record and never change
# the one they got.

record_columns <- c("leaf_hashes", "source", "case", "variable", "kind", "value",
                    "random_value", "deleted")

record_new <- function() {
  list(
    leaf_hashes = list(), source = character(0), case = character(0),
    variable = character(0), kind = character(0), value = character(0),
    random_value = list(), deleted = logical(0)
  )
}

# Stops if the record breaks a rule of its columns. Every function checks the
# record it gets, and the record it returns. A record that fails here means a
# mistake in the code or a record that was changed from outside.
check_record <- function(record) {
  bad <- function(what) stop("this is not a record: ", what)
  if (!is.list(record) || !identical(names(record), record_columns)) {
    bad("it does not have the columns of a record")
  }
  if (length(unique(lengths(record))) != 1L) {
    bad("its columns differ in length")
  }
  if (!all_bytes32(record[["leaf_hashes"]])) {
    bad("a leaf hash does not have 32 bytes")
  }
  for (column in c("source", "case", "variable")) {
    if (!is.character(record[[column]]) || anyNA(record[[column]])) {
      bad(paste("a", column, "is missing"))
    }
  }
  deleted <- record[["deleted"]]
  if (!is.logical(deleted) || anyNA(deleted)) {
    bad("a deleted mark is missing")
  }
  kind <- record[["kind"]]
  if (!is.character(kind) || !all(kind[!deleted] %in% c("text", "none"))) {
    bad("a leaf has no kind or an unknown kind")
  }
  if (!all(is.na(kind[deleted]))) {
    bad("a deleted leaf has a kind")
  }
  value <- record[["value"]]
  has_text <- !deleted & kind %in% "text"
  if (!is.character(value) || anyNA(value[has_text])) {
    bad("a leaf of the kind text has no value")
  }
  if (!all(is.na(value[!has_text]))) {
    bad("a leaf has a value that it must not have")
  }
  random_values <- record[["random_value"]]
  if (!is.list(random_values) || !all_bytes32(random_values[!deleted])) {
    bad("a random value does not have 32 bytes")
  }
  if (!all(lengths(random_values[deleted]) == 0L)) {
    bad("a deleted leaf has a random value")
  }
}

# TRUE if x is a list of raw vectors of 32 bytes each.
all_bytes32 <- function(x) {
  is.list(x) && all(lengths(x) == 32L) && all(vapply(x, is.raw, logical(1)))
}

# The tree size and the root hash of a record.
record_state <- function(record) {
  check_record(record)
  list(
    tree_size = length(record[["leaf_hashes"]]),
    root_hash = root_hash(record[["leaf_hashes"]])
  )
}

# The cell of one leaf, as a list. After a withdrawal it has no kind, no value
# and no random value.
record_cell <- function(record, index) {
  check_record(record)
  if (!is_count(index) || index >= length(record[["leaf_hashes"]])) {
    stop("the index must be a whole number inside the record")
  }
  position <- index + 1L
  value <- record[["value"]][[position]]
  kind <- record[["kind"]][[position]]
  list(
    source = record[["source"]][[position]],
    case = record[["case"]][[position]],
    variable = record[["variable"]][[position]],
    kind = if (is.na(kind)) NULL else kind,
    value = if (is.na(value)) NULL else value,
    random_value = record[["random_value"]][[position]],
    deleted = record[["deleted"]][[position]]
  )
}

# Stops with a condition of the class "tidystudy_refused". A refused fetch
# changes nothing (specification, section 5).
refuse <- function(message) {
  stop(structure(
    class = c("tidystudy_refused", "error", "condition"),
    list(message = message, call = NULL)
  ))
}

# One key for each source, case and variable. Each text has its length in
# bytes in front, so two different triples never give the same key.
cell_keys <- function(source, case, variable) {
  # paste() turns an empty vector into one empty string, so return early.
  if (length(case) == 0L) {
    return(character(0))
  }
  field <- function(text) paste0(nchar(text, type = "bytes"), ":", text)
  paste(field(source), field(case), field(variable), sep = "|")
}

# Checks the delivered cells and returns them as columns: case, variable, kind
# and value. The value is NA if the kind is "none". Refuses the fetch if a
# cell is not valid.
delivered_cells <- function(cells) {
  known <- c("case", "variable", "kind", "value")
  checked <- lapply(cells, function(cell) {
    tryCatch({
      if (!is.list(cell) || !all(names(cell) %in% known) || anyDuplicated(names(cell)) > 0L) {
        not_valid("a cell has the fields case, variable, kind and value, and no others")
      }
      kind <- cell[["kind"]]
      value <- cell[["value"]]
      if (identical(kind, "text") && !is.null(value)) {
        value <- as_text(value, "the value")
      } else if (identical(kind, "none") && is.null(value)) {
        value <- NA_character_
      } else {
        not_valid("the kind does not fit the value")
      }
      list(case = as_text(cell[["case"]], "the case"),
           variable = as_text(cell[["variable"]], "the variable"),
           kind = kind, value = value)
    }, tidystudy_not_valid = function(e) {
      refuse(paste("a delivered cell is not valid:", conditionMessage(e)))
    })
  })
  column <- function(name) vapply(checked, function(cell) cell[[name]], character(1))
  list(case = column("case"), variable = column("variable"),
       kind = column("kind"), value = column("value"))
}

# The cells of the fetch: every delivered case with every delivered variable.
# A combination without a delivered cell is a cell of the kind "none".
fetch_cells <- function(source, cells) {
  keys <- cell_keys(source, cells[["case"]], cells[["variable"]])
  if (anyDuplicated(keys) > 0L) {
    refuse("the fetch delivers the same case and variable twice")
  }
  cases <- unique(cells[["case"]])
  variables <- unique(cells[["variable"]])
  grid_case <- rep(cases, each = length(variables))
  grid_variable <- rep(variables, times = length(cases))
  missing <- !cell_keys(source, grid_case, grid_variable) %in% keys
  list(
    case = c(cells[["case"]], grid_case[missing]),
    variable = c(cells[["variable"]], grid_variable[missing]),
    kind = c(cells[["kind"]], rep("none", sum(missing))),
    value = c(cells[["value"]], rep(NA_character_, sum(missing)))
  )
}

# Steps 1 and 2 of section 5: TRUE for each cell that is new. A cell is new if
# no cell with the same source, case and variable is recorded, or if its kind
# or its value differs from the last one recorded.
is_new_cell <- function(record, source, cells) {
  recorded <- cell_keys(record[["source"]], record[["case"]], record[["variable"]])
  # match() finds the first hit, so search the recorded keys from the end.
  from_end <- match(cell_keys(source, cells[["case"]], cells[["variable"]]), rev(recorded))
  last <- length(recorded) + 1L - from_end
  known <- !is.na(last)
  same <- rep(FALSE, length(known))
  old_kind <- record[["kind"]][last[known]]
  old_value <- record[["value"]][last[known]]
  new_kind <- cells[["kind"]][known]
  new_value <- cells[["value"]][known]
  same[known] <- !is.na(old_kind) & old_kind == new_kind &
    (new_kind == "none" | (!is.na(old_value) & old_value == new_value))
  !same
}

# Records one fetch or import (specification, section 5).
#
# cells        the delivered cells, each a list with case, variable, kind and,
#              if the kind is "text", value
# next_random  a function without arguments that returns a new random value of
#              32 bytes each time. It is called once for each new leaf, in the
#              order in which the leaves are appended. The default takes it
#              from the operating system. Tests pass fixed values. A wrong
#              next_random is a mistake in the code, not input that is not
#              valid, so the fetch stops with an error and is not refused.
#
# Returns the new record and the indexes of the new leaves.
record_fetch <- function(record, source, cells, next_random = random_value) {
  check_record(record)
  if (!is.function(next_random)) {
    stop("next_random must be a function")
  }
  source <- tryCatch(as_text(source, "the source"),
                     tidystudy_not_valid = function(e) refuse(conditionMessage(e)))
  cells <- fetch_cells(source, delivered_cells(cells))

  # Not defined in specification version 0: a withdrawn case that the source
  # still delivers. Refuse, so that it is never recorded again unnoticed.
  withdrawn <- record[["case"]][record[["deleted"]] & record[["source"]] == source]
  if (any(cells[["case"]] %in% withdrawn)) {
    refuse("the fetch delivers a case that was withdrawn")
  }

  new <- lapply(cells, function(column) column[is_new_cell(record, source, cells)])
  # Step 3: sort the new cells by case, then by variable.
  new <- lapply(new, function(column) column[cell_order(new[["case"]], new[["variable"]])])

  # Step 4: one random value and one leaf hash for each new cell, in order.
  count <- length(new[["case"]])
  random_values <- vector("list", count)
  hashes <- vector("list", count)
  for (i in seq_len(count)) {
    random_value <- next_random()
    if (!is.raw(random_value) || length(random_value) != 32L) {
      stop("next_random must return a raw vector of 32 bytes")
    }
    random_values[[i]] <- random_value
    value <- if (new[["kind"]][[i]] == "text") new[["value"]][[i]] else NULL
    hashes[[i]] <- leaf_hash(random_values[[i]], source, new[["case"]][[i]],
                             new[["variable"]][[i]], new[["kind"]][[i]], value)
  }

  # Section 3: a random value must not be reused. Deleted leaves have none.
  in_use <- c(record[["random_value"]][!record[["deleted"]]], random_values)
  if (anyDuplicated(in_use) > 0L) {
    stop("next_random returned a random value that the record already uses")
  }

  first_index <- length(record[["leaf_hashes"]])
  out <- record
  out[["leaf_hashes"]] <- c(record[["leaf_hashes"]], hashes)
  out[["source"]] <- c(record[["source"]], rep(source, count))
  out[["case"]] <- c(record[["case"]], new[["case"]])
  out[["variable"]] <- c(record[["variable"]], new[["variable"]])
  out[["kind"]] <- c(record[["kind"]], new[["kind"]])
  out[["value"]] <- c(record[["value"]], new[["value"]])
  out[["random_value"]] <- c(record[["random_value"]], random_values)
  out[["deleted"]] <- c(record[["deleted"]], rep(FALSE, count))

  # The result is a record, and a fetch only appends.
  check_record(out)
  stopifnot(
    length(out[["leaf_hashes"]]) == first_index + count,
    identical(out[["leaf_hashes"]][seq_len(first_index)], record[["leaf_hashes"]])
  )
  list(record = out, new_indexes = first_index + seq_len(count) - 1L)
}

# Withdraws one case of one source (specification, section 7). Deletes the
# kind, the value and the random value of every recorded cell of that case.
# Keeps every leaf hash. Refuses a source or a case that is not a text.
#
# Returns the new record and the indexes of the leaves that were deleted now.
record_withdraw <- function(record, source, case) {
  check_record(record)
  source <- tryCatch(as_text(source, "the source"),
                     tidystudy_not_valid = function(e) refuse(conditionMessage(e)))
  case <- tryCatch(as_text(case, "the case"),
                   tidystudy_not_valid = function(e) refuse(conditionMessage(e)))
  hit <- !record[["deleted"]] & record[["source"]] == source & record[["case"]] == case
  out <- record
  out[["kind"]][hit] <- NA_character_
  out[["value"]][hit] <- NA_character_
  out[["random_value"]][hit] <- list(NULL)
  out[["deleted"]][hit] <- TRUE

  # The result is a record, and a withdrawal changes no leaf hash.
  check_record(out)
  stopifnot(identical(out[["leaf_hashes"]], record[["leaf_hashes"]]))
  list(record = out, deleted_indexes = which(hit) - 1L)
}

# The leaf of one cell (specification, section 3).

# A text field: the length of its UTF-8 bytes as 4 bytes, then the bytes.
text_field <- function(text, what) {
  bytes <- utf8_bytes(text, what)
  c(u32be(length(bytes)), bytes)
}

# The input of the leaf hash. `kind` is "text" or "none". `value` is NULL if
# the kind is "none". The random value is always an input.
leaf_input <- function(random_value, source, case, variable, kind, value = NULL) {
  if (!is.raw(random_value) || length(random_value) != 32L) {
    not_valid("the random value must have 32 bytes")
  }
  if (identical(kind, "text")) {
    if (is.null(value)) {
      not_valid("a cell of the kind \"text\" needs a value")
    }
    value_part <- c(as.raw(0x01), text_field(value, "the value"))
  } else if (identical(kind, "none")) {
    if (!is.null(value)) {
      not_valid("a cell of the kind \"none\" has no value")
    }
    value_part <- as.raw(0x00)
  } else {
    not_valid("the kind must be \"text\" or \"none\"")
  }
  c(
    as.raw(0x01),
    random_value,
    text_field(source, "the source"),
    text_field(case, "the case"),
    text_field(variable, "the variable"),
    value_part
  )
}

# The leaf hash: SHA-256 over the prefix 0x00 and the leaf input.
leaf_hash <- function(random_value, source, case, variable, kind, value = NULL) {
  sha256_raw(c(as.raw(0x00), leaf_input(random_value, source, case, variable, kind, value)))
}

# Bytes, hexadecimal text and SHA-256.
#
# The record format needs only SHA-256 over bytes. Everything that hashes goes
# through sha256_raw(), so that the source of the hash function can change in
# one place.

# Stops with a condition of the class "tidystudy_not_valid". Use it for input
# that is not valid, and only for that. A caller that turns "not valid" into a
# refusal or into a part that is not valid catches this class alone. Any other
# error is a mistake in the code and must stay visible as one.
not_valid <- function(...) {
  stop(structure(
    class = c("tidystudy_not_valid", "error", "condition"),
    list(message = paste0(...), call = NULL)
  ))
}

# SHA-256 of a raw vector. Returns a raw vector of 32 bytes.
sha256_raw <- function(bytes) {
  stopifnot(is.raw(bytes))
  hex_to_raw(tools::sha256sum(bytes = bytes))
}

# Lowercase hexadecimal text to a raw vector.
hex_to_raw <- function(hex) {
  stopifnot(is.character(hex), length(hex) == 1L, !is.na(hex))
  if (!grepl("^([0-9a-f]{2})*$", hex)) {
    stop("a byte string must be lowercase hexadecimal with two digits for each byte")
  }
  n <- nchar(hex) %/% 2L
  if (n == 0L) {
    return(raw(0))
  }
  start <- 2L * seq_len(n) - 1L
  as.raw(strtoi(substring(hex, start, start + 1L), 16L))
}

# A raw vector to lowercase hexadecimal text.
raw_to_hex <- function(bytes) {
  stopifnot(is.raw(bytes))
  paste(sprintf("%02x", as.integer(bytes)), collapse = "")
}

# The integer n as 4 bytes, most significant byte first (specification, section 1).
u32be <- function(n) {
  stopifnot(length(n) == 1L, n >= 0, n < 2^32, n == floor(n))
  as.raw(c(n %/% 16777216, (n %/% 65536) %% 256, (n %/% 256) %% 256, n %% 256))
}

# The UTF-8 bytes of one text (specification, section 1).
# R cannot hold the character U+0000 in a string, so that case cannot occur.
utf8_bytes <- function(text, what) {
  if (!is.character(text) || length(text) != 1L || is.na(text)) {
    not_valid(what, " must be one text")
  }
  text <- enc2utf8(text)
  if (!validUTF8(text)) {
    not_valid(what, " is not a valid text")
  }
  charToRaw(text)
}

# One text in a fixed shape: valid, encoded as UTF-8, without names or other
# attributes. Two texts with the same UTF-8 bytes are then the same string for
# R, whatever encoding mark they came with.
as_text <- function(text, what) {
  out <- rawToChar(utf8_bytes(text, what))
  Encoding(out) <- "UTF-8"
  out
}

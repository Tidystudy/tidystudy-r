# Random bytes from OpenSSL's generator, which the operating system seeds (ADR-0030, ADR-0054).
#
# The random value keeps a value from being found by trying likely values, so
# it must come from a cryptographic generator. R's own generator is not one,
# and drawing from it would shift the random numbers of the analysis.
#
# Everything that needs random bytes goes through random_bytes(), so that the
# source can change in one place.

# n random bytes as a raw vector.
random_bytes <- function(n) {
  if (!is_count(n) || n < 1) {
    stop("the number of random bytes must be a whole number of at least 1")
  }
  bytes <- openssl::rand_bytes(n)
  if (!is.raw(bytes) || length(bytes) != n) {
    stop("the operating system returned no random bytes")
  }
  bytes
}

# A new random value for one leaf (specification, section 3).
random_value <- function() {
  random_bytes(32L)
}

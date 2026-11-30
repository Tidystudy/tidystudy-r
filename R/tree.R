# The Merkle tree of RFC 9162, section 2.1.1 (specification, section 4).

# The root hash of a list of leaf hashes. Each leaf hash is a raw vector of
# 32 bytes.
root_hash <- function(leaf_hashes) {
  if (!is.list(leaf_hashes)) {
    stop("the leaf hashes must be a list")
  }
  ok <- vapply(leaf_hashes, function(h) is.raw(h) && length(h) == 32L, logical(1))
  if (!all(ok)) {
    stop("every leaf hash must have 32 bytes")
  }
  root_of(leaf_hashes)
}

root_of <- function(hashes) {
  n <- length(hashes)
  if (n == 0L) {
    return(sha256_raw(raw(0)))
  }
  if (n == 1L) {
    return(hashes[[1L]])
  }
  # k is the largest power of two that is smaller than n.
  k <- 1L
  while (k * 2L < n) {
    k <- k * 2L
  }
  left <- root_of(hashes[seq_len(k)])
  right <- root_of(hashes[(k + 1L):n])
  sha256_raw(c(as.raw(0x01), left, right))
}

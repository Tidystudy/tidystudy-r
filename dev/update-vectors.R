# Copies the test vectors from a checkout of the specification and records
# where they come from.
#
# Usage: Rscript dev/update-vectors.R <path to spec> <commit of spec>
#
# Run it from the root of this repository.

args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2)
spec <- args[[1]]
commit <- args[[2]]

target <- file.path("tests", "testthat", "vectors")
files <- sort(list.files(file.path(spec, "vectors"), pattern = "\\.json$"))
stopifnot(length(files) > 0)

unlink(list.files(target, pattern = "\\.json$", full.names = TRUE))
file.copy(file.path(spec, "vectors", files), file.path(target, files))

hashes <- tools::sha256sum(file.path(target, files))
lines <- c(
  "Test vectors of the Tidystudy specification. Do not edit these files.",
  "Update them with dev/update-vectors.R.",
  "",
  paste("spec-commit:", commit),
  "",
  paste0(unname(hashes), "  ", files)
)
con <- file(file.path(target, "SOURCE"), open = "wb")
writeLines(lines, con, sep = "\n")
close(con)
cat("copied", length(files), "files from spec commit", commit, "\n")

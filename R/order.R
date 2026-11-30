# The order of new cells within one fetch (specification, section 5, step 3).

# Returns the positions that sort the cells by case, then by variable. Texts
# are compared as UTF-8 bytes. The method "radix" always sorts in the C locale,
# so the result does not depend on the locale of the session.
cell_order <- function(case, variable) {
  stopifnot(is.character(case), is.character(variable), length(case) == length(variable))
  order(enc2utf8(case), enc2utf8(variable), method = "radix")
}

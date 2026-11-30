# Tests the order of the cells (specification, section 5, step 3). Cells sort by
# case, then by variable, as UTF-8 bytes, and the order is the same in every locale.

test_that("cells sort by case, then variable, as UTF-8 bytes", {
  for (v in read_vectors("order.json")) {
    case <- vapply(v[["cells"]], function(cell) cell[[1]], "")
    variable <- vapply(v[["cells"]], function(cell) cell[[2]], "")
    index <- cell_order(case, variable)
    sorted <- Map(function(a, b) list(a, b), case[index], variable[index])
    expect_identical(unname(sorted), v[["sorted"]], info = v[["id"]])
  }
})

test_that("the order does not depend on the locale", {
  case <- c("z", "Z", "a", "\u00e4")
  variable <- rep("x", 4)
  old <- Sys.getlocale("LC_COLLATE")
  on.exit(Sys.setlocale("LC_COLLATE", old))
  Sys.setlocale("LC_COLLATE", "C")
  in_c <- cell_order(case, variable)
  skip_if(identical(suppressWarnings(Sys.setlocale("LC_COLLATE", "en_US.UTF-8")), ""),
          "locale en_US.UTF-8 is not available")
  expect_identical(cell_order(case, variable), in_c)
  expect_identical(case[in_c], c("Z", "a", "z", "\u00e4"))
})

el <- system.file("extdata", "electric.sav", package = "readspss")
ep <- system.file("extdata", "electric.por", package = "readspss")
he <- system.file("extdata", "hotel-encrypted.sav", package = "readspss")

test_that("read_spss and read.spss dispatch on the file ending", {
  expect_equal(read_spss(el), read_sav(el))
  expect_equal(read.spss(el), read.sav(el))
  expect_equal(read_spss(ep), read_por(ep))
  expect_equal(read.spss(ep), read.por(ep))

  txt <- tempfile(fileext = ".txt")
  on.exit(unlink(txt))
  writeLines("x", txt)

  expect_message(expect_null(read_spss(txt)), "read_sav or read_por")
  expect_message(expect_null(read.spss(txt)), "read.sav or read.por")

  expect_message(expect_null(read_spss(tempfile())), "File not found")
  expect_message(expect_null(read.spss(tempfile())), "File not found")
})

test_that("read_sav reports files it cannot use", {
  expect_message(expect_null(read_sav(tempfile(fileext = ".sav"))),
                 "File not found")

  txt <- tempfile(fileext = ".txt")
  on.exit(unlink(txt))
  writeLines("x", txt)
  expect_warning(expect_null(read_sav(txt)), "File ending is not sav or zsav")
})

test_that("read_sav selects columns", {
  all <- read_sav(el)

  expect_equal(names(read_sav(el, select_cols = c(1, 3))),
               names(all)[c(1, 3)])
  expect_equal(names(read_sav(el, select_cols = names(all)[2:3])),
               names(all)[2:3])
  expect_equal(names(read_sav(el, select_cols = "FIRSTCHD:DBP58")),
               names(all)[2:4])
  expect_equal(dim(read_sav(el, select_cols = 1, select_rows = 1:3)), c(3L, 1L))

  expect_error(read_sav(el, select_cols = TRUE),
               "names or positions of variables")
  expect_error(read_sav(el, select_cols = 99), "positions of the variables")
  expect_error(read_sav(el, select_cols = "nope"), "no variable nope")

  expect_equal(names(read_sav(he, pass = "pspp", select_cols = 1:2)),
               names(read_sav(he, pass = "pspp"))[1:2])
})

test_that("read_sav handles passwords and encodings", {
  expect_warning(try(read_sav(he, pass = "pspp1234567"), silent = TRUE),
                 "longer than 10 characters")

  expect_equal(dim(read_sav(el, encoding = FALSE)), dim(read_sav(el)))
})

test_that("read_sav reports missing value types", {
  got <- read_sav(el, missing_type = TRUE)
  expect_true(!is.null(attr(got, "missing")))

  dd <- data.frame(a = c(1, 99, 3), s = c("x", "none", "y"),
                   stringsAsFactors = FALSE)
  sav <- tempfile(fileext = ".sav")
  on.exit(unlink(sav))
  write_sav(dd, sav, missings = list(a = 99))

  got <- read_sav(sav, missing_type = TRUE)
  expect_equal(got$a, c(1, NA, 3))
  expect_equal(attr(got, "missing")$a, c(NA, 1L, NA))
})

test_that("read_sav can leave labels unassigned", {
  fl <- system.file("extdata", "testdata.sav", package = "readspss")
  expect_warning(read_sav(fl, generate_factors = FALSE),
                 "Missing factor labels")
})

test_that("write_sav accepts empty labels and unusual names", {
  sav <- tempfile(fileext = ".sav")
  on.exit(unlink(sav))

  dd <- data.frame(a = 1:3, b = c(1.5, 99, 3), s = c("x", "none", "y"),
                   stringsAsFactors = FALSE)
  write_sav(dd, sav, label = "")
  expect_equal(attr(read_sav(sav), "var.label"), character(0))

  names(dd) <- c("1a", "_x", "a b")
  write_sav(dd, sav)
  expect_equal(names(read_sav(sav)), names(dd))
})

test_that("write_sav checks missing values", {
  sav <- tempfile(fileext = ".sav")
  on.exit(unlink(sav))

  dd <- data.frame(a = 1:3, b = c(1.5, 99, 3), s = c("x", "none", "y"),
                   stringsAsFactors = FALSE)
  write_sav(dd, sav, missings = list(b = 99, s = "none"))
  got <- read_sav(sav, use_missings = FALSE)
  expect_equal(attr(got, "missings")[[1]], c(1, 99))

  write_sav(got, sav)
  expect_equal(attr(read_sav(sav, use_missings = FALSE), "missings"),
               attr(got, "missings"))

  fewer <- got
  attr(fewer, "missings") <- attr(got, "missings")[1]
  expect_warning(write_sav(fewer, sav), "does not match the data")

  odd <- got
  m <- attr(odd, "missings")
  m[[1]] <- c(3, 99)
  attr(odd, "missings") <- m
  write_sav(odd, sav)
  expect_equal(attr(read_sav(sav, use_missings = FALSE), "missings"),
               attr(got, "missings")[2])

  expect_error(write_sav(dd, sav, missings = list(b = list(foo = 1))),
               "range and optionally value")
  expect_error(write_sav(dd, sav, missings = list(b = list(value = 1))),
               "range and optionally value")
})

test_that("write_sav checks missing values of long strings", {
  sav <- tempfile(fileext = ".sav")
  on.exit(unlink(sav))

  big <- data.frame(l = strrep("abcdefghij", 30), x = 1,
                    stringsAsFactors = FALSE)

  write_sav(big, sav, missings = list(l = "a"))
  expect_error(write_sav(big, sav, missings = list(l = "123456789")),
               "limited to 8 bytes")
  expect_error(write_sav(big, sav, missings = list(l = c("a", "b", "c", "d"))),
               "one to three values")

  long <- read_sav(sav, use_missings = FALSE)
  attr(long, "lmissing") <- list(l = c("1", "2", "3", "4"))
  expect_error(write_sav(long, sav), "three values of 8 bytes")
})

test_that("write_sav takes display parameters per variable or field", {
  sav <- tempfile(fileext = ".sav")
  on.exit(unlink(sav))

  big <- data.frame(l = strrep("abcdefghij", 30), x = 1,
                    stringsAsFactors = FALSE)

  write_sav(big, sav, disppar = cbind(c(1, 1), c(8, 8), c(0, 0)))
  write_sav(big, sav, disppar = cbind(c(1, 1, 1), c(8, 8, 8), c(0, 0, 0)))

  expect_error(write_sav(big, sav, disppar = cbind(1:5, 1:5, 1:5)),
               "one row per variable")
  expect_error(write_sav(big, sav, disppar = cbind(1:2, 1:2)),
               "three columns")
})

test_that("passwords can be given as SPSS encoded strings", {
  plain <- names(read_sav(he, pass = "pspp"))

  expect_equal(names(read_sav(he, pass = "#P!Q#P#P")), plain)

  for (pass in c("0000", "000", "#P!Q#P#", "#P!Q#P#P#P!Q#P#P#P!Q"))
    expect_output(suppressWarnings(try(read_sav(he, pass = pass),
                                       silent = TRUE)), "wrong password")

  expect_error(read_sav(el, pass = "pspp"), "not an SPSS sav file")
})

test_that("factors are built from integer, double and character codes", {
  lab <- c(a = 1, b = 2)
  expect_equal(as.character(readspss:::fast_factor(c(1L, 2L, 1L), lab)),
               c("a", "b", "a"))
  expect_equal(as.character(readspss:::fast_factor(c(1, 2, 1), lab)),
               c("a", "b", "a"))
  expect_null(readspss:::fast_factor(TRUE, lab))
})

test_that("missing types are kept for selected, string and long string columns", {
  sav <- tempfile(fileext = ".sav")
  on.exit(unlink(sav))

  dd <- data.frame(a = c(1, 99, 3), s = c("x", "none", "y"),
                   l = c(strrep("abcdefghij", 30), "b", "c"),
                   stringsAsFactors = FALSE)
  write_sav(dd, sav, missings = list(a = 99, s = "none", l = "b"))

  got <- read_sav(sav, missing_type = TRUE)
  expect_equal(unname(attr(got, "missing")$s), c(NA, 1L, NA))
  expect_equal(unname(attr(got, "missing")$l), c(NA, 1L, NA))
  expect_equal(names(attr(got, "missing")), c("a", "s", "l"))

  got <- read_sav(sav, missing_type = TRUE, select_cols = c("a", "l"))
  expect_equal(names(attr(got, "missing")), c("a", "l"))
  expect_equal(unname(attr(got, "missing")$a), c(NA, 1L, NA))

  got <- read_sav(sav, add_rownames = TRUE, use_missings = FALSE)
  expect_equal(rownames(got), c("1", "99", "3"))
  expect_equal(names(got), c("s", "l"))
})

mixed <- data.frame(a = rep(c(1, 2.5, NA, 100000), 15),
                    s = rep(c("abc", NA, "a longer text", ""), 15),
                    b = rep(1:3, 20), stringsAsFactors = FALSE)

test_that("files with an unknown number of cases are read", {
  for (compress in c(FALSE, TRUE)) {
    bytes <- sav_bytes(mixed, compress = compress)
    bytes[81:84] <- i32(-1)

    got <- read_sav(write_raw(bytes))
    expect_equal(nrow(got), 60L)
    expect_equal(got$b, mixed$b)

    got <- read_sav(write_raw(bytes), select_rows = c(3, 60))
    expect_equal(got$b, mixed$b[c(3, 60)])
  }
})

test_that("files that end in the data are read as far as possible", {
  for (compress in c(FALSE, TRUE)) {
    full <- sav_bytes(mixed, compress = compress)
    full[81:84] <- i32(-1)

    for (cut in c(1:40, 50, 80, 120, 200)) {
      bytes <- full[seq_len(length(full) - cut)]

      for (rows in list(NULL, c(1, 6, 59), 60)) {
        got <- suppressWarnings(read_sav(write_raw(bytes), select_rows = rows))
        expect_true(nrow(got) <= 60L)
        expect_equal(ncol(got), 3L)
      }
    }
  }
})

test_that("files with less data than their cases are padded", {
  full <- sav_bytes(mixed, compress = TRUE)

  for (cut in c(100, 200)) {
    bytes <- c(full[seq_len(length(full) - cut)], raw(cut))
    expect_warning(got <- read_sav(write_raw(bytes)), "cases")
    expect_equal(nrow(got), 60L)
    expect_true(is.na(got$s[60]))
    expect_true(is.na(got$b[60]))
  }
})

test_that("zsav files with damaged blocks are rejected", {
  dd <- data.frame(a = rep(1:5, 20), b = rep(c(2, 3, 4, 5, 6), 20))
  full <- sav_bytes(dd, is_zsav = TRUE)
  expect_equal(read_sav(write_raw(full, ".zsav"))$a, dd$a)

  # the record 999 is followed by the offsets of the zlib header and trailer
  rec <- which(full == as.raw(0xe7) &
               c(full[-1], raw(1)) == as.raw(0x03))[1] - 1L
  trailer <- readBin(full[rec + 8 + 8 + seq_len(8)], "integer", size = 8,
                     endian = "little")

  broken <- full
  broken[rec + 8 + 8 + 8] <- as.raw(0x7f)
  expect_error(read_sav(write_raw(broken, ".zsav")), "trailer offset")

  broken <- full
  broken[trailer + 16 + seq_len(4)] <- i32(0)
  expect_error(read_sav(write_raw(broken, ".zsav")), "zlib block header")

  # the first block entry starts behind bias, zero, block size and block count
  broken <- full
  broken[trailer + 24 + 20 + seq_len(4)] <- i32(2000000000)
  expect_error(read_sav(write_raw(broken, ".zsav")), "Invalid zlib block 0")

  compressed <- readBin(full[trailer + 24 + 8 + seq_len(8)], "integer",
                        size = 8, endian = "little")
  broken <- full
  broken[compressed + 2 + seq_len(8)] <- as.raw(0xff)
  expect_error(read_sav(write_raw(broken, ".zsav")), "uncompress failed")

  expect_error(read_sav(write_raw(full[seq_len(length(full) - 20)], ".zsav")),
               "zlib block header")
})

test_that("records with invalid sizes are rejected", {
  dd <- data.frame(a = c(1, 2, 3), f = factor(c("u", "v", "u")))
  attr(dd, "var.label") <- c("first label", "second label")

  full <- sav_bytes(dd, compress = FALSE)
  sav <- write_raw(full)
  on.exit(unlink(sav))

  out <- capture.output(read_sav(sav, debug = TRUE))
  at <- as.integer(sub(".*record 7 at ([0-9]+): subtype 3 .*", "\\1",
                       grep("subtype 3 ", out, value = TRUE)))

  insert <- function(subtype, body) {
    rec <- c(i32(c(7, subtype, 1, length(body))), body)
    write_raw(c(full[seq_len(at)], rec, full[-seq_len(at)]))
  }
  patch <- function(pattern, offset, value) {
    hit <- which(vapply(seq_len(length(full) - length(pattern)),
                        function(i) {
                          all(full[i - 1L + seq_along(pattern)] ==
                                        pattern)
                        }, NA))[1]
    bytes <- full
    bytes[hit + offset - 1L + seq_along(value)] <- value
    write_raw(bytes)
  }

  # the double 1e10 in the compression bias of the header
  bytes <- full
  bytes[85:92] <- writeBin(1e10, raw(), endian = "little")
  expect_error(read_sav(write_raw(bytes)), "compression bias")

  expect_error(read_sav(patch(charToRaw("first label"), -4, i32(100000))),
               "variable label length")

  # record type 3 is followed by the number of labels, type 4 by the number of
  # variables that use them
  expect_error(read_sav(patch(i32(c(3, 2)), 4, i32(99999))),
               "Invalid number of value labels")
  expect_error(read_sav(patch(i32(c(4, 1)), 4, i32(99999))),
               "Invalid number of labels")

  name <- charToRaw("A")

  expect_error(read_sav(insert(21, i32(-1))),
               "Invalid length -1 in long value labels")
  expect_error(read_sav(insert(21, c(i32(1), name, i32(c(8, -5))))),
               "Invalid number of long value labels")
  expect_error(read_sav(insert(21, c(i32(1), name, i32(c(8, 1, -1))))),
               "Invalid length -1 in long value labels")
  expect_error(read_sav(insert(21, c(i32(1), name, i32(c(8, 1, 1)), name,
                                     i32(-1)))),
               "Invalid length -1 in long value labels")

  expect_error(read_sav(insert(22, i32(-1))),
               "Invalid length -1 in long missing values")
  expect_error(read_sav(insert(22, c(i32(1), name, as.raw(0xff)))),
               "Invalid number of long missing values")
  expect_error(read_sav(insert(22, c(i32(1), name, as.raw(1), i32(-1)))),
               "Invalid length -1 in long missing values")

  expect_error(read_sav(write_raw(full[seq_len(at)])), "Reached EOF")
})

test_that("files without variables are rejected", {
  sav <- write_raw(sav_bytes(data.frame(a = 1)[, 0, drop = FALSE]))
  on.exit(unlink(sav))
  expect_error(read_sav(sav), "no variables")
})

test_that("labels and missing values of long strings are applied", {
  dd <- data.frame(x = 1:3, ls = c("aaa", "bbb", "ccc"),
                   stringsAsFactors = FALSE)
  full <- sav_bytes(dd, compress = FALSE)
  sav <- write_raw(full)
  on.exit(unlink(sav))

  out <- capture.output(read_sav(sav, debug = TRUE))
  at <- as.integer(sub(".*record 7 at ([0-9]+): subtype 3 .*", "\\1",
                       grep("subtype 3 ", out, value = TRUE)))

  text <- function(x, width) {
    charToRaw(formatC(x, width = -width))
  }
  insert <- function(...) {
    recs <- NULL
    for (r in list(...))
      recs <- c(recs, i32(c(7, r$subtype, 1, length(r$body))), r$body)
    write_raw(c(full[seq_len(at)], recs, full[-seq_len(at)]))
  }
  labels <- function(name, values, labs) {
    body <- c(i32(nchar(name)), charToRaw(name), i32(c(12, length(values))))
    for (i in seq_along(values))
      body <- c(body, i32(12), text(values[i], 12),
                i32(nchar(labs[i])), charToRaw(labs[i]))
    list(subtype = 21, body = body)
  }
  missings <- function(name, values) {
    body <- c(i32(nchar(name)), charToRaw(name), as.raw(length(values)), i32(8))
    for (v in values)
      body <- c(body, text(v, 8))
    list(subtype = 22, body = body)
  }

  got <- read_sav(insert(labels("ls", c("aaa", "bbb", "ccc"),
                                c("A", "B", "C"))))
  expect_equal(levels(got$ls), c("A", "B", "C"))

  part <- insert(labels("ls", c("aaa", "bbb"), c("A", "B")))
  got <- read_sav(part)
  expect_equal(sort(levels(got$ls)), c("A", "B", "ccc"))
  expect_warning(read_sav(part, generate_factors = FALSE),
                 "Missing factor labels")

  # records left behind for a variable that is no longer in the file are
  # ignored and only reported in debug mode
  stale <- insert(labels("nope", "aaa", "A"))
  expect_silent(read_sav(stale))
  expect_match(capture.output(read_sav(stale, debug = TRUE)),
               "value labels declared for unknown variable nope",
               all = FALSE)

  stale <- insert(missings("nope", "aaa"))
  expect_silent(read_sav(stale))
  expect_match(capture.output(read_sav(stale, debug = TRUE)),
               "missing values declared for unknown variable nope",
               all = FALSE)

  miss <- insert(missings("ls", c("aaa", "ccc")))
  got <- read_sav(miss, use_missings = FALSE)
  expect_equal(got$ls, dd$ls)
  expect_equal(unname(unlist(attr(got, "lmissing"))), c("aaa", "ccc"))

  got <- read_sav(miss)
  expect_equal(got$ls, c(NA, "bbb", NA))

  got <- read_sav(miss, missing_type = TRUE)
  expect_equal(unname(attr(got, "missing")$ls), c(1L, NA, 2L))

  both <- insert(labels("ls", c("aaa", "bbb", "ccc"), c("A", "B", "C")),
                 missings("ls", "aaa"))
  got <- read_sav(both, select_cols = "x")
  expect_equal(names(got), "x")
  got <- read_sav(both, select_cols = "ls")
  expect_equal(names(got), "ls")
})

test_that("strings are converted from the encoding of the file", {
  dd <- data.frame(s = "a@b", stringsAsFactors = FALSE)
  full <- sav_bytes(dd, compress = FALSE)

  find <- function(bytes, pattern) {
    which(vapply(seq_len(length(bytes) - length(pattern) + 1L),
                 function(i) all(bytes[i - 1L + seq_along(pattern)] == pattern),
                 NA))[1]
  }

  with_encoding <- function(name, char) {
    rec <- c(i32(c(7, 20, 1, 5)), charToRaw("UTF-8"))
    at <- find(full, rec)
    bytes <- c(full[seq_len(at - 1L)],
               i32(c(7, 20, 1, nchar(name))), charToRaw(name),
               full[-seq_len(at - 1L + length(rec))])
    at <- find(bytes, charToRaw("a@b"))
    bytes[at + 1L] <- as.raw(char[1])

    # the character code of the machine integer info is the eighth value
    at <- find(bytes, i32(c(7, 3, 4, 8)))
    bytes[at + 15L + 7L * 4L + seq_len(4)] <- i32(2)
    write_raw(bytes)
  }

  read_s <- function(name, char) {
    suppressWarnings(read_sav(with_encoding(name, char))$s)
  }

  expect_equal(read_s("ISO-8859-1", 0xe4), "a\u00e4b")
  expect_equal(read_s("latin1", 0xe4), "a\u00e4b")
  expect_equal(read_s("ISO-8859-2", 0xe4), "a\u00e4b")
  expect_equal(read_s("ISO-8859-15", 0xa4), "a\u20acb")
  expect_equal(read_s("macintosh", 0x8a), "a\u00e4b")
  expect_equal(read_s("windows-1252", 0x80), "a\u20acb")
  expect_equal(read_s("CP1252", 0x80), "a\u20acb")
  expect_equal(read_s("IBM437", 0x84), "a\u00e4b")
  expect_equal(read_s("CP437", 0x84), "a\u00e4b")
  expect_equal(read_s("UTF-8", 0x41), "aAb")

  expect_warning(got <- read_sav(with_encoding("windows-1255", 0xca))$s,
                 "not valid in windows-1255")
  expect_equal(got, "a\ufffdb")

  for (char in c(0xff, 0xe2, 0xc0, 0xed, 0xf5)) {
    expect_warning(got <- read_sav(with_encoding("UTF-8", char))$s,
                   "not valid in UTF-8")
    expect_match(got, "\ufffd")
  }
})

test_that("por files with invalid lengths are rejected", {
  por <- tempfile(fileext = ".por")
  plain <- tempfile(fileext = ".por")
  on.exit(unlink(c(por, plain)))

  dd <- data.frame(a = c(7, 2), s = c("x", "yy"),
                   g = factor(c("u", "v")), stringsAsFactors = FALSE)
  write_por(dd, por)
  write_por(dd[, 1:2], plain)

  text <- paste(readLines(por, warn = FALSE), collapse = "")
  time <- regmatches(text, regexpr("6/[0-9]{6}", text))

  expect_error(read_por(por_with_records(por, from = time, to = "-1/131232")),
               "Invalid string length")
  expect_error(read_por(por_with_records(por, from = "15/readspss",
                                         to = "-1/readspss")),
               "Invalid string length")

  # value labels of a string variable
  expect_error(read_por(por_with_records(plain, "D1/1/S1/-1/x1/X")),
               "Invalid string length")
  expect_error(read_por(por_with_records(plain, "D1/1/S1/1/x-1/X")),
               "Invalid string length")
  expect_equal(unname(attr(read_por(por_with_records(plain, "D1/1/S1/1/x1/X"),
                                    convert_factors = FALSE),
                           "labtab")[[1]]), "x")

  # value labels of a numeric variable
  expect_error(read_por(por_with_records(por, from = "1/u2/1/v",
                                         to = "-1/u2/1/v")),
               "Invalid string length")

  # strings in the data
  expect_error(read_por(por_with_records(plain, from = "2/yy", to = "-1/yy")),
               "Invalid string length")
  expect_error(read_por(por_with_records(plain, from = "2/x ", to = "-1/x ")),
               "Invalid string length")

  expect_error(read_por(por_with_records(plain, after_product = "C5/Hello")),
               "label without a variable")

  head <- sub("^(.*115/readspss reads and writes por files).*$", "\\1",
              paste(readLines(plain, warn = FALSE), collapse = ""))
  head <- paste0(head, "F", strrep("Z", 80 - nchar(head) %% 80 - 1))
  starts <- seq(1, nchar(head), by = 80)
  writeLines(substring(head, starts, starts + 79), plain, sep = "\r\n")
  expect_error(read_por(plain), "no variables")
})

test_that("por files with invalid numbers are rejected", {
  por <- tempfile(fileext = ".por")
  on.exit(unlink(por))

  dd <- data.frame(a = c(7, 2))
  write_por(dd, por)

  expect_error(read_por(por_with_records(por, from = "/F7/", to = "/FU/")),
               "Invalid digit in the number")
  expect_error(read_por(por_with_records(por, from = "/F7/", to = "/F1+U/")),
               "Invalid digit in the exponent")
  expect_warning(read_por(por_with_records(por, from = "/F7/",
                                           to = "/FABCDEFGHIJKLMN/")),
                 "14 base-30 digits")
  expect_equal(read_por(por_with_records(por, from = "/F7/", to = "/F 7/"))$A,
               dd$a)
})

test_that("variable attributes of several records and odd layouts are read", {
  dd <- data.frame(a = 1:2, b = 3:4)
  full <- sav_bytes(dd, compress = FALSE)
  sav <- write_raw(full)
  on.exit(unlink(sav))

  out <- capture.output(read_sav(sav, debug = TRUE))
  at <- as.integer(sub(".*record 7 at ([0-9]+): subtype 3 .*", "\\1",
                       grep("subtype 3 ", out, value = TRUE)))

  insert <- function(...) {
    recs <- NULL
    for (body in list(...))
      recs <- c(recs, i32(c(7, 18, 1, length(body))), body)
    write_raw(c(full[seq_len(at)], recs, full[-seq_len(at)]))
  }
  attrs <- function(x) charToRaw(x)

  got <- read_sav(insert(attrs("A:one('1'\n)"), attrs("B:two('2'\n)")))
  expect_equal(names(attr(got, "varattrs")), c("A", "B"))
  expect_equal(attr(got, "varattrs")$B$two, "2")

  # sets that end early are read as far as possible
  for (body in c("A:key", "A:key('abc", "A:key('abc\n", "junk")) {
    got <- read_sav(insert(attrs(body)))
    expect_equal(got$a, dd$a)
  }
})

test_that("unusual headers and records are read", {
  find <- function(bytes, pattern) {
    which(vapply(seq_len(length(bytes) - length(pattern) + 1L),
                 function(i) all(bytes[i - 1L + seq_along(pattern)] == pattern),
                 NA))[1]
  }

  dd <- data.frame(a = c("x", "y"), b = c(1, 2), stringsAsFactors = FALSE)
  full <- sav_bytes(dd, compress = FALSE)

  # a record type behind the last record
  bytes <- full
  at <- find(bytes, i32(c(999, 0)))
  bytes[at - 1L + seq_len(4)] <- i32(1000)
  expect_error(read_sav(write_raw(bytes)), "Expected data part")

  # names in lower case
  bytes <- full
  at <- find(bytes, charToRaw("A       "))
  bytes[at] <- charToRaw("a")
  expect_equal(read_sav(write_raw(bytes))$b, dd$b)

  # a long string that lacks its continuation variables
  bytes <- full
  at <- find(bytes, i32(c(2, 1, 0, 0)))
  bytes[at + 3L + seq_len(4)] <- i32(24)
  got <- try(read_sav(write_raw(bytes)), silent = TRUE)
  expect_true(inherits(got, "try-error") || is.data.frame(got))

  # a character code without a name
  rec <- c(i32(c(7, 20, 1, 5)), charToRaw("UTF-8"))
  at <- find(full, rec)
  bytes <- c(full[seq_len(at - 1L)], full[-seq_len(at - 1L + length(rec))])
  at <- find(bytes, i32(c(7, 3, 4, 8)))
  bytes[at + 15L + 7L * 4L + seq_len(4)] <- i32(1234)
  expect_warning(read_sav(write_raw(bytes)), "Unknown character code 1234")

  # missing values of strings of several segments
  big <- data.frame(l = c(strrep("abcdefghij", 30), NA, "short"),
                    stringsAsFactors = FALSE)
  got <- read_sav(write_raw(sav_bytes(big)))
  expect_equal(got$l, c(big$l[1], "", "short"))
})

test_that("damaged strings and labels of sav files are repaired", {
  find <- function(bytes, pattern) {
    which(vapply(seq_len(length(bytes) - length(pattern) + 1L),
                 function(i) all(bytes[i - 1L + seq_along(pattern)] == pattern),
                 NA))[1]
  }

  # labels of values that are no numbers
  lab <- data.frame(f = factor(c("u", "v", "u")))
  full <- sav_bytes(lab, compress = FALSE)
  sysmis <- writeBin(-.Machine$double.xmax, raw(), endian = "little")
  at <- find(full, c(i32(c(3, 2)), writeBin(1, raw(), endian = "little")))
  expect_false(is.na(at))

  one <- full
  one[at + 7L + seq_len(8)] <- sysmis
  got <- read_sav(write_raw(one))
  expect_true(is.factor(got$f))

  both <- one
  both[at + 23L + seq_len(8)] <- sysmis
  got <- suppressWarnings(read_sav(write_raw(both)))
  expect_true(is.factor(got$f))
  expect_equal(as.integer(got$f)[c(1, 3)], rep(as.integer(got$f)[1], 2))

  # a value that is not a number but a system missing
  mixed <- data.frame(a = c(100000, 2.5, 3))
  full <- sav_bytes(mixed, compress = TRUE)
  at <- find(full, writeBin(100000, raw(), endian = "little"))
  expect_false(is.na(at))
  full[at - 1L + seq_len(8)] <- sysmis
  expect_equal(read_sav(write_raw(full))$a, c(NA, 2.5, 3))
})

test_that("characters split by the segments of a long string are repaired", {
  skip_if_not(isTRUE(l10n_info()[["UTF-8"]]), "needs a UTF-8 session")

  find <- function(bytes, pattern) {
    which(vapply(seq_len(length(bytes) - length(pattern) + 1L),
                 function(i) all(bytes[i - 1L + seq_along(pattern)] == pattern),
                 NA))[1]
  }

  # a character split by the segments of a long string is read again. If the
  # continuation byte is wrong, the character is replaced
  split <- data.frame(l = paste0(strrep("a", 251), "\u00e4", strrep("b", 10)),
                      stringsAsFactors = FALSE)
  full <- sav_bytes(split, compress = FALSE)
  expect_equal(read_sav(write_raw(full))$l, split$l)

  at <- find(full, c(as.raw(0xc3), as.raw(0xa4)))
  expect_false(is.na(at))
  full[at + 1L] <- as.raw(0x61)
  expect_warning(got <- read_sav(write_raw(full)), "not valid in UTF-8")
  expect_true(0xfffd %in% utf8ToInt(got$l))
})

test_that("compressed data with odd command bytes is read", {
  dd <- data.frame(a = c(1, 2, 3), s = c("x", "yy", "zzz"),
                   stringsAsFactors = FALSE)
  full <- sav_bytes(dd, compress = TRUE)

  out <- capture.output(read_sav(write_raw(full), debug = TRUE))
  start <- as.integer(sub(".*data at ([0-9]+):.*", "\\1",
                          grep("data at", out, value = TRUE)))

  # the first command byte of the first row
  ops <- full[start + seq_len(8)]
  first <- ops[1]
  expect_equal(as.integer(first), 101L)

  for (op in c(254, 255)) {
    bytes <- full
    bytes[start + 1L] <- as.raw(op)
    got <- read_sav(write_raw(bytes))
    expect_true(is.na(got$a[1]))
  }

  string <- full
  string[start + 2L] <- as.raw(255)
  expect_true(is.na(read_sav(write_raw(string))$s[1]))

  for (cut in 1:60) {
    bytes <- full[seq_len(length(full) - cut)]
    got <- suppressWarnings(try(read_sav(write_raw(bytes)), silent = TRUE))
    expect_true(inherits(got, "try-error") || nrow(got) <= 3L)
  }
})

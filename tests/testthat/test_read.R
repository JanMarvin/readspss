
# prepare packages #############################################################

require(testthat)
library(readspss)
require(foreign)

# foreign test files ###########################################################

# electric

df <- df_r <- df_h <- df_f <- NULL
df <- system.file("extdata", "electric.sav", package = "readspss")

df_r <- read.sav(df, convert.factors = FALSE, use.missings = FALSE)

df_f <- foreign::read.spss(df, to.data.frame = TRUE, use.value.labels = FALSE,
                           use.missings = FALSE, stringsAsFactors = FALSE)

test_that("electric", {
  expect_true(all.equal(df_r, df_f, check.attributes = FALSE))
})


# testdata

df <- df_r <- df_h <- df_f <- NULL
df <- system.file("extdata", "testdata.sav", package = "readspss")

df_r <- read.sav(df, convert.factors = FALSE, use.missings = FALSE,
                 convert.dates = FALSE)

suppressWarnings(# caused by foreign
  df_f <- foreign::read.spss(df, to.data.frame = TRUE, use.value.labels = FALSE,
                             use.missings = FALSE, stringsAsFactors = FALSE,
                             trim_values = TRUE, trim.factor.names = TRUE,
                             reencode = FALSE)
)


df_f[["string_500"]] <- paste0(df_f[["string_500"]], df_f[["STRIN0"]])
df_f$STRIN0 <- NULL


# trim_values does not work? so we trim
chars <- sapply(df_f, is.character)
chars <- names(chars)[chars]

for (char in chars) {
  Encoding(df_f[[char]]) <- "UTF-8"
  df_f[[char]] <- trimws(df_f[[char]])
}


test_that("testdata", {
  expect_true(all.equal(df_r, df_f, check.attributes = FALSE))
})


test_that("very long string entries that do not match the variables are not joined", {
  tmp <- tempfile(fileext = ".sav")
  on.exit(unlink(tmp))

  dd <- data.frame(aaaa = c("a", "b"), bbbb = c("c", "d"), cccc = c("e", "f"),
                   long = c(strrep("x", 300), strrep("y", 600)),
                   stringsAsFactors = FALSE)
  write_sav(dd, tmp, compress = FALSE)

  # declare the very long string for the first variable
  con <- file(tmp, "rb")
  raw <- readBin(con, "raw", file.size(tmp))
  close(con)

  pat <- charToRaw("LONG=00600")
  pos <- which(raw == pat[1])
  pos <- pos[vapply(pos, function(i) all(raw[i + seq_along(pat) - 1L] == pat), NA)]
  expect_length(pos, 1L)
  raw[pos + 0:3] <- charToRaw("AAAA")
  writeBin(raw, tmp)

  expect_warning(res <- read_sav(tmp), "does not match")
  expect_equal(res$aaaa, dd$aaaa)
  expect_equal(res$bbbb, dd$bbbb)
  expect_equal(res$cccc, dd$cccc)
})

test_that("very long string entries of variables that are gone are ignored", {
  tmp <- tempfile(fileext = ".sav")
  on.exit(unlink(tmp))

  dd <- data.frame(aaaa = c("a", "b"),
                   long = c(strrep("x", 300), strrep("y", 600)),
                   stringsAsFactors = FALSE)
  write_sav(dd, tmp, compress = FALSE)

  con <- file(tmp, "rb")
  raw <- readBin(con, "raw", file.size(tmp))
  close(con)

  pat <- charToRaw("LONG=00600")
  pos <- which(raw == pat[1])
  pos <- pos[vapply(pos, function(i) all(raw[i + seq_along(pat) - 1L] == pat), NA)]
  expect_length(pos, 1L)
  raw[pos + 0:3] <- charToRaw("GONE")
  writeBin(raw, tmp)

  expect_silent(res <- read_sav(tmp))
  expect_equal(res$aaaa, dd$aaaa)
})

test_that("character codes of a file select the encoding", {
  tmp <- tempfile(fileext = ".sav")
  on.exit(unlink(tmp))

  dd <- data.frame(id = 1:3, s = c("abc", "def", "ghi"), stringsAsFactors = FALSE)
  write_sav(dd, tmp, compress = FALSE)

  con <- file(tmp, "rb")
  raw <- readBin(con, "raw", file.size(tmp))
  close(con)

  # record of subtype 3, the character code is its eighth value
  pat <- as.raw(c(7, 0, 0, 0, 3, 0, 0, 0, 4, 0, 0, 0, 8, 0, 0, 0))
  pos <- which(raw == pat[1])
  pos <- pos[vapply(pos, function(i) all(raw[i + 0:15] == pat), NA)]
  expect_length(pos, 1L)
  at <- pos + 16L + 7L * 4L

  codes <- c(2L, 3L, 4L, 932L, 437L, 850L, 852L, 857L, 862L, 866L, 874L, 936L,
             949L, 950L, 1250:1258, 10000L, 20127L, 28591:28599, 28603L,
             28605L, 65001L)

  for (cc in codes) {
    raw2 <- raw
    raw2[at + 0:3] <- writeBin(cc, raw(), endian = "little")
    writeBin(raw2, tmp)
    res <- expect_no_warning(read_sav(tmp))
    expect_equal(res$s, dd$s, info = cc)
  }
})

test_that("files with an unknown number of rows are counted", {
  dd <- data.frame(id = as.numeric(1:5), s = c("a", "b", "c", "d", "e"),
                   stringsAsFactors = FALSE)

  for (type in c("none", "byte", "zsav")) {
    tmp <- tempfile(fileext = if (type == "zsav") ".zsav" else ".sav")

    write_sav(dd, tmp, compress = type != "none", is_zsav = type == "zsav")

    con <- file(tmp, "rb")
    raw <- readBin(con, "raw", file.size(tmp))
    close(con)

    # number of cases in the header
    raw[81:84] <- writeBin(-1L, raw(), endian = "little")
    writeBin(raw, tmp)

    res <- read_sav(tmp)
    expect_equal(res$id, dd$id, info = type)
    expect_equal(res$s, dd$s, info = type)

    unlink(tmp)
  }
})

test_that("value labels of long strings are read", {
  tmp <- tempfile(fileext = ".sav")
  on.exit(unlink(tmp))

  dd <- data.frame(id = 1:3, ls = c("abcdefghijkl", "mnopqrstuvwx", "abcdefghijkl"),
                   stringsAsFactors = FALSE)
  write_sav(dd, tmp, compress = FALSE)

  con <- file(tmp, "rb")
  raw <- readBin(con, "raw", file.size(tmp))
  close(con)

  pat <- as.raw(c(0xe7, 3, 0, 0, 0, 0, 0, 0))
  pos <- which(raw == pat[1])
  pos <- pos[vapply(pos, function(i) all(raw[i + 0:7] == pat), NA)]

  int32 <- function(x) writeBin(as.integer(x), raw(), endian = "little")
  body <- c(int32(2), charToRaw("LS"), int32(12), int32(2),
            int32(12), charToRaw("abcdefghijkl"), int32(5), charToRaw("first"),
            int32(12), charToRaw("mnopqrstuvwx"), int32(6), charToRaw("second"))
  rec <- c(int32(7), int32(21), int32(1), int32(length(body)), body)

  writeBin(c(raw[seq_len(pos[1] - 1L)], rec, raw[pos[1]:length(raw)]), tmp)

  res <- read_sav(tmp)
  expect_equal(levels(res$ls), c("first", "second"))
  expect_equal(as.character(res$ls), c("first", "second", "first"))
})

test_that("leading spaces of labels are kept", {
  tmp <- tempfile(fileext = ".sav")
  on.exit(unlink(tmp))

  lv <- c("  a", " b", "c")
  dd <- data.frame(f = factor(lv, levels = lv))
  write_sav(dd, tmp, label = "  a label")

  res <- read_sav(tmp)
  expect_equal(levels(res$f), lv)
  expect_equal(attr(res, "var.label"), "  a label")
})

test_that("damaged files give errors", {
  dd <- data.frame(a = 1:100, b = seq(0.5, 50, length.out = 100))

  zsav <- tempfile(fileext = ".zsav")
  sav <- tempfile(fileext = ".sav")
  on.exit(unlink(c(zsav, sav)))

  write_sav(dd, zsav, compress = TRUE, is_zsav = TRUE)
  write_sav(dd, sav, compress = FALSE)

  cutfile <- function(fl, n) {
    raw <- readBin(fl, "raw", file.size(fl))
    out <- tempfile(fileext = paste0(".", tools::file_ext(fl)))
    writeBin(raw[seq_len(if (n < 0) length(raw) + n else n)], out)
    out
  }

  for (n in c(100, -10, -200)) {
    tmp <- cutfile(zsav, n)
    expect_error(read_sav(tmp))
    unlink(tmp)
  }

  for (n in c(200, -30)) {
    tmp <- cutfile(sav, n)
    expect_error(suppressWarnings(read_sav(tmp)))
    unlink(tmp)
  }
})

test_that("por records of a variable before the first variable give errors", {
  fp <- system.file("extdata", "electric.por", package = "readspss")
  raw <- readBin(fp, "raw", file.size(fp))

  # the first variable record follows the precision record
  pos <- grepRaw("5B/\r\n7", raw, fixed = TRUE) + 5L

  for (rec in c("8", "9", "A", "B")) {
    tmp <- tempfile(fileext = ".por")
    bad <- raw
    bad[pos] <- charToRaw(rec)
    writeBin(bad, tmp)
    expect_error(read_por(tmp), "without a variable")
    unlink(tmp)
  }
})

test_that("four byte UTF-8 characters are kept", {
  tmp <- tempfile(fileext = ".sav")
  on.exit(unlink(tmp))

  dd <- data.frame(x = c("a\U0001F600b", "\U0001F4A9"),
                   stringsAsFactors = FALSE)
  write_sav(dd, tmp)
  expect_equal(read_sav(tmp)$x, dd$x)
})

test_that("multibyte characters split between the parts of a very long string", {
  tmp <- tempfile(fileext = ".sav")
  on.exit(unlink(tmp))

  # one ASCII letter and 299 pairs of "ab", that become 299 two byte characters
  # of code page 932. The 252nd byte is the first byte of a pair
  dd <- data.frame(s = paste0("x", strrep("ab", 299)), stringsAsFactors = FALSE)
  write_sav(dd, tmp, compress = FALSE)

  raw <- readBin(tmp, "raw", file.size(tmp))

  pat <- charToRaw(paste0("x", strrep("ab", 20)))
  start <- which(raw == pat[1])
  start <- start[vapply(start, function(i) all(raw[i + seq_along(pat) - 1L] == pat), NA)]
  expect_length(start, 1L)

  data <- start + seq_len(3L * 256L) - 1L
  raw[data[raw[data] == charToRaw("a")]] <- as.raw(0x82)
  raw[data[raw[data] == charToRaw("b")]] <- as.raw(0xA0)

  pat <- as.raw(c(7, 0, 0, 0, 3, 0, 0, 0, 4, 0, 0, 0, 8, 0, 0, 0))
  pos <- which(raw == pat[1])
  pos <- pos[vapply(pos, function(i) all(raw[i + 0:15] == pat), NA)]
  raw[pos + 16L + 7L * 4L + 0:3] <- writeBin(932L, raw(), endian = "little")

  # the record of subtype 20 names the encoding as well
  pat <- as.raw(c(7, 0, 0, 0, 20, 0, 0, 0, 1, 0, 0, 0, 5, 0, 0, 0))
  pos <- which(raw == pat[1])
  pos <- pos[vapply(pos, function(i) all(raw[i + 0:15] == pat), NA)]
  expect_length(pos, 1L)
  raw[pos + 16L + 0:4] <- charToRaw("CP932")

  writeBin(raw, tmp)

  res <- read_sav(tmp)
  expect_equal(res$s, paste0("x", strrep("\u3042", 299)))
})

# pspp testfiles ###############################################################

# v13

df <- df_r <- df_h <- df_f <- NULL
df <- system.file("extdata", "v13.sav", package = "readspss")

df_r <- read.sav(df, convert.factors = FALSE, use.missings = FALSE)

res <- data.frame(
  N     = 1:2,
  A255  = c(paste0("a1", paste(rep("A", 253), collapse = "")),
            paste0("a2", paste(rep("X", 253), collapse = ""))),
  A258  = c(paste0("b1", paste(rep("B", 256), collapse = "")),
            paste0("b2", paste(rep("Y", 256), collapse = ""))),
  A2000 = c(paste0("c1", paste(rep("C", 1998), collapse = "")),
            paste0("c2", paste(rep("Z", 1998), collapse = ""))),
  stringsAsFactors = FALSE
)

test_that("third-test", {
  expect_true(all.equal(df_r, res, check.attributes = FALSE))
})


# v14

df <- df_r <- df_h <- df_f <- res <- NULL
df <- system.file("extdata", "v14.sav", package = "readspss")

df_r <- read.sav(df, convert.factors = FALSE, use.missings = FALSE)


res <- data.frame(
  vl255  = c(paste(rep("M", 255), collapse = "")),
  vl256  = c(paste(rep("M", 256), collapse = "")),
  vl1335 = c(paste(rep("M", 1335), collapse = "")),
  vl2000 = c(paste(rep("M", 2000), collapse = "")),
  stringsAsFactors = FALSE
)

test_that("fourth-test", {
  expect_true(all.equal(res, df_r, check.attributes = FALSE))
})


# haven testfile ###############################################################

# iris

df <- df_r <- df_h <- df_f <- NULL
df <- system.file("extdata", "iris.sav", package = "readspss")

df_r <- read.sav(df, convert.factors = TRUE, use.missings = FALSE)

data(iris)


test_that("sixth-test", {
  expect_true(all.equal(df_r, iris, check.attributes = FALSE))
})

# factors ######################################################################

# electric
fl <- system.file("extdata", "electric.sav", package = "readspss")

df_r <- read.sav(fl)

df_f <- foreign::read.spss(fl, to.data.frame = TRUE)

test_that("factors", {
  expect_true(all.equal(df_r, df_f, check.attributes = FALSE))
})

# hotel
fl <- system.file("extdata", "hotel.sav", package = "readspss")

df_r <- read.sav(fl)

df_f <- foreign::read.spss(fl, to.data.frame = TRUE)

test_that("factors", {
  expect_true(all.equal(df_r, df_f, check.attributes = FALSE))
})


# physiology
fl <- system.file("extdata", "physiology.sav", package = "readspss")

df_r <- read.sav(fl)

df_f <- foreign::read.spss(fl, to.data.frame = TRUE)

test_that("factors", {
  expect_true(all.equal(df_r, df_f, check.attributes = FALSE))
})

# repairs
fl <- system.file("extdata", "repairs.sav", package = "readspss")

df_r <- read.sav(fl)

df_f <- foreign::read.spss(fl, to.data.frame = TRUE)

test_that("factors", {
  expect_true(all.equal(df_r, df_f, check.attributes = FALSE))
})


#### zsav test #####

fl <- system.file("extdata", "cars.zsav", package = "readspss")

df_r <- read.sav(fl)

test_that("zsav", {
  expect_true(all.equal(df_r, cars, check.attributes = FALSE))
})

#### encryption test #####

flu <- system.file("extdata", "hotel.sav", package = "readspss")
fle <- system.file("extdata", "hotel-encrypted.sav", package = "readspss")

df_u <- read.sav(flu)
df_e <- read.sav(fle, pass = "pspp")

test_that("encrypted", {
  expect_true(all.equal(df_u, df_e, check.attributes = FALSE))
})

test_that("decrypted copies are not left behind", {
  expect_error(suppressMessages(read.sav(fle, pass = "wrong")))

  # cut inside the dictionary, the data is decrypted but can not be read
  cut <- tempfile(fileext = ".sav")
  writeBin(readBin(fle, "raw", 36L + 16L * 40L), cut)
  expect_error(suppressWarnings(read.sav(cut, pass = "pspp")))
  expect_false(file.exists(".readspss_enc_tmp_file"))
  expect_length(list.files(tempdir(), "^readspss_enc_"), 0L)
})

#### por test ####


f_sav <- system.file("extdata", "electric.sav", package = "readspss")
f_por <- system.file("extdata", "electric.por", package = "readspss")

df_sav <- read.sav(f_sav)
df_por <- read.por(f_por)


test_that("por_vs_sav", {
  expect_true(all.equal(df_sav, df_por, check.attributes = FALSE))
})

#### read.spps test ####

f_sav <- system.file("extdata", "electric.sav", package = "readspss")
f_por <- system.file("extdata", "electric.por", package = "readspss")

df_sav <- readspss::read.spss(f_sav)
df_por <- readspss::read.spss(f_por)


test_that("por_vs_sav", {
  expect_true(all.equal(df_sav, df_por, check.attributes = FALSE))
})

#### time date formats ####

f_sav <- system.file("extdata", "datetimes.sav", package = "readspss")

df_sav <- readspss::read.spss(f_sav)

exp <- structure(
  list(
    d1 = structure(15736, class = "Date"), d2 = structure(15736, class = "Date"),
    a1 = structure(15736, class = "Date"), a2 = structure(15736, class = "Date"),
    e1 = structure(15736, class = "Date"), e2 = structure(15736, class = "Date"),
    j1 = structure(15736, class = "Date"), j2 = structure(15736, class = "Date"),
    s1 = structure(15736, class = "Date"), s2 = structure(15736, class = "Date"),
    q1 = structure(15706, class = "Date"), q2 = structure(15706, class = "Date"),
    m1 = structure(15706, class = "Date"), m2 = structure(15706, class = "Date"),
    w1 = structure(15734, class = "Date"), w2 = structure(15734, class = "Date"),
    dt1 = structure(1359594120, tzone = "GMT", class = c("POSIXct", "POSIXt")),
    dt2 = structure(1359594153, tzone = "GMT", class = c("POSIXct", "POSIXt")),
    dt3 = structure(1359594153.72, tzone = "GMT", class = c("POSIXct", "POSIXt")),
    y1 = structure(1359594120, tzone = "GMT", class = c("POSIXct",  "POSIXt")),
    y2 = structure(1359594153, tzone = "GMT", class = c("POSIXct", "POSIXt")),
    y3 = structure(1359594153.72, tzone = "GMT", class = c("POSIXct", "POSIXt")),
    w3 = 5, w4 = 5, m3 = 1, m4 = 1, mt1 = 105276,
    mt2 = 105276.58, t1 = 105240, t2 = 105276, t3 = 105276.58,
    dt4 = 105240, dt5 = 105276, dt6 = 105276.58),
  row.names = c(NA, 1L),
  datalabel = "SPSS DATA FILE GNU pspp 1.4.1 - x86_64-pc-linux-gnu",
  datestamp = "27 May 22", timestamp = "18:27:45", filelabel = "",
  vtype = c(0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L,
            0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L),
  disppar = structure(
    c(3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L,
      3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L,
      8L, 8L, 8L, 8L, 8L, 8L, 8L, 8L, 8L, 8L, 8L, 8L, 8L, 8L, 8L, 8L, 8L,
      8L, 8L, 8L, 8L, 8L, 8L, 8L, 8L, 8L, 8L, 8L, 8L, 8L, 8L, 8L, 8L, 8L,
      1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L,
      1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L),
    dim = c(34L, 3L)),
  missings = list(),
  haslabel = list(),
  longstring = "",
  longvarname = c("D1=d1", "D2=d2", "A1=a1", "A2=a2", "E1=e1", "E2=e2", "J1=j1",
                  "J2=j2", "S1=s1", "S2=s2", "Q1=q1", "Q2=q2", "M1=m1", "M2=m2",
                  "W1=w1", "W2=w2", "DT1=dt1", "DT2=dt2", "DT3=dt3", "Y1=y1",
                  "Y2=y2", "Y3=y3", "W3=w3", "W4=w4", "M3=m3", "M4=m4",
                  "MT1=mt1", "MT2=mt2", "T1=t1", "T2=t2", "T3=t3", "DT4=dt4",
                  "DT5=dt5", "DT6=dt6"),
  longmissing = list(), longlabel = list(), cflag = 1L, endian = 2L,
  compression = 1L, doc = list(), charcode = 65001L, encoding = "UTF-8",
  encStr = "UTF-8", ownEnc = "UTF-8", doenc = FALSE, autoenc = FALSE,
  swapit = FALSE, totals = "", dataview = "", extraproduct = "",
  class = "data.frame", label = list(),
  varmatrix = structure(
    c(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 2, 0, 0, 0, 0, 0,
      0, 0, 0, 2, 0, 0, 2, 0, 0, 2, 9, 11, 8, 10, 8, 10, 5,
      7, 8, 10, 6, 8, 6, 8, 8, 10, 17, 20, 23, 20, 20, 20,
      3, 9, 3, 9, 5, 8, 5, 8, 11, 9, 12, 15, 20, 20, 23, 23,
      38, 38, 24, 24, 39, 39, 29, 29, 28, 28, 30, 30, 22, 22,
      22, 41, 41, 41, 26, 26, 27, 27, 40, 40, 21, 21, 21, 25,
      25, 25, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 2, 0,
      0, 0, 0, 0, 0, 0, 0, 2, 0, 0, 2, 0, 0, 2, 9, 11, 8, 10,
      8, 10, 5, 7, 8, 10, 6, 8, 6, 8, 8, 10, 17, 20, 23, 20,
      20, 20, 3, 9, 3, 9, 5, 8, 5, 8, 11, 9, 12, 15, 20, 20,
      23, 23, 38, 38, 24, 24, 39, 39, 29, 29, 28, 28, 30, 30,
      22, 22, 22, 41, 41, 41, 26, 26, 27, 27, 40, 40, 21, 21,
      21, 25, 25, 25, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
      0, 0, 0),
    dim = c(34L, 11L)),
  var.label = character(0),
  lmissing = list(),
  fileattrs = structure(list(), names = character(0)),
  varattrs = structure(list(), names = character(0))
)

# pspp stamps every variable with a $@Role attribute of its own
attr(exp, "varattrs") <-
  setNames(rep(list(list(`$@Role` = "0")), length(exp)), names(exp))

# fix for non UTF-8 R (oldrel linux on github atm)
attr(df_sav, "autoenc") <- FALSE
attr(df_sav, "doenc") <- FALSE
attr(df_sav, "ownEnc") <- "UTF-8"

# times are read as text, or hms if the package hms is loaded
for (nam in c("mt1", "mt2", "t1", "t2", "t3"))
  exp[[nam]] <- convert_to_time(exp[[nam]])

# time differences are read as difftime
for (nam in c("dt4", "dt5", "dt6"))
  exp[[nam]] <- as.difftime(exp[[nam]], units = "secs")

test_that("times are converted", {
  skip_if(isNamespaceLoaded("hms") || isNamespaceLoaded("hmslite"))
  expect_equal(convert_to_time(c(3723, 105276.58, -61, 0, NA)),
               c("01:02:03", "29:14:36", "-00:01:01", "00:00:00", NA))
})

test_that("time dates", {
  expect_equal(exp, df_sav)
})

test_that("snake_case and dotted names agree", {
  fl <- system.file("extdata", "electric.sav", package = "readspss")
  fp <- system.file("extdata", "electric.por", package = "readspss")

  expect_identical(read.sav(fl), read_sav(fl))
  expect_identical(readspss::read.spss(fl), read_spss(fl))
  expect_identical(read.por(fp), read_por(fp))

  expect_identical(
    read.sav(fl, convert.factors = FALSE, use.missings = FALSE,
             convert.dates = FALSE, fromEncoding = "CP1252"),
    read_sav(fl, convert_factors = FALSE, use_missings = FALSE,
             convert_dates = FALSE, from_encoding = "CP1252")
  )
})

test_that("text is returned as UTF-8", {
  tmp <- tempfile(fileext = ".sav")
  on.exit(unlink(tmp))

  dd <- data.frame(a = c("\u00e4\u00f6\u00fc", "x", "\u20ac"), n = 1:3)
  attr(dd, "var.label") <- c("\u00e4 label", "n")
  write_sav(dd, tmp)

  res <- read_sav(tmp)
  expect_identical(res$a, dd$a)
  expect_identical(Encoding(res$a[1]), "UTF-8")
  expect_identical(attr(res, "var.label"), attr(dd, "var.label"))

  # the same bytes read as a single byte encoding
  res <- read_sav(tmp, from_encoding = "CP1252")
  expect_false(identical(res$a[1], dd$a[1]))
})

test_that("data file and variable attributes are read", {
  fl <- system.file("extdata", "attributes.sav", package = "readspss")
  d <- read_sav(fl)

  fileattrs <- attr(d, "fileattrs")
  expect_equal(fileattrs$Attr1, "Value1")
  expect_equal(fileattrs$SecondAttr, c("123", "456"))

  varattrs <- attr(d, "varattrs")
  expect_equal(varattrs$x$Notes, "a note about x")
  expect_equal(varattrs$name$bert, "123")
})

test_that("attribute values with embedded quotes are not cut short", {
  fl <- system.file("extdata", "attributes-quoted.sav", package = "readspss")
  d <- read_sav(fl)

  expect_equal(attr(d, "fileattrs")$Quoted, "decl 'aration'")
})

test_that("attribute values are returned as UTF-8", {
  fl <- system.file("extdata", "attributes-quoted.sav", package = "readspss")
  raw <- readBin(fl, "raw", file.size(fl))

  # declare CP1252 instead of US-ASCII and put CP1252 bytes into a value
  cc <- grepRaw(writeBin(20127L, raw(), size = 4, endian = "little"), raw,
                fixed = TRUE)
  raw[cc + 0:3] <- writeBin(1252L, raw(), size = 4, endian = "little")
  val <- grepRaw("n10rduEn10rd", raw, fixed = TRUE)
  raw[val + 0:11] <- as.raw(c(0x4e, 0xf6, 0x72, 0x64, 0xfc, 0xc4, 0xd6, 0xdf,
                              0x61, 0x62, 0x63, 0x64))

  tmp <- tempfile(fileext = ".sav")
  on.exit(unlink(tmp))
  writeBin(raw, tmp)

  got <- attr(read_sav(tmp), "fileattrs")$Umlaut
  expect_equal(Encoding(got), "UTF-8")
  expect_identical(got, "N\u00f6rd\u00fc\u00c4\u00d6\u00dfabcd")
})

test_that("variable attributes left behind for a renamed variable are dropped", {
  fl <- system.file("extdata", "attributes-stale.sav", package = "readspss")
  d <- read_sav(fl)

  expect_equal(names(d), c("OLDX", "name"))

  varattrs <- attr(d, "varattrs")
  expect_equal(names(varattrs), "name")
  expect_equal(varattrs$name$bert, "123")
})

test_that("rows and variables can be selected", {

  fl <- system.file("extdata", "testdata.sav", package = "readspss")
  full <- read_sav(fl)

  # generated factor levels depend on the values that are read
  full <- read_sav(fl, convert_factors = FALSE)
  nr <- nrow(full)
  rows <- c(nr, 2, 2, 1, nr + 5)

  expect_equal(nrow(read_sav(fl, select_rows = 0)), 0L)
  expect_equal(names(read_sav(fl, select_rows = 0)), names(full))

  got <- read_sav(fl, select_rows = rows, convert_factors = FALSE)
  ex <- full[c(1, 2, nr), ]
  rownames(got) <- NULL
  rownames(ex) <- NULL
  expect_equal(got, ex, ignore_attr = TRUE)

  pos <- c(3, 1, 3)
  got <- read_sav(fl, select_cols = pos, convert_factors = FALSE)
  expect_equal(names(got), names(full)[c(1, 3)])
  expect_equal(got[[1]], full[[1]])
  expect_equal(nrow(attr(got, "varmatrix")), 2L)

  got <- read_sav(fl, select_cols = names(full)[c(2, 3)], select_rows = 2:3,
                  convert_factors = FALSE)
  expect_equal(names(got), names(full)[2:3])
  expect_equal(got[[1]], full[[2]][2:3])

  got <- read_sav(fl, select_cols = paste(names(full)[2], names(full)[4], sep = ":"),
                  convert_factors = FALSE)
  expect_equal(names(got), names(full)[2:4])

  expect_error(read_sav(fl, select_cols = "nope"), "no variable")
  expect_error(read_sav(fl, select_cols = 1000), "positions")
  expect_error(read_sav(fl, select_rows = -1), "non negative")

  # the dotted name passes the arguments on
  expect_equal(read.sav(fl, select_cols = 1:2, select_rows = 1:2),
               read_sav(fl, select_cols = 1:2, select_rows = 1:2))

  # long strings are one variable, however many parts they have
  nams <- names(full)
  ls <- which(nams == "string_500")
  got <- read_sav(fl, select_cols = "string_500", convert_factors = FALSE)
  expect_equal(got[[1]], full[[ls]])
})

test_that("the kind of the missing values is returned", {

  fl <- system.file("extdata", "electric.sav", package = "readspss")

  raw <- read_sav(fl, use_missings = FALSE, convert_factors = FALSE)
  got <- read_sav(fl, missing_type = TRUE, convert_factors = FALSE)

  mt <- attr(got, "missing")
  expect_equal(names(mt), names(got))
  expect_equal(length(mt[[1]]), nrow(got))

  defs <- attr(raw, "missings")
  vm <- attr(raw, "varmatrix")
  col <- which(vm[, 3] != 0)[1]
  vals <- defs[[1]][-1]

  expect_equal(which(!is.na(mt[[col]])), which(raw[[col]] %in% vals))
  expect_equal(mt[[col]][!is.na(mt[[col]])],
               match(raw[[col]], vals)[!is.na(mt[[col]])])
  expect_equal(is.na(got[[col]]), !is.na(mt[[col]]) | is.na(raw[[col]]))

  # the values stay if they are not converted
  got <- read_sav(fl, missing_type = TRUE, use_missings = FALSE,
                  convert_factors = FALSE)
  expect_equal(got[[col]], raw[[col]])
  expect_equal(which(!is.na(attr(got, "missing")[[col]])),
               which(raw[[col]] %in% vals))

  # the ranges and discrete values of the writer
  d <- data.frame(x = c(1, 2, 3, 4, 5, NA))
  tmp <- tempfile(fileext = ".sav")
  write_sav(d, tmp, missings = list(x = list(range = c(4, 5), value = 2)))
  got <- read_sav(tmp, missing_type = TRUE)
  expect_equal(attr(got, "missing")$x, c(NA, 1L, NA, 4L, 4L, 0L))
  expect_equal(got$x, c(1, NA, 3, NA, NA, NA))

  expect_null(attr(read_sav(fl), "missing", exact = TRUE))
})

test_that("single byte code pages are converted without iconv", {

  tmp <- tempfile(fileext = ".sav")
  write.sav(data.frame(s = c("abcd", "wxyz"), stringsAsFactors = FALSE), tmp,
            compress = FALSE)

  raw <- readBin(tmp, "raw", file.size(tmp))

  # character code in the machine integer info record: type 7, subtype 3,
  # size 4 and 8 values
  head <- writeBin(c(7L, 3L, 4L, 8L), raw())
  cand <- which(raw == head[1])
  rec <- cand[vapply(cand, function(i) {
    i + 11 <= length(raw) && all(raw[i + 0:11] == head[1:12])
  }, NA)][1]

  pos <- rec + 16 + 28
  raw[pos + 0:3] <- writeBin(874L, raw())

  at <- which(raw == charToRaw("a"))
  at <- at[vapply(at, function(i) {
    all(raw[i + 0:3] == charToRaw("abcd"))
  }, NA)][1]
  raw[at + 0:3] <- as.raw(c(0xA1, 0xA2, 0xE0, 0x41))

  tmp2 <- tempfile(fileext = ".sav")
  writeBin(raw, tmp2)

  got <- read.sav(tmp2)
  expect_equal(utf8ToInt(got$s[1]), c(0x0E01L, 0x0E02L, 0x0E40L, 0x41L))
  expect_equal(got$s[2], "wxyz")
})

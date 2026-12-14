#### test 1 ####
if (dir.exists("data"))
  unlink("data", recursive = TRUE)

dir.create("data")

data(cars)

write.sav(cars, filepath = "data/cars.sav")

dd <- read.sav("data/cars.sav")

test_that("integer/numerics", {
    expect_true(all.equal(cars, dd, check.attributes = FALSE))
    })

unlink("data", recursive = TRUE)

#### test 2 ####
if (dir.exists("data"))
  unlink("data", recursive = TRUE)

dir.create("data")

df <- data.frame(V1 = letters, V2 = 1:26, stringsAsFactors = FALSE)

write.sav(df, filepath = "data/df.sav")

dd <- read.sav("data/df.sav")

test_that("character", {
  expect_true(all.equal(dd, df, check.attributes = FALSE))
})

unlink("data", recursive = TRUE)

#### test 3 ####
if (dir.exists("data"))
  unlink("data", recursive = TRUE)

dir.create("data")

df <- data.frame(V1 = letters, V2 = 1:26, stringsAsFactors = FALSE)
lab <- paste0("lab", seq_along(df))


write.sav(df, filepath = "data/df.sav", label = lab)


dd <- read.sav("data/df.sav")

test_that("character and letter mix", {
  expect_true(all.equal(attr(dd, "var.label"), lab, check.attributes = FALSE))
})

unlink("data", recursive = TRUE)


#### test 4 ####
if (dir.exists("data"))
  unlink("data", recursive = TRUE)

dir.create("data")

fl <- system.file("extdata", "hotel.sav", package = "readspss")

dd <- read.sav(fl)
write.sav(dd, "data/hotel.sav")
df <- read.sav("data/hotel.sav")



test_that("factor", {
  expect_true(all.equal(dd, df, check.attributes = FALSE))
})

unlink("data", recursive = TRUE)

#### test 5 ####
if (dir.exists("data"))
  unlink("data", recursive = TRUE)

dir.create("data")

dd <- mtcars

write.por(dd, "data/mtcars.por", add.rownames = TRUE)
df <- read.por("data/mtcars.por", add.rownames = TRUE)



test_that("por", {
  expect_true(all.equal(dd, df, check.attributes = FALSE))
})

unlink("data", recursive = TRUE)


#### test 6 ####
if (dir.exists("data"))
  unlink("data", recursive = TRUE)

dir.create("data")

dd <- mtcars
dd$am <- factor(x = dd$am, levels = c(0, 1), labels = c("auto", "man"))

write.por(dd, "data/mtcars1.por", convert.factors = TRUE)
df1 <- read.por("data/mtcars1.por", convert.factors = TRUE)

write.por(dd, "data/mtcars2.por", convert.factors = FALSE)
df2 <- read.por("data/mtcars2.por", convert.factors = TRUE)
df2$AM <- df2$AM - 1 # was not stored as factor, but was a factor previous

test_that("por", {
  expect_true(all.equal(dd, df1, check.attributes = FALSE))
  expect_true(all.equal(mtcars, df2, check.attributes = FALSE))
})

unlink("data", recursive = TRUE)


#### test 7 ####

### locale test disabled. this breaks constantly on either windows and/or linux
# if (dir.exists("data"))
#   unlink("data", recursive = TRUE)
#
# dir.create("data")
#
# lab <- c("ümläuts", "ÜMLÄUTS")
# dd <- data.frame(v1 = c("ä","ö","ü"), v2 = c("Ä","Ö","Ü"),
#                  stringsAsFactors = FALSE)
# attr(dd, "label") <- lab
#
# write.por(dd, "data/umlauts.por", toEncoding = "CP1252")
# df1 <- read.por("data/umlauts.por")
# df2 <- read.por("data/umlauts.por", fromEncoding = "CP1252")
#
#
# test_that("umlauts", {
#   # unsure how to test that it might be true (depending on the os's encoding)
#   # expect_false(isTRUE(all.equal(dd, df1, check.attributes = FALSE)))
#   expect_true(all.equal(dd, df2, check.attributes = FALSE))
#   expect_true(identical(lab, attr(df2, "label")))
# })
#
# unlink("data", recursive = TRUE)

#### test 8 ####
if (dir.exists("data"))
  unlink("data", recursive = TRUE)

dir.create("data")

# create a more complex test with integers, missings missing integers,
# characters and more iris data
dd <- cbind(iris,
            as.integer(seq_len(nrow(iris))),
            NA,
            as.integer(NA),
            "a",
            iris)
names(dd) <- letters[seq_len(ncol(dd))]
write.sav(dd, "data/iris_unc.sav", compress = FALSE)
write.sav(dd, "data/iris_com.sav", compress = TRUE)
df_unc <- read.sav("data/iris_unc.sav")
df_com <- read.sav("data/iris_com.sav")

# this is a known difference in the import and we can ignore it
df_unc$g <- as.logical(df_unc$g)
df_com$g <- as.logical(df_com$g)

# check filesize of both
fs_unc <- file.info("data/iris_unc.sav")[["size"]]
fs_com <- file.info("data/iris_com.sav")[["size"]]


test_that("compression", {
  expect_true(all.equal(dd, df_unc, check.attributes = FALSE))
  expect_true(all.equal(dd, df_com, check.attributes = FALSE))
  expect_true(fs_com < fs_unc)
})

unlink("data", recursive = TRUE)

#### test 9 ####
if (dir.exists("data"))
  unlink("data", recursive = TRUE)

dir.create("data")

dd <- data.frame(
  N     = 1:2,
  A25  = c(paste0("a1", paste(rep("A", 22), collapse = ""), "a"),
           paste0("a2", paste(rep("X", 10), collapse = ""))),
  A255  = c(paste0("a1", paste(rep("A", 252), collapse = ""), "a"),
            paste0("a2", paste(rep("X", 10), collapse = ""))),
  # A258  = c(paste0("b1", paste(rep("B", 256), collapse = "")),
  #           paste0("b2", paste(rep("Y", 256), collapse = ""))),
  # A2000 = c(paste0("c1", paste(rep("C", 1998), collapse = "")),
  #           paste0("c2", paste(rep("Z", 1998), collapse = ""))),
  stringsAsFactors = FALSE
)

write.sav(dd, "data/dd_u.sav", label = c("A numeric", "A not so long string", "A long string"), compress = FALSE)
write.sav(dd, "data/dd_c.sav", label = c("A numeric", "A not so long string", "A long string"), compress = TRUE)

write.por(dd, "data/dd_p.por")

df_u <- read.sav("data/dd_u.sav")
df_c <- read.sav("data/dd_c.sav")
df_p <- read.por("data/dd_p.por")


test_that("strings", {
  expect_true(all.equal(dd, df_u, check.attributes = FALSE))
  expect_true(all.equal(dd, df_c, check.attributes = FALSE))
  expect_true(all.equal(dd, df_p, check.attributes = FALSE))
})

unlink("data", recursive = TRUE)

#### dates ####
if (dir.exists("data"))
  unlink("data", recursive = TRUE)

dir.create("data")

dd <- data.frame(dat = Sys.Date())

write.sav(dd, "data/dd.sav", compress = TRUE)
write.por(dd, "data/dd.por")
ds <- read.sav("data/dd.sav")
dp <- read.por("data/dd.por")


test_that("dates", {
  expect_true(all.equal(dd, ds, check.attributes = FALSE))
  expect_true(all.equal(dd, dp, check.attributes = FALSE))
})

unlink("data", recursive = TRUE)



#### zsav ####

if (dir.exists("data"))
  unlink("data", recursive = TRUE)

dir.create("data")

dd <- iris

write.sav(dd, "data/dd_unc.sav", compress = FALSE, is_zsav = FALSE)
write.sav(dd, "data/dd_com.sav", compress = TRUE, is_zsav = FALSE)
write.sav(dd, "data/dd_unc.zsav", compress = FALSE, is_zsav = TRUE)
write.sav(dd, "data/dd_com.zsav", compress = TRUE, is_zsav = TRUE)

ds_unc <- read.sav("data/dd_unc.sav")
ds_com <- read.sav("data/dd_com.sav")
dz_unc <- read.sav("data/dd_unc.zsav")
dz_com <- read.sav("data/dd_com.zsav")


test_that("zsav", {
  expect_true(all.equal(dd, ds_unc, check.attributes = FALSE))
  expect_true(all.equal(dd, ds_com, check.attributes = FALSE))
  expect_true(all.equal(dd, dz_unc, check.attributes = FALSE))
  expect_true(all.equal(dd, dz_com, check.attributes = FALSE))
})

unlink("data", recursive = TRUE)

test_that("write por works with negative values", {
  tmp <- tempfile(fileext = ".por")
  d <- data.frame(NUM = c(-1, 1, 2))
  write.por(d, tmp)
  got <- read.por(tmp)
  expect_true(all.equal(got, d, check.attributes = FALSE))
})

test_that("write.por keeps the magnitude exactly", {
  tmp <- tempfile(fileext = ".por")
  d <- data.frame(NUM = c(1e6, 1e9, 1e-5, -1e6, 123456.789))
  write.por(d, tmp)
  got <- read.por(tmp)$NUM

  expect_equal(sign(got), sign(d$NUM))
  expect_true(all(abs(got - d$NUM) / pmax(abs(d$NUM), 1) < 1e-12))
})

test_that("the error is a few ulp, not a wrong number", {
  set.seed(1)
  tmp <- tempfile(fileext = ".por")
  d <- data.frame(NUM = c(runif(500, -1e9, 1e9), 1e6, 123456.789, 1 / 3))
  write.por(d, tmp)
  got <- read.por(tmp)$NUM

  rel <- abs(got - d$NUM) / abs(d$NUM)
  rel <- rel[is.finite(rel)]
  expect_lt(max(rel), 1e-14)
})

test_that("round-trip is within one ulp", {
  # NOT exact, and cannot be: the digit loop stops on `b <= EPSI` with
  # EPSI an absolute threshold on the remaining fraction, so it leaves
  # up to ~2.2e-16 of the mantissa unwritten -- about 1 ulp of the
  # value. Raising the digit count does not change that; the
  # termination rule is the floor, not the digit count.
  #
  # Before the reader fix, 1e6 was 2.33e-10 low, which is ~1000 ulp.
  # That was the accumulate-then-divide overflow, and it is what this
  # test guards against coming back.
  set.seed(1)
  tmp <- tempfile(fileext = ".por")
  d <- data.frame(NUM = c(1e6, 123456.789, -26574736.40935, 1 / 3, 2 / 3,
                          runif(500, -1e9, 1e9)))
  write.por(d, tmp)
  got <- read.por(tmp)$NUM

  rel <- abs(got - d$NUM) / abs(d$NUM)
  expect_lt(max(rel[is.finite(rel)]), 4 * .Machine$double.eps)

  expect_identical(got[1], 1e6)
})

test_that("very long strings, UTF-8 and date times round trip", {
  n <- 6
  dd <- data.frame(
    id = seq_len(n),
    s300 = vapply(seq_len(n), function(i) strrep("x", 250 + i * 20), ""),
    s1000 = vapply(seq_len(n), function(i) strrep("\u00e4b", i * 80), ""),
    umlauts = rep("\u00e4\u00f6\u00fc\u00df\u00e4\u00f6\u00fc\u00df", n),
    edge = c(-100, -99, 0, 150, 151, 152),
    tm = as.POSIXct("2020-01-01 21:30:40", tz = "GMT") + 3600 * seq_len(n),
    stringsAsFactors = FALSE
  )

  for (compress in c(FALSE, TRUE)) {
    for (is_zsav in c(FALSE, TRUE)) {
      tmp <- tempfile(fileext = ".sav")
      write.sav(dd, tmp, compress = compress, is_zsav = is_zsav, tz = "GMT")
      got <- read.sav(tmp)
      expect_equal(got$s300, dd$s300)
      expect_equal(got$s1000, dd$s1000)
      expect_equal(got$umlauts, dd$umlauts)
      expect_equal(got$edge, dd$edge)
      expect_equal(as.numeric(got$tm), as.numeric(dd$tm))
    }
  }
})

test_that("missing value declarations round trip", {
  dd <- data.frame(a = c(1, 2, 99, 4), b = c(1, -5, 7, 8))
  tmp <- tempfile(fileext = ".sav")
  write.sav(dd, tmp)
  x <- read.sav(tmp, use.missings = FALSE)

  vm <- attr(x, "varmatrix")
  vm[1, 3] <- 1
  vm[2, 3] <- 2
  attr(x, "varmatrix") <- vm
  attr(x, "missings") <- list(c(1, 99), c(2, -5, 0))

  tmp2 <- tempfile(fileext = ".sav")
  write.sav(x, tmp2)
  y <- read.sav(tmp2, use.missings = FALSE)
  expect_equal(unname(attr(y, "missings")), unname(attr(x, "missings")))

  z <- read.sav(tmp2)
  expect_true(is.na(z$a[3]))
  expect_true(is.na(z$b[2]))
})

test_that("missing value declarations are not carried to factor codes", {
  dd <- data.frame(a = c(27, 34, 50, 27), b = 1:4)
  tmp <- tempfile(fileext = ".sav")
  write.sav(dd, tmp)
  x <- read.sav(tmp, use.missings = FALSE)
  x$a <- factor(x$a, labels = c("27 y.o.", "34 y.o.", "50 y.o."))

  vm <- attr(x, "varmatrix")
  vm[1, 3] <- -2
  attr(x, "varmatrix") <- vm
  attr(x, "missings") <- list(c(-2, 0, 100))

  tmp2 <- tempfile(fileext = ".sav")
  write.sav(x, tmp2)
  y <- read.sav(tmp2)
  expect_equal(as.character(y$a), as.character(x$a))
})

test_that("variable labels are written per variable", {
  dd <- data.frame(a = 1:3, b = c("x", "y", "z"), c = c(1.5, 2.5, 3.5))
  attr(dd, "var.label") <- c("first", "", "third")
  tmp <- tempfile(fileext = ".sav")
  write.sav(dd, tmp)
  expect_equal(attr(read.sav(tmp), "var.label"), c("first", "", "third"))
})

test_that("leading spaces and segment boundaries are kept", {
  dd <- data.frame(
    s = c("   a", "b   ", "  c  ", "d"),
    stringsAsFactors = FALSE
  )
  dd$l <- c(
    paste0(strrep("x", 254), " ", strrep("y", 20)),
    paste0(strrep("x", 255), strrep(" ", 10), "z"),
    strrep("x", 10),
    ""
  )

  for (compress in c(FALSE, TRUE)) {
    tmp <- tempfile(fileext = ".sav")
    write.sav(dd, tmp, compress = compress)
    got <- read.sav(tmp)
    expect_equal(got$s, c("   a", "b", "  c", "d"))
    expect_equal(got$l, c(dd$l[1:3], ""))
  }
})

test_that("only blanks are removed from the end of strings", {
  dd <- data.frame(s = c("a\n", "b\t", "c\t  ", "d \r\n"),
                   stringsAsFactors = FALSE)

  for (compress in c(FALSE, TRUE)) {
    tmp <- tempfile(fileext = ".sav")
    write_sav(dd, tmp, compress = compress)
    expect_equal(read_sav(tmp)$s, c("a\n", "b\t", "c\t", "d \r\n"))
  }
})

test_that("portable files hold the widths and formats of their variables", {
  tmp <- tempfile(fileext = ".por")
  on.exit(unlink(tmp))

  dd <- data.frame(n = c(1.5, NA), s = c(strrep("a", 255), "b"),
                   e = c("", ""), d = as.Date(c("2020-01-31", NA)),
                   stringsAsFactors = FALSE)
  write_por(dd, tmp)

  con <- file(tmp, "rb")
  raw <- readBin(con, "raw", file.size(tmp))
  close(con)
  txt <- rawToChar(raw[!raw %in% as.raw(c(0, 10, 13))])

  # a string is written with its width and an A format of the same width
  expect_true(grepl("S1/8F/0/1/8F/0/", txt, fixed = TRUE, useBytes = TRUE))
  # numbers are F8.2, dates DATE11
  expect_true(grepl("N5/8/2/5/8/2/", txt, fixed = TRUE, useBytes = TRUE))
  expect_true(grepl("DK/B/0/K/B/0/", txt, fixed = TRUE, useBytes = TRUE))

  res <- read_por(tmp)
  expect_equal(res$S, dd$s)
  expect_equal(res$E, dd$e)
  expect_equal(res$N, dd$n)
})

test_that("a very long string that fills its segments has a last segment of full width", {
  tmp <- tempfile(fileext = ".sav")
  on.exit(unlink(tmp))

  for (w in c(504L, 756L)) {
    dd <- data.frame(s = c(strrep("a", w), "b"), stringsAsFactors = FALSE)
    write_sav(dd, tmp, compress = FALSE)

    con <- file(tmp, "rb")
    raw <- readBin(con, "raw", file.size(tmp))
    close(con)

    # variable records of strings with a width of 255
    pat <- as.raw(c(2, 0, 0, 0, 255, 0, 0, 0))
    hits <- which(raw == pat[1])
    hits <- hits[vapply(hits, function(i) all(raw[i + 0:7] == pat), NA)]
    expect_length(hits, as.integer(ceiling(w / 252)))

    expect_equal(read_sav(tmp)$s, dd$s)
  }
})

test_that("the dictionary of very long strings is laid out as SPSS expects", {
  tmp <- tempfile(fileext = ".sav")
  on.exit(unlink(tmp))

  for (w in c(256L, 503L, 504L, 505L, 756L, 1008L, 9500L, 32767L)) {
    dd <- data.frame(id = 1:2, "Long Text" = c(strrep("a", w), "b"),
                     check.names = FALSE, stringsAsFactors = FALSE)
    write_sav(dd, tmp, compress = FALSE)

    con <- file(tmp, "rb")
    raw <- readBin(con, "raw", file.size(tmp))
    close(con)

    # walk the variable records of the dictionary
    pos <- 177L
    width <- integer()
    name <- character()
    while (readBin(raw[pos + 0:3], "integer", endian = "little") == 2L) {
      vtype <- readBin(raw[pos + 4:7], "integer", endian = "little")
      hlabel <- readBin(raw[pos + 8:11], "integer", endian = "little")
      nmiss <- readBin(raw[pos + 12:15], "integer", endian = "little")
      name <- c(name, trimws(rawToChar(raw[pos + 24:31])))
      width <- c(width, vtype)
      pos <- pos + 32L
      if (hlabel == 1L) {
        len <- readBin(raw[pos + 0:3], "integer", endian = "little")
        pos <- pos + 4L + as.integer(ceiling(len / 4) * 4)
      }
      pos <- pos + 8L * abs(nmiss)
    }

    # continuation records of wide strings have the type -1
    real <- width != -1L
    name <- name[real]
    width <- width[real]

    nseg <- as.integer(ceiling(w / 252))
    seg <- 2L:(nseg + 1L)

    # the first segment carries the upper case long name, the others its
    # first letters and a suffix. Every name is unique
    expect_equal(name[seg[1]], "LONGTEXT", info = w)
    expect_true(all(startsWith(name[seg[-1]], "LONGT")), info = w)
    expect_false(anyDuplicated(name) > 0L, info = w)
    expect_length(name, nseg + 1L)

    # all segments are 255 wide, the last holds the rest, but a last segment
    # of 252 bytes has to be 255 wide as well
    rest <- w - 252L * (nseg - 1L)
    expect_equal(width[seg], c(rep(255L, nseg - 1L), if (rest == 252L) 255L else rest),
                 info = w)

    expect_equal(read_sav(tmp)[[2]], dd[[2]], info = w)
  }
})

test_that("file endings are matched case insensitively", {
  dd <- data.frame(a = 1:2, s = c("a", "b"), stringsAsFactors = FALSE)

  sav <- tempfile(fileext = ".SAV")
  write_sav(dd, sav)
  expect_equal(read_sav(sav)$a, dd$a)

  zsav <- tempfile(fileext = ".ZSAV")
  write_sav(dd, zsav)
  magic <- rawToChar(readBin(zsav, "raw", 8))
  expect_equal(magic, "$FL3@(#)")
  expect_equal(read_sav(zsav)$a, dd$a)

  por <- tempfile(fileext = ".POR")
  write_por(dd, por)
  expect_equal(read_por(por)[[1]], dd$a)
})

test_that("write_sav() reports files that cannot be created", {
  dd <- data.frame(a = 1)
  expect_error(write_sav(dd, file.path(tempdir(), "no_such_dir", "x.sav")),
               "Could not open")
})

test_that("value labels longer than 120 bytes are trimmed", {
  tmp <- tempfile(fileext = ".sav")
  on.exit(unlink(tmp))

  dd <- data.frame(f = factor(c(strrep("x", 130), "b")))
  expect_warning(write_sav(dd, tmp), "Trimmed to 120 bytes")
  expect_equal(max(nchar(levels(read_sav(tmp)$f), type = "bytes")), 120L)

  # a character is not cut in the middle. The warning is given once
  dd <- data.frame(f = factor(c(strrep("\u00e4", 100), strrep("\u00f6", 100))))
  expect_warning(write_sav(dd, tmp), "Trimmed to 120 bytes")
  lev <- levels(read_sav(tmp)$f)
  expect_true(all(validUTF8(lev)))
  expect_equal(nchar(lev, type = "bytes"), c(120L, 120L))
})

test_that("missing values of long strings are written with rownames", {
  tmp <- tempfile(fileext = ".sav")
  on.exit(unlink(tmp))

  dd <- data.frame(a = 1:2, s = c(strrep("a", 300), strrep("b", 300)),
                   stringsAsFactors = FALSE)
  write_sav(dd, tmp, missings = list(s = "b"))
  dd <- read_sav(tmp)
  expect_equal(names(attr(dd, "lmissing")), "s")

  write_sav(dd, tmp, add_rownames = TRUE)
  expect_equal(attr(read_sav(tmp), "lmissing"), attr(dd, "lmissing"))
})

test_that("time differences and hms are written as times", {
  tmp <- tempfile(fileext = ".sav")
  on.exit(unlink(tmp))

  hms <- structure(c(3600, 90061), units = "secs", class = c("hms", "difftime"))
  dd <- data.frame(m = as.difftime(c(1, 2.5), units = "mins"), h = hms,
                   d = as.difftime(c(1, 2.5), units = "days"))
  write_sav(dd, tmp)
  res <- read_sav(tmp)

  expect_s3_class(res$m, "difftime")
  expect_equal(as.numeric(res$m, units = "secs"), c(60, 150))
  expect_equal(as.numeric(res$d, units = "secs"), c(86400, 216000))
  expect_equal(as.character(res$h), c("01:00:00", "25:01:01"))
  expect_equal(attr(res, "varmatrix")[, 6], c(25, 21, 25))
})

test_that("strings with more than 36 segments get names", {
  tmp <- tempfile(fileext = ".sav")
  on.exit(unlink(tmp))

  dd <- data.frame(s = c(strrep("a", 9500), strrep("b", 32767)),
                   stringsAsFactors = FALSE)
  write_sav(dd, tmp)

  expect_equal(read_sav(tmp)$s, dd$s)
})

test_that("short names follow the long names and very long strings are named after them", {
  tmp <- tempfile(fileext = ".sav")
  on.exit(unlink(tmp))

  dd <- data.frame(id = 1:2, long = c(strrep("a", 300), strrep("b", 600)))
  names(dd)[1] <- "Id Number"
  dd$"Id Number Two" <- 3:4
  write_sav(dd, tmp, compress = FALSE)

  con <- file(tmp, "rb")
  raw <- readBin(con, "raw", file.size(tmp))
  close(con)
  txt <- rawToChar(raw[raw != as.raw(0)])

  expect_true(grepl("LONG=long", txt, fixed = TRUE, useBytes = TRUE))
  expect_true(grepl("LONG=00600", txt, fixed = TRUE, useBytes = TRUE))
  expect_equal(names(read_sav(tmp)), names(dd))
})

test_that("variable labels above 255 bytes are truncated", {
  dd <- data.frame(a = 1:2)
  attr(dd, "var.label") <- strrep("\u00e4", 200)
  tmp <- tempfile(fileext = ".sav")
  expect_warning(write.sav(dd, tmp), "truncated")
  expect_equal(nchar(attr(read.sav(tmp), "var.label"), "bytes"), 254L)
})

test_that("snake_case and dotted writers agree", {
  dd <- data.frame(a = 1:3, b = c("x", "\u00e4", "z"))
  t1 <- tempfile(fileext = ".sav")
  t2 <- tempfile(fileext = ".sav")
  p1 <- tempfile(fileext = ".por")
  p2 <- tempfile(fileext = ".por")
  on.exit(unlink(c(t1, t2, p1, p2)))

  stamps <- c("filetime", "filedate", "datestamp", "timestamp")
  unstamped <- function(x) {
    for (a in stamps)
      attr(x, a) <- NULL
    x
  }

  write.sav(dd, t1, add.rownames = TRUE)
  write_sav(dd, t2, add_rownames = TRUE)
  expect_identical(unstamped(read_sav(t1)), unstamped(read_sav(t2)))

  write.por(dd, p1, toEncoding = "CP1252")
  write_por(dd, p2, to_encoding = "CP1252")
  expect_identical(unstamped(read_por(p1)), unstamped(read_por(p2)))

  expect_error(write_sav(dd), "need a path")
  expect_error(write.sav(dd), "need a path")
})

test_that("user defined missing values are written", {

  n <- 50
  d <- data.frame(
    id = seq_len(n),
    x = c(-5, -4, rep(1, n - 2)),
    y = rep(c(-9, -8, 1, 2, 3), length.out = n),
    s4 = rep(c("a", "N/A", "bb", ""), length.out = n),
    s20 = rep(c("none", "a longer value 1", "x"), length.out = n),
    s300 = rep(c("zz", strrep("q", 300), "k"), length.out = n),
    stringsAsFactors = FALSE
  )

  mis <- list(
    id = list(range = c(40, 45), value = 5),
    x = list(range = c(-Inf, -3)),
    y = c(-9, -8),
    s4 = "N/A",
    s20 = "none",
    s300 = "zz"
  )

  for (compress in c(FALSE, TRUE)) {
    tmp <- tempfile(fileext = ".sav")
    write_sav(d, tmp, compress = compress, missings = mis)

    got <- read_sav(tmp, use_missings = FALSE)
    expect_equal(got$y, d$y)
    expect_equal(got$s300, d$s300)

    m <- attr(got, "missings")
    expect_equal(length(m), 4L)
    expect_equal(m[[1]], c(-3, 40, 45, 5))
    expect_equal(m[[2]][1:2], c(-2, -.Machine$double.xmax + 2^971))
    expect_true(m[[2]][2] > -.Machine$double.xmax)
    expect_equal(m[[2]][3], -3)
    expect_equal(m[[3]], c(2, -9, -8))
    expect_equal(m[[4]], c(1, "N/A"))

    lm <- attr(got, "lmissing")
    expect_equal(lm$s20, "none")
    expect_equal(lm$s300, "zz")

    na <- read_sav(tmp)
    expect_equal(which(is.na(na$y)), which(d$y %in% c(-9, -8)))
    expect_equal(which(is.na(na$x)), 1:2)
    expect_equal(which(is.na(na$id)), c(5, 40:45))
    expect_equal(which(is.na(na$s4)), which(d$s4 == "N/A"))
  }

  # the missings read from a file are written again
  tmp <- tempfile(fileext = ".sav")
  write_sav(d, tmp, missings = mis)
  got <- read_sav(tmp, use_missings = FALSE)
  tmp2 <- tempfile(fileext = ".sav")
  write_sav(got, tmp2)
  got2 <- read_sav(tmp2, use_missings = FALSE)
  expect_equal(attr(got2, "missings"), attr(got, "missings"))
  expect_equal(attr(got2, "lmissing"), attr(got, "lmissing"))

  tmp <- tempfile(fileext = ".sav")
  expect_error(write_sav(d, tmp, missings = list(nope = 1)), "no variable")
  expect_error(write_sav(d, tmp, missings = list(y = 1:4)), "one to three")
  expect_error(write_sav(d, tmp, missings = list(s4 = 1)), "character")
  expect_error(write_sav(d, tmp, missings = list(s4 = "123456789")), "8 bytes")
  expect_error(write_sav(d, tmp, missings = list(y = list(range = c(2, 1)))),
               "ordered")
  expect_error(write_sav(d, tmp, missings = list(s4 = list(range = c(1, 2)))),
               "ranges")
})

test_that("very long strings with multi byte characters are joined", {

  s <- c(
    strrep("\u00e4\u00f6", 400),
    strrep("a\u00e4", 301),
    "x"
  )
  d <- data.frame(s = s, stringsAsFactors = FALSE)

  for (compress in c(FALSE, TRUE)) {
    tmp <- tempfile(fileext = ".sav")
    write_sav(d, tmp, compress = compress)
    expect_silent(got <- read_sav(tmp))
    expect_equal(got$s, s)
    expect_equal(Encoding(got$s[1]), "UTF-8")
  }
})

test_that("writers stop on invalid input", {

  d <- data.frame(a = 1:2, b = c("x", "y"), stringsAsFactors = FALSE)
  tmp <- tempfile(fileext = ".sav")
  por <- tempfile(fileext = ".por")

  expect_error(write_sav(d), "need a path")
  expect_error(write_sav(list(1), tmp), "must be a data.frame")
  expect_error(write_sav(d, tmp, label = c("a", "b", "c")), "ncols differ")

  long <- d
  names(long)[1] <- strrep("a", 65)
  expect_error(write_sav(long, tmp), "longer than 64 bytes")

  lst <- d
  lst$l <- I(list(1, 2))
  expect_error(write_sav(lst, tmp), "unsupported class")

  expect_error(write_sav(d, tmp, missings = 1), "named list")
  expect_error(write_sav(d, tmp, missings = list(a = "x")), "numeric values")
  expect_error(write_sav(d, tmp, missings = list(b = 1)), "character values")
  expect_error(write_sav(d, tmp, missings = list(b = strrep("z", 9))),
               "limited to 8 bytes")

  expect_error(write_sav(d, tmp, disppar = matrix(1, 2, 2)), "three columns")
  expect_error(write_sav(d, tmp, disppar = matrix(1, 3, 3)), "one row per")

  expect_error(write_por(d), "need a path")
  expect_error(write_por(list(1), por), "must be a data.frame")
  expect_error(write_por(d, por, label = c("a", "b", "c")), "ncols differ")
  expect_error(write_por(data.frame(s = strrep("a", 300)), por),
               "not yet implemented")
})

test_that("long labels are written to por files", {
  por <- tempfile(fileext = ".por")
  lab <- strrep("x", 300)
  write_por(data.frame(a = 1:2), por, label = lab)
  expect_equal(attr(read_por(por), "label"), lab)
})

test_that("por files keep value labels, date times and distinct names", {
  por <- tempfile(fileext = ".por")
  on.exit(unlink(por))

  dd <- data.frame(
    f1 = factor(c("a", "b", "a")),
    f2 = factor(c("x", "y", "z")),
    t = as.POSIXct(c("2020-01-01 10:11:12", "1900-06-30 23:59:59", NA),
                   tz = "GMT"),
    variable1 = 1:3,
    variable2 = 4:6
  )
  write_por(dd, por)
  got <- read_por(por)

  expect_equal(names(got), c("F1", "F2", "T", "VARIABLE", "VARIABL1"))
  expect_equal(got$F1, dd$f1)
  expect_equal(got$F2, dd$f2)
  expect_equal(got$T, dd$t)
  expect_equal(got$VARIABL1, dd$variable2)

  # the clock time of the time zone is stored
  write_por(dd["t"], por, tz = "Europe/Berlin")
  expect_equal(read_por(por)$T,
               as.POSIXct(c("2020-01-01 11:11:12", "1900-07-01 00:59:59", NA),
                          tz = "GMT"))
})

test_that("por files round trip characters covered by to_encoding", {
  por <- tempfile(fileext = ".por")
  on.exit(unlink(por))

  dd <- data.frame(s = c("a\u00e4\u00f6\u00fc\u00df", "plain"),
                   stringsAsFactors = FALSE)

  # read_por() returns text in the session encoding
  skip_if(anyNA(iconv(dd$s, "UTF-8", "")),
          "the session encoding cannot hold the characters")

  expect_silent(write_por(dd, por))
  expect_equal(read_por(por)[[1]], dd$s)
})

test_that("por files hex escape characters not covered by to_encoding", {
  por <- tempfile(fileext = ".por")
  on.exit(unlink(por))

  dd <- data.frame(s = c(paste0("a", intToUtf8(0x1F600), "b"), "plain"),
                   stringsAsFactors = FALSE)
  expect_warning(write_por(dd, por),
                 "replaced by hex codes of their original bytes")

  got <- read_por(por)
  expect_equal(got[[1]][2], "plain")
  expect_true(grepl("^a<[0-9a-f]{2}>", got[[1]][1]))

  # the width is that of the written string a<f0><9f><98><80>b, 18 in base 30
  raw <- readBin(por, "raw", file.size(por))
  txt <- rawToChar(raw[!raw %in% as.raw(c(10, 13))])
  expect_true(grepl("7I/1/S", txt, fixed = TRUE, useBytes = TRUE))

  # a string that fits before the conversion may not fit after it
  long <- data.frame(s = paste0(strrep("a", 250), intToUtf8(0x1F600)),
                     stringsAsFactors = FALSE)
  expect_error(suppressWarnings(write_por(long, por)),
               "Strings longer than 255")
})

test_that("big endian files are written and read", {

  d <- data.frame(
    a = c(1.5, NA, 3),
    b = c("x", "yy", ""),
    d = as.Date("2020-01-01") + 0:2,
    t = as.POSIXct("2020-01-01 01:02:03", tz = "GMT") + 0:2,
    s = c(strrep("a", 300), "b", "c"),
    f = factor(c("u", "v", "u")),
    stringsAsFactors = FALSE
  )
  d$dur <- as.difftime(c(1, 2, 3), units = "hours")
  attr(d$a, "label") <- "a label"

  files <- expand.grid(ext = c("sav", "zsav"), compress = c(FALSE, TRUE),
                       stringsAsFactors = FALSE)
  le <- be <- character(nrow(files))

  for (i in seq_len(nrow(files))) {
    le[i] <- tempfile(fileext = paste0(".", files$ext[i]))
    be[i] <- tempfile(fileext = paste0(".", files$ext[i]))
    write_sav(d, le[i], compress = files$compress[i], missings = list(s = "b"))
  }

  # the writer uses the byte order of the system, set the other one here
  ns <- asNamespace("readspss")
  trace("writesav", quote(big_endian <- TRUE), where = ns, print = FALSE)
  on.exit(untrace("writesav", where = ns), add = TRUE)
  for (i in seq_len(nrow(files)))
    write_sav(d, be[i], compress = files$compress[i], missings = list(s = "b"))

  for (i in seq_len(nrow(files))) {
    # layout code 2 as int32
    expect_equal(readBin(le[i], "raw", 68L)[65:68], as.raw(c(2, 0, 0, 0)))
    expect_equal(readBin(be[i], "raw", 68L)[65:68], as.raw(c(0, 0, 0, 2)))

    expect_silent(got_le <- read_sav(le[i]))
    expect_silent(got_be <- read_sav(be[i]))

    expect_equal(attr(got_be, "varmatrix"), attr(got_le, "varmatrix"))
    expect_equal(attr(got_be, "lmissing"), list(s = "b"))
    for (nam in names(d))
      expect_equal(got_be[[nam]], got_le[[nam]])
    expect_equal(c(attr(got_le, "endian"), attr(got_be, "endian")), c(2, 1))
    expect_equal(got_be$d, d$d)
    expect_equal(got_be$t, d$t)
    expect_equal(got_be$s, replace(d$s, 2, NA))
  }
})

test_that("dates and times are converted", {
  expect_equal(convert_to_date(13797216000), as.Date("2020-01-01"))
  expect_equal(convert_to_datetime(13797219723),
               as.POSIXct("2020-01-01 01:02:03", tz = "GMT"))
})

test_that("encrypted files are written and read", {

  d <- data.frame(a = c(1.5, NA, 3), b = c("x", "yy", "z"),
                  stringsAsFactors = FALSE)
  attr(d$a, "label") <- "a label"

  f <- tempfile(fileext = ".sav")
  write_sav(d, f, pass = "pspp")

  expect_equal(readBin(f, "raw", 20L)[9:20],
               charToRaw("ENCRYPTEDSAV"))

  expect_true(all.equal(read_sav(f, pass = "pspp"), d,
                        check.attributes = FALSE))
  expect_error(read_sav(f, pass = "wrong"))

  expect_warning(write_sav(d, f, pass = strrep("x", 11)), "10 characters")
})

test_that("non-ASCII passwords are rejected", {
  d <- data.frame(a = 1:2)
  f <- tempfile(fileext = ".sav")
  expect_error(write_sav(d, f, pass = "p\u00e4sswort"), "ASCII")
  expect_error(write_sav(d, f, pass = "pass\tword"), "ASCII")
  expect_silent(write_sav(d, f, pass = "Secr3t!Pw"))
})

test_that("por files round trip missing values", {
  por <- tempfile(fileext = ".por")
  on.exit(unlink(por))

  dd <- data.frame(a = c(1, 99, 3), b = c(0.5, 2.5, -1.5),
                   s = c("x", "none", "y"), stringsAsFactors = FALSE)
  attr(dd, "missings") <- list(A = 99, B = 2.5, S = "none")
  write_por(dd, por)

  got <- read_por(por, use_missings = FALSE)
  expect_equal(got$A, dd$a)
  expect_equal(unname(unlist(attr(got, "missings"))), c("99", "2.5", "none"))
  expect_equal(unlist(lapply(attr(got, "missings"), names)), c("A", "B", "S"))

  got <- read_por(por)
  expect_equal(got$A, c(1, NA, 3))
  expect_equal(got$B, c(0.5, NA, -1.5))
  expect_equal(got$S, c("x", NA, "y"))
})

test_that("por files write logical and time columns", {
  por <- tempfile(fileext = ".por")
  on.exit(unlink(por))

  dd <- data.frame(l = c(TRUE, NA, FALSE))
  dd$d <- as.difftime(c(1, 2, 3), units = "mins")
  dd$h <- structure(c(60, 120, NA), units = "secs",
                    class = c("hms", "difftime"))
  write_por(dd, por)

  got <- read_por(por)
  expect_equal(got$L, c(1, NA, 0))
  expect_equal(as.numeric(got$D, units = "secs"), c(60, 120, 180))
  expect_equal(got$H, c("00:01:00", "00:02:00", NA))
})

test_that("por files reject unsupported input", {
  por <- tempfile(fileext = ".por")
  on.exit(unlink(por))

  dd <- data.frame(x = 1:2)
  dd$z <- list(1, 2)
  expect_error(write_por(dd, por), "column Z has an unsupported class")
  expect_error(write_por(1:3, por), "dat must be a data.frame")
  expect_error(write_por(data.frame(x = 1)), "need a path")
})

test_that("por files write unusual variable names", {
  por <- tempfile(fileext = ".por")
  on.exit(unlink(por))

  dd <- data.frame(1:2, 3:4, 5:6, 7:8, check.names = FALSE)
  names(dd) <- c("1abc", "", "longvariablename1", "longvariablename2")
  write_por(dd, por)

  expect_equal(names(read_por(por)),
               c("VAR1ABC", "VAR", "LONGVARI", "LONGVAR1"))
})

test_that("por files write variable labels", {
  por <- tempfile(fileext = ".por")
  on.exit(unlink(por))

  dd <- data.frame(a = 1:2, b = c("u", "v"), stringsAsFactors = FALSE)

  # labels from the attribute
  attr(dd, "label") <- c("first", "second")
  write_por(dd, por)
  expect_equal(attr(read_por(por), "label"), c("first", "second"))

  expect_error(write_por(dd, por, label = "one"),
               "label and ncols differ")

  # an empty attribute means no labels
  attr(dd, "label") <- character(0)
  write_por(dd, por)
  expect_equal(attr(read_por(por), "label"), c("", ""))
})

test_that("por files can be written without a conversion", {
  por <- tempfile(fileext = ".por")
  on.exit(unlink(por))

  dd <- data.frame(s = c("abc", "de"), stringsAsFactors = FALSE)
  write_por(dd, por, to_encoding = "")
  expect_equal(read_por(por)$S, dd$s)
})

test_that("por files store integers exactly and pad strings to the width", {
  por <- tempfile(fileext = ".por")
  on.exit(unlink(por))

  dd <- data.frame(i = c(99, 30, 31, 900, 2^40 + 1, -99),
                   s = c("x", "none", "ab", "", "abc", "d"),
                   stringsAsFactors = FALSE)
  write_por(dd, por)

  # base 30 digits without a fraction or an exponent, 99 is 39 and 900 is 100,
  # the strings are padded to four bytes
  raw <- readBin(por, "raw", file.size(por))
  txt <- rawToChar(raw[!raw %in% as.raw(c(10, 13))])
  expect_true(grepl(paste0("39/4/x   10/4/none11/4/ab  100/4/    ",
                           "1K87BMQCH/4/abc -39/4/d   Z"),
                    txt, fixed = TRUE, useBytes = TRUE))

  got <- read_por(por)
  expect_identical(got$I, dd$i)
  expect_identical(got$S, dd$s)
})

# writes a copy of a por file with records added behind the product record and
# in front of the data record, the file is wrapped to lines of 80 characters
# again. The first value of the first variable must be 7.
por_with_records <- function(por, before_data = "", after_product = "",
                             from = "", to = "") {
  x <- gsub("[\r\n]", "", rawToChar(readBin(por, "raw", file.size(por))))
  prod <- "115/readspss reads and writes por files"
  x <- sub(prod, paste0(prod, after_product), x, fixed = TRUE)
  x <- sub("/F7/", paste0("/", before_data, "F7/"), x, fixed = TRUE)
  if (nzchar(from))
    x <- sub(from, to, x, fixed = TRUE)
  x <- sub("Z+$", "", x)
  x <- paste0(x, strrep("Z", 80 - nchar(x) %% 80))
  starts <- seq(1, nchar(x), by = 80)
  out <- tempfile(fileext = ".por")
  writeLines(substring(x, starts, starts + 79), out, sep = "\r\n")
  out
}

test_that("por files read records the writer does not create", {
  por <- tempfile(fileext = ".por")
  on.exit(unlink(por))

  dd <- data.frame(a = c(7, 2, 3, 10, 25, 6), b = c(1, 2, 9, 10, 25, 12.5))
  write_por(dd, por)
  # range of missing values, bounds are numbers and not text
  f <- por_with_records(por, "B5/K/")
  expect_equal(attr(read_por(f, use_missings = FALSE), "varrange")$B, c(5, 20))
  expect_equal(read_por(f)$B, c(1, 2, NA, NA, 25, NA))
  expect_equal(read_por(f)$A, dd$a)

  # up to and from a value
  expect_equal(read_por(por_with_records(por, "95/"))$B, c(NA, NA, 9, 10, 25, 12.5))
  expect_equal(read_por(por_with_records(por, "A5/"))$B, c(1, 2, NA, NA, NA, NA))

  # author, extra, weight and documentation records
  f <- por_with_records(por, "61/AE2/5/hello5/world", "26/author35/extra")
  got <- read_por(f)
  expect_equal(unlist(attr(got, "file_info")),
               c("readspss reads and writes por files", "author", "extra"))
  expect_equal(unlist(attr(got, "weightvars")), "A")
  expect_equal(unlist(attr(got, "doc")), c("hello", "world"))

  # format types of some files are shifted by 82
  f <- por_with_records(por, from = "70/1/A5/8/2/5/8/2/", to = "70/1/A2R/8/2/2R/8/2/")
  expect_equal(unname(attr(read_por(f), "fmt")[1, 1]), 5)
})

test_that("por files with damaged records are rejected", {
  por <- tempfile(fileext = ".por")
  on.exit(unlink(por))

  dd <- data.frame(a = c(7, 2, 3), b = c("x", "yy", "zzz"),
                   stringsAsFactors = FALSE)
  write_por(dd, por)
  len <- "Invalid string length"
  expect_error(read_por(por_with_records(por, after_product = "2-1/")), len)
  expect_error(read_por(por_with_records(por, after_product = "3-1/")), len)
  expect_error(read_por(por_with_records(por, "6-1/")), len)
  expect_error(read_por(por_with_records(por, "C-1/")), len)
  expect_error(read_por(por_with_records(por, "E-1/")), "Invalid number of document lines")
  expect_error(read_por(por_with_records(por, "E1/-1/")), len)
  expect_error(read_por(por_with_records(por, "Q")), "Unknown record type Q")
  expect_error(read_por(por_with_records(por, from = "A8/", to = "A-1/")), len)
  expect_error(read_por(por_with_records(por, from = "70/1/A", to = "70/-1/A")), len)
  expect_error(read_por(por_with_records(por, "8-1/")), len)

  expect_error(read_por(por_with_records(por, "D-1/")), "Invalid number of label sets")
  expect_error(read_por(por_with_records(por, "D1/-1/")), len)
  expect_error(read_por(por_with_records(por, "D1/1/A-1/")), "Invalid number of labels")
  expect_error(read_por(por_with_records(por, "D0/0/")), "Value labels without a variable")
  expect_error(read_por(por_with_records(por, "D1/1/Q0/")), "Value labels for an unknown")
  expect_error(read_por(por_with_records(por, from = "42/", to = "49/")),
               "number of variables in the data record is invalid")

  # not a por file
  txtfile <- tempfile(fileext = ".por")
  on.exit(unlink(txtfile), add = TRUE)
  writeLines(strrep("hello world ", 40), txtfile)
  expect_error(read_por(txtfile), "not an SPSS por file")
})

test_that("por files whose lines lost their trailing blanks are read", {
  por <- tempfile(fileext = ".por")
  on.exit(unlink(por))

  dd <- data.frame(a = 1:40, s = c(rep("x", 39), "abcdefghijkl"),
                   stringsAsFactors = FALSE)
  write_por(dd, por)

  # some hosts strip trailing blanks of the lines, the strings are padded
  lines <- readLines(por, warn = FALSE)
  stripped <- sub(" +$", "", lines)
  expect_true(any(stripped != lines))

  writeLines(stripped, por)
  expect_equal(read_por(por)$S, dd$s)
})

test_that("por files are read with their options", {
  por <- tempfile(fileext = ".por")
  txt <- tempfile(fileext = ".txt")
  on.exit(unlink(c(por, txt)))

  dd <- data.frame(a = c(7, 2, 3, 10, 25, 6), b = c(1, 2, 9, 10, 25, 12.5))
  write_por(dd, por)

  # the file ending is checked
  file.copy(por, txt)
  expect_warning(got <- read_por(txt), "File ending is not por")
  expect_null(got)
  expect_equal(read_por(txt, override = TRUE)$A, dd$a)
  expect_message(read_por(file.path(tempdir(), "missing.por")),
                 "File not found")

  # no conversion of the strings
  expect_equal(read_por(por, encoding = FALSE)$A, dd$a)

  # no cases
  write_por(dd[0, ], por)
  expect_message(got <- read_por(por), "file contains no data")
  expect_equal(nrow(got), 0L)

  # a label set that misses some values
  write_por(dd, por)
  f <- por_with_records(por, "D1/1/B1/1/1/u")
  expect_warning(read_por(f, generate_factors = FALSE),
                 "Missing factor labels")
  got <- read_por(f)
  expect_s3_class(got$B, "factor")
  expect_equal(as.character(got$B), c("u", "2", "9", "10", "25", "12.5"))
})

test_that("sav files with damaged or unusual records are read", {
  sav <- tempfile(fileext = ".sav")
  on.exit(unlink(sav))

  dd <- data.frame(a = c(1, 2, 3, 4), s = c("x", "yy", "zzz", "w"),
                   stringsAsFactors = FALSE)
  write_sav(dd, sav, compress = FALSE)
  raw <- readBin(sav, "raw", file.size(sav))

  # offset of the first record of subtype 3, behind the variable records
  out <- capture.output(read_sav(sav, debug = TRUE))
  at <- as.integer(sub(".*record 7 at ([0-9]+): subtype 3 .*", "\\1",
                       grep("subtype 3 ", out, value = TRUE)))

  i32 <- function(x) writeBin(as.integer(x), raw(), endian = "little")
  insert <- function(bytes) c(raw[seq_len(at)], bytes, raw[-seq_len(at)])
  patch <- function(offset, bytes) {
    raw[offset + seq_along(bytes)] <- bytes
    raw
  }
  write_raw <- function(bytes) {
    file <- tempfile(fileext = ".sav")
    writeBin(bytes, file)
    file
  }

  # documentation record
  docs <- charToRaw(paste0(sprintf("%-80s", c("first line", "second line")),
                           collapse = ""))
  got <- read_sav(write_raw(insert(c(i32(c(6, 2)), docs))))
  expect_equal(unname(unlist(attr(got, "doc"))), c("first line", "second line"))
  expect_equal(got$a, dd$a)

  # records that are known, but not used
  for (subtype in c(5, 6, 10, 24)) {
    got <- read_sav(write_raw(insert(c(i32(c(7, subtype, 1, 4)),
                                       charToRaw("ABCD")))))
    expect_equal(got$s, dd$s)
  }

  # records that are not known or that have another length than expected
  expect_warning(read_sav(write_raw(insert(c(i32(c(7, 99, 1, 3)),
                                             charToRaw("ABC"))))),
                 "Unknown record of subtype 99")
  expect_warning(read_sav(write_raw(insert(c(i32(c(7, 16, 8, 1)), raw(8))))),
                 "unexpected length")
  expect_warning(read_sav(write_raw(insert(c(i32(c(7, 3, 4, 10)), raw(40))))),
                 "unexpected length")

  expect_error(read_sav(write_raw(insert(i32(c(7, 99, -1, 3))))),
               "Invalid size -1")
  expect_error(read_sav(write_raw(insert(i32(c(6, 100000))))),
               "Invalid number of document lines")
  expect_error(read_sav(write_raw(insert(i32(5)))),
               "Unknown record type 5")

  # header and variable records, the record type 2 starts at 176
  expect_warning(read_sav(write_raw(patch(72, i32(7)))),
                 "Unknown compression flag 7")
  expect_error(read_sav(write_raw(patch(180, i32(300)))),
               "Invalid variable type 300")
  expect_error(read_sav(write_raw(patch(188, i32(9)))),
               "Invalid number of missing values 9")

  # the data part is cut off
  expect_error(read_sav(write_raw(raw[seq_len(length(raw) - 40)])),
               "contains less data")

  # no sav files
  junk <- tempfile(fileext = ".sav")
  on.exit(unlink(junk), add = TRUE)
  writeLines(strrep("hello world ", 20), junk)
  expect_error(read_sav(junk), "Is it no SPSS sav file")

  writeBin(c(charToRaw("ENCRYPTEDSAV"), rep(as.raw(32), 100)), junk)
  expect_error(read_sav(junk), "is encrypted")

  # the compression bias is taken from the file
  write_sav(dd, sav)
  raw <- readBin(sav, "raw", file.size(sav))
  expect_warning(read_sav(write_raw(patch(84, writeBin(101, raw(),
                                                       endian = "little")))),
                 "Found bias = 101")
})

test_that("por files print their records when debug is set", {
  por <- tempfile(fileext = ".por")
  on.exit(unlink(por))

  dd <- data.frame(a = c(1, 99), f = factor(c("u", "v")),
                   s = c("x", "yy"), stringsAsFactors = FALSE)
  attr(dd, "missings") <- list(A = 99)

  expect_silent(write_por(dd, por, label = c("A", "F", "S")))

  out <- capture.output(write_por(dd, por, label = c("A", "F", "S"),
                                  debug = TRUE))
  expect_match(out[1], "^record 7 at [0-9]+: variable \"A\", numeric$")
  expect_true(any(grepl("record 8 at [0-9]+: missing value of variable \"A\"",
                        out)))
  expect_true(any(grepl("record 7 at [0-9]+: variable \"S\", string of width 2",
                        out)))
  expect_true(any(grepl("record C at [0-9]+: label \"S\"", out)))
  expect_true(any(grepl("record D at [0-9]+: value labels \"F\", 2 labels",
                        out)))
  expect_true(any(grepl("record F at [0-9]+: data, 2 cases of 3 variables",
                        out)))
  expect_match(out[length(out)], "^end of data at [0-9]+$")

  got <- read_por(por)
  expect_equal(got$A, c(1, NA))
})

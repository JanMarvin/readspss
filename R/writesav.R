#' write_sav
#'
#' Function to write an SPSS sav or zsav file from a data.frame(). `write.sav()`
#' is the older name of `write_sav()` with the older dotted names of the
#' arguments. It is kept so that existing code keeps working.
#' @param dat _data.frame_ a data.frame to store as SPSS file.
#' @param filepath _string_ full path where and how this file should be
#'  stored
#' @param label _character_ if any provided this must be a vector of
#'  labels. It must be of size `ncol(dat)`. By default the `var.label`
#'  attribute is used, if it exists.
#' @param add_rownames _logical_ If `TRUE`, a new variable rownames
#'  will be added to the sav-file.
#' @param compress _logical_ should compression be used, the default. If TRUE the values
#'  are stored in a bytecode. Small whole numbers and blank strings take a
#'  single byte. Reduces the size of the sav-file.
#' @param convert_dates _logical_ should dates be converted to SPSS format.
#' @param tz _character_ The name of the timezone convert_dates will use.
#' @param debug _logical_ print debug information.
#' @param is_zsav _logical_ explicitly create a zsav file. If the file
#'  ending zsav is used, this is selected as default.
#' @param disppar optional display parameter matrix. It needs one row per
#'  variable of the file and three columns: measure (1 nominal, 2 ordinal,
#'  3 scale), column width and alignment (0 left, 1 right, 2 center).
#' @param missings optional named list of user defined missing values. The
#'  names are variable names. A numeric or character vector of up to three
#'  values defines discrete missing values. For numeric variables
#'  `list(range = c(low, high))` defines a range of missing values, with
#'  `-Inf` and `Inf` for open ranges. A range can be combined with one
#'  further discrete value as `list(range = c(low, high), value = x)`.
#'  Strings of up to 8 bytes and longer strings take discrete values only.
#'  Missings given here replace those found in the attributes of `dat`.
#' @param pass _character_. If supplied, the file is written encrypted with
#'  this password, as `read_sav()` reads with `pass`. Must be printable ASCII.
#'  SPSS truncates the password to 10 bytes, so a longer one is cut, possibly
#'  mid-character, and no longer matches what was typed. This encryption is
#'  weak: there is no salt and the key is derived from the password in a
#'  single, fast step, so a wrong or forgotten password can be recovered by
#'  trying candidates, at around a million candidates per second on ordinary
#'  hardware. Treat it as keeping a casual reader out, not as protecting the
#'  data.
#' @details Strings are written as UTF-8. `difftime` and `hms` columns are
#'  written as seconds. `hms` columns get the format TIME, other time
#'  differences the format DTIME. Strings longer than 255 bytes are
#'  split into segments, as SPSS does. Variable names longer
#'  than 8 characters or in lower case are stored as long variable names.
#'
#'  If `dat` has the attributes `missings` and `varmatrix` as returned by
#'  `read.sav()` with `use_missings = FALSE`, the user defined missing values
#'  are written too, as are the `lmissing` values of long strings.
#'
#' @return `write_sav` returns nothing
#'
#' @export
write_sav <- function(dat, filepath, label, add_rownames = FALSE,
                      compress = TRUE, convert_dates = TRUE, tz = "GMT",
                      debug = FALSE, is_zsav = FALSE, disppar,
                      missings = NULL, pass = NULL) {

  if (missing(filepath))
    stop("need a path")

  filepath <- path.expand(filepath)

  if (!is.data.frame(dat))
    stop("dat must be a data.frame")

  # attributes of a data.frame created by read.sav() ---------------------------
  attrlab  <- attr(dat, "var.label")
  attrmiss <- attr(dat, "missings")
  attrvmat <- attr(dat, "varmatrix")
  attrlmiss <- attr(dat, "lmissing")

  ncols <- ncol(dat)

  if (missing(label)) {
    label <- rep("", ncols)
    if (length(attrlab) == ncols)
      label <- attrlab
  } else if (identical(label, "")) {
    label <- rep("", ncols)
  } else if (length(label) != ncols) {
    stop("label and ncols differ. each col needs a label")
  }

  label <- enc2utf8(as.character(label))
  label[is.na(label)] <- ""

  toolong <- which(nchar(label, type = "bytes") > 255)

  if (length(toolong) > 0) {
    warning("variable labels longer than 255 bytes are truncated.")

    for (i in toolong) {
      while (nchar(label[i], type = "bytes") > 255)
        label[i] <- substr(label[i], 1, nchar(label[i]) - 1)
    }
  }

  if (add_rownames) {
    dat <- data.frame(rownames = rownames(dat), dat, stringsAsFactors = FALSE)
    label <- c("", label)
    ncols <- ncol(dat)
  }

  nams <- enc2utf8(names(dat))

  if (any(nchar(nams, type = "bytes") > 64))
    stop("variable names longer than 64 bytes are not supported")

  # type of every column. Everything that is not known is rejected ------------
  # 0 double, 2 integer/factor/logical, 20 date, 21 time, 22 date and time,
  # 1 string
  class <- integer(ncols)

  for (i in seq_len(ncols)) {
    x <- dat[[i]]
    if (inherits(x, "POSIXt")) {
      class[i] <- 22L
    } else if (inherits(x, "Date")) {
      class[i] <- 20L
    } else if (is.factor(x) || is.logical(x) || is.integer(x)) {
      class[i] <- 2L
    } else if (inherits(x, "hms")) {
      class[i] <- 21L
    } else if (inherits(x, "difftime")) {
      class[i] <- 25L
    } else if (is.numeric(x)) {
      class[i] <- 0L
    } else if (is.character(x)) {
      class[i] <- 1L
    } else {
      stop("column ", nams[i], " has the unsupported class ", class(x)[1])
    }
  }

  # value labels of the factors. Taken prior to any modification
  isfactor <- which(vapply(dat, is.factor, NA))

  labtab <- lapply(isfactor, function(x) {
    ll <- enc2utf8(levels(dat[[x]]))
    codes <- seq_along(ll)
    names(codes) <- ll
    codes
  })

  # strings are written as UTF-8
  for (i in which(class == 1L))
    dat[[i]] <- enc2utf8(dat[[i]])

  # times and time differences (difftime and hms) are stored as seconds
  for (i in which(class %in% c(21L, 25L)))
    dat[[i]] <- as.vector(as.numeric(dat[[i]], units = "secs"))

  # dates and date times are stored as seconds since 1582-10-14. Date times
  # are stored as the clock time of the time zone.
  if (convert_dates) {
    origin <- as.POSIXct("1582-10-14", tz = "GMT")

    for (i in which(class == 20L))
      dat[[i]] <- as.vector(
        julian(dat[[i]], as.Date("1582-10-14", tz = "GMT")) * 24 * 60 * 60
      )

    for (i in which(class == 22L)) {
      lt <- as.POSIXlt(dat[[i]], tz = tz)
      off <- lt$gmtoff

      # the offset to UTC is not always available
      if (is.null(off))
        off <- rep(NA_real_, length(lt))

      miss <- is.na(off) & !is.na(dat[[i]])

      if (any(miss)) {
        clock <- as.POSIXct(format(dat[[i]][miss], "%Y-%m-%d %H:%M:%S",
                                   tz = tz), tz = "GMT")
        off[miss] <- as.numeric(clock) - as.numeric(dat[[i]][miss])
      }

      secs <- as.numeric(dat[[i]]) + off -
        as.numeric(origin)
      dat[[i]] <- secs
    }
  }

  # strings: width in bytes. Widths above 255 are split in segments of 255 data
  # bytes. All segments but the last have a width of 255 ----------------------
  width <- integer(ncols)

  for (i in which(class == 1L)) {
    nb <- nchar(dat[[i]], type = "bytes")
    width[i] <- max(1L, nb, na.rm = TRUE)
  }

  nseg <- ifelse(width > 255L, as.integer(ceiling(width / 252)), 1L)

  # short names ------------------------------------------------------------------
  # the short name is the upper case long name, as long as the name allows it.
  # SPSS joins the segments of very long strings by these names.
  shortnames <- character(length(nams))
  for (i in seq_along(nams)) {
    cand <- toupper(iconv(enc2utf8(nams[i]), "UTF-8", "ASCII", sub = ""))
    cand <- gsub("[^A-Z0-9_.@#$]", "", cand)
    cand <- substr(cand, 1L, 8L)
    if (!nzchar(cand) || !grepl("^[A-Z@#$]", cand))
      cand <- substr(paste0("VAR", cand), 1L, 8L)
    k <- 0L
    base <- cand
    while (cand %in% shortnames[seq_len(i - 1L)]) {
      k <- k + 1L
      cand <- paste0(substr(base, 1L, 8L - nchar(k)), k)
    }
    shortnames[i] <- cand
  }

  LONGVAR <- !identical(shortnames, nams)

  # fields: a column, or a segment of a column --------------------------------
  fcol  <- rep(seq_len(ncols), nseg)
  fseg  <- sequence(nseg)
  first <- fseg == 1L

  fwid <- integer(length(fcol))

  for (i in which(class == 1L)) {
    if (nseg[i] == 1L)
      fwid[fcol == i] <- width[i]
    else
      fwid[fcol == i] <- c(rep(255L, nseg[i] - 1L),
                           width[i] - 252L * (nseg[i] - 1L))
  }

  # SPSS expects a full last segment to be as wide as the others
  fwid[fseg > 1L & fwid == 252L] <- 255L

  foff <- (fseg - 1L) * 255L

  # the segments of a very long string hold 255 data bytes in 256 bytes
  flen <- fwid
  vlsf <- nseg[fcol] > 1L
  flen[vlsf] <- 255L
  lastf <- vlsf & fseg == nseg[fcol]
  flen[lastf] <- width[fcol][lastf] - 255L * (nseg[fcol][lastf] - 1L)

  fname <- shortnames[fcol]
  used  <- fname[first]
  suffix <- c(0:9, LETTERS)
  suffix <- c(suffix, as.vector(outer(suffix, suffix, paste0)))

  for (f in which(!first)) {
    base <- shortnames[fcol[f]]
    done <- FALSE
    for (nch in 5:1) {
      for (sfx in suffix) {
        cand <- paste0(substr(base, 1, nch), sfx)
        if (!(cand %in% used)) {
          fname[f] <- cand
          used <- c(used, cand)
          done <- TRUE
          break
        }
      }
      if (done) break
    }
    if (!done)
      stop("could not create a name for a segment of ", nams[fcol[f]])
  }

  flabel <- label[fcol]
  flabel[!first] <- ""

  # very long strings and long names. The entries of the very long strings are
  # terminated by NUL and TAB. This is done when the record is written.
  longstrings <- character(0)
  vls <- which(nseg > 1L)
  if (length(vls) > 0)
    longstrings <- paste0(shortnames[vls], "=", sprintf("%05d", width[vls]))

  longvarnames <- ""
  if (LONGVAR)
    longvarnames <- paste(paste0(shortnames, "=", nams), collapse = "\t")

  # user defined missing values --------------------------------------------------
  fnmiss <- integer(length(fcol))
  fmiss  <- vector("list", length(fcol))

  if (!is.null(attrmiss) && length(attrmiss) > 0 && !is.null(attrvmat)) {

    nmissvar <- attrvmat[, 3]

    if (NROW(attrvmat) == ncols - add_rownames &&
        sum(nmissvar != 0) == length(attrmiss)) {

      cols <- which(nmissvar != 0) + add_rownames

      for (m in seq_along(cols)) {
        i <- cols[m]
        f <- which(fcol == i & first)
        entry <- attrmiss[[m]]

        if (width[i] > 8L)
          next

        # codes of factors and the seconds of dates are no longer the values
        # the definition was made for
        if (is.factor(dat[[i]]) || class[i] %in% c(20L, 21L, 22L, 25L))
          next

        nm <- as.integer(entry[1])
        vals <- entry[-1]

        if (length(vals) != abs(nm))
          next

        if (class[i] == 1L) {
          vals <- as.character(vals)
        } else {
          vals <- as.numeric(vals)
        }

        fnmiss[f] <- nm
        fmiss[[f]] <- vals
      }

    } else {
      warning("The missings attribute does not match the data. ",
              "User defined missing values are not written.")
    }
  }

  # user defined missing values given as argument --------------------------------
  # long strings keep their missing values in a separate table
  lmiss <- list()
  lattr <- attrlmiss

  if (is.list(lattr) && length(lattr) > 0 && !is.null(names(lattr))) {
    for (m in seq_along(lattr)) {
      i <- match(names(lattr)[m], nams)
      if (!is.na(i) && class[i] == 1L && width[i] > 8L)
        lmiss[[nams[i]]] <- as.character(lattr[[m]])
    }
  }

  if (!is.null(missings)) {

    if (!is.list(missings) || is.null(names(missings)) ||
        any(names(missings) == ""))
      stop("missings must be a named list")

    for (m in seq_along(missings)) {

      i <- match(enc2utf8(names(missings)[m]), nams)

      if (is.na(i))
        stop("missings: no variable named ", names(missings)[m])

      spec <- missings[[m]]
      isrange <- is.list(spec)
      rng <- NULL
      vals <- NULL

      if (isrange) {
        if (!identical(sort(names(spec)), sort(intersect(names(spec),
                                                        c("range", "value")))) ||
            is.null(spec$range))
          stop("missings: ", names(missings)[m],
               " needs the elements range and optionally value")
        rng <- spec$range
        vals <- spec$value
      } else {
        vals <- spec
      }

      if (class[i] == 1L) {
        if (isrange)
          stop("missings: ranges are not available for string ",
               names(missings)[m])
        if (!is.character(vals))
          stop("missings: ", names(missings)[m], " needs character values")
        vals <- enc2utf8(vals)
        if (any(nchar(vals, type = "bytes") > 8L))
          stop("missings: values of ", names(missings)[m],
               " are limited to 8 bytes")
      } else {
        if (!is.numeric(vals) && !is.null(vals) && !is.logical(vals))
          stop("missings: ", names(missings)[m], " needs numeric values")
        if (!is.null(rng) && (!is.numeric(rng) || length(rng) != 2L ||
                              anyNA(rng) || rng[1] > rng[2]))
          stop("missings: range of ", names(missings)[m],
               " needs two ordered numbers")
        vals <- as.numeric(vals)
      }

      if (anyNA(vals) || length(vals) > 3L || (isrange && length(vals) > 1L) ||
          (!isrange && length(vals) < 1L))
        stop("missings: ", names(missings)[m],
             " needs one to three values, or a range with at most one value")

      if (class[i] == 1L && width[i] > 8L) {
        lmiss[[nams[i]]] <- vals
        next
      }

      f <- which(fcol == i & first)

      if (isrange) {
        # LOWEST is the value after -DBL_MAX, which is the system missing
        rng[rng == -Inf] <- -.Machine$double.xmax + 2^971
        rng[rng == Inf]  <-  .Machine$double.xmax
        fnmiss[f] <- if (length(vals)) -3L else -2L
        fmiss[[f]] <- c(rng, vals)
      } else {
        fnmiss[f] <- length(vals)
        fmiss[[f]] <- vals
      }
    }
  }

  if (length(lmiss)) {
    lmissnames <- names(lmiss)
    for (m in seq_along(lmiss)) {
      if (length(lmiss[[m]]) > 3L ||
          any(nchar(lmiss[[m]], type = "bytes") > 8L))
        stop("missings of long string ", lmissnames[m],
             " are limited to three values of 8 bytes")
    }
  }

  # display parameters: measure, width and alignment of every variable ----------
  nfields <- length(fcol)

  if (missing(disppar)) {

    nominal <- vapply(dat, function(x) {
      is.character(x) || is.factor(x) || is.logical(x)
    }, NA)
    measure <- ifelse(nominal[fcol], 1L, 3L)
    colwidth <- ifelse(class[fcol] %in% c(20L, 22L), 10L, 8L)
    alignment <- ifelse(class[fcol] == 1L, 0L, 1L)

    disppar <- cbind(measure, colwidth, alignment)

  } else {

    disppar <- as.matrix(disppar)

    if (NCOL(disppar) != 3)
      stop("disppar needs three columns")

    if (NROW(disppar) == ncols) {
      disppar <- disppar[fcol, , drop = FALSE]
    } else if (NROW(disppar) != nfields) {
      stop("disppar needs one row per variable")
    }
  }

  disppar <- as.integer(c(t(disppar)))

  # value labels point to the first slot of the variable ------------------------
  slots <- ifelse(fwid == 0L, 1L, ceiling(fwid / 8))
  firstslot <- cumsum(c(1L, slots))[seq_len(nfields)]
  haslabel <- as.integer(firstslot[match(isfactor, fcol)])

  # time stamps are written in C locale
  lct <- Sys.getlocale("LC_TIME")
  on.exit(Sys.setlocale("LC_TIME", lct), add = TRUE)
  Sys.setlocale("LC_TIME", "C")
  datestamp <- format(Sys.Date(), "%d %b %y")
  timestamp <- format(Sys.time(), "%H:%M:%S")

  info <- list(
    col = fcol - 1L,
    off = as.integer(foff),
    len = as.integer(flen),
    wid = as.integer(fwid),
    class = class[fcol],
    name = fname,
    label = flabel,
    nmiss = fnmiss,
    miss = fmiss,
    disppar = disppar,
    haslabel = haslabel,
    labtab = labtab,
    product = paste0("readspss ", as.character(utils::packageVersion("readspss"))),
    timestamp = timestamp,
    datestamp = datestamp,
    longvarnames = longvarnames,
    longstrings = longstrings,
    lmiss = lmiss
  )

  if (tolower(file_ext(filepath)) == "zsav")
    is_zsav <- TRUE

  tempPath <- tempfile("readspss_zsa_", fileext = ".tmp")
  on.exit(unlink(tempPath), add = TRUE)

  if (!is.null(pass)) {

    codes <- utf8ToInt(enc2utf8(pass))
    if (any(codes < 32L | codes > 126L))
      stop("pass must only contain printable ASCII characters. SPSS ",
           "truncates the password to 10 bytes, so anything else leaves ",
           "the password actually used shorter and different from what ",
           "was typed, or unreadable")

    if (nchar(pass, type = "bytes") > 10)
      warning("pass longer than 10 characters. most likely unwanted")

    plainPath <- tempfile("readspss_plain_", fileext = ".sav")
    on.exit(unlink(plainPath), add = TRUE)

    writesav(plainPath, dat, info, compress, debug, is_zsav, tempPath,
             .Platform$endian == "big")
    writeencrypted(plainPath, filepath, pass)

  } else {
    writesav(filepath, dat, info, compress, debug, is_zsav, tempPath,
             .Platform$endian == "big")
  }
}

#' @param add.rownames,convert.dates the older names of `add_rownames` and
#' `convert_dates`, used by `write.sav()`
#' @rdname write_sav
#' @export
write.sav <- function(dat, filepath, label, add.rownames = FALSE,
                      compress = TRUE, convert.dates = TRUE, tz = "GMT",
                      debug = FALSE, is_zsav = FALSE, disppar,
                      missings = NULL, pass = NULL) {
  write_sav(dat, filepath, label = label, add_rownames = add.rownames,
            compress = compress, convert_dates = convert.dates, tz = tz,
            debug = debug, is_zsav = is_zsav, disppar = disppar,
            missings = missings, pass = pass)
}

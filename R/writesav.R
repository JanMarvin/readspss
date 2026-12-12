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
#' @param compress _logical_ should compression be used. If TRUE the values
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
#' @details Strings are written as UTF-8. Strings longer than 255 bytes are
#'  split into segments, as SPSS does. Variable names longer
#'  than 8 characters or in lower case are stored as long variable names.
#'
#'  If `dat` has the attributes `missings` and `varmatrix` as returned by
#'  `read.sav()` with `use_missings = FALSE`, the user defined missing values
#'  are written too. They are only written for numerics and strings of up to
#'  8 bytes.
#'
#' @return `write_sav` returns nothing
#'
#' @export
write_sav <- function(dat, filepath, label, add_rownames = FALSE,
                      compress = FALSE, convert_dates = TRUE, tz = "GMT",
                      debug = FALSE, is_zsav = FALSE, disppar) {

  if (missing(filepath))
    stop("need a path")

  filepath <- path.expand(filepath)

  if (!is.data.frame(dat))
    stop("dat must be a data.frame")

  # attributes of a data.frame created by read.sav() ---------------------------
  attrlab  <- attr(dat, "var.label")
  attrmiss <- attr(dat, "missings")
  attrvmat <- attr(dat, "varmatrix")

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
  # 0 double, 2 integer/factor/logical, 20 date, 22 date and time, 1 string
  class <- integer(ncols)

  for (i in seq_len(ncols)) {
    x <- dat[[i]]
    if (inherits(x, "POSIXt")) {
      class[i] <- 22L
    } else if (inherits(x, "Date")) {
      class[i] <- 20L
    } else if (is.factor(x) || is.logical(x) || is.integer(x)) {
      class[i] <- 2L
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
        if (is.factor(dat[[i]]) || class[i] %in% c(20L, 22L))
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
    longstrings = longstrings
  )

  if (file_ext(filepath) == "zsav")
    is_zsav <- TRUE

  tempPath <- tempfile("readspss_zsa_", fileext = ".tmp")
  on.exit(unlink(tempPath), add = TRUE)

  writesav(filepath, dat, info, compress, debug, is_zsav, tempPath)
}

#' @param add.rownames,convert.dates the older names of `add_rownames` and
#' `convert_dates`, used by `write.sav()`
#' @rdname write_sav
#' @export
write.sav <- function(dat, filepath, label, add.rownames = FALSE,
                      compress = FALSE, convert.dates = TRUE, tz = "GMT",
                      debug = FALSE, is_zsav = FALSE, disppar) {
  write_sav(dat, filepath, label = label, add_rownames = add.rownames,
            compress = compress, convert_dates = convert.dates, tz = tz,
            debug = debug, is_zsav = is_zsav, disppar = disppar)
}

#' write_por
#'
#' Function to write an SPSS por file. `write.por()` is the older name of
#' `write_por()` with the older dotted names of the arguments. It is kept so
#' that existing code keeps working. Returns an por file that read_por can
#' read as well as SPSS can. Other packages as foreign, memisc and haven might
#' fail (fail reading or return wrong values).
#' @param dat _data.frame_ a data.frame to export as por-file.
#' @param filepath _string_ full path where and how this file should be
#'  stored
#' @param label _character_ vector of labels. must be of size `ncol(dat)`
#' @param add_rownames _logical_ If `TRUE`, a new variable rownames
#'  will be added to the por-file.
#' @param convert_factors _logical_ If `TRUE`, factors will be converted to
#'  SPSS variables with labels.
#'  SPSS expects strings to be encoded as Windows-1252, so all levels will be
#'  recoded. Character which can not be mapped in Windows-1252 will be saved as
#'  hexcode.
#' @param to_encoding _character_ encoding used for the por file. SPSS itself
#'  claims to have problems with unicode and por files, so "CP1252" is the
#'  default. A character without a representation in `to_encoding` is replaced
#'  by the hex codes of its original bytes and a warning is given.
#' @param convert_dates _logical_ should dates be converted to SPSS format
#' @param tz _character_ The name of the timezone convert_dates will use.
#' @param debug _logical_ if `TRUE` every record is printed while it is
#'  written. Offsets count the characters without line breaks.
#' @details Strings longer than 255 chars are not provided.
#'  File will be stored using "CP1252" encoding.
#'
#' @return `write_por` returns nothing
#'
#' @export
write_por <- function(dat, filepath, label, add_rownames = FALSE,
                      convert_factors = TRUE, to_encoding = "CP1252",
                      convert_dates = TRUE, tz = "GMT", debug = FALSE) {

  if (missing(filepath))
    stop("need a path")

  filepath <- path.expand(filepath)

  if (!is.data.frame(dat))
    stop("dat must be a data.frame")

  attrlab <- attr(dat, "label")

  if (identical(attrlab, character(0)))
    attrlab <- NULL


  if (missing(label) && is.null(attrlab))
    label <- ""

  if (missing(label) && !is.null(attrlab))
    label <- attrlab

  if (!identical(label, "") && (length(label) != ncol(dat)))
    stop("label and ncols differ. each col needs a label")

  if (add_rownames) {
    dat <- data.frame(rownames = rownames(dat),
                      dat, stringsAsFactors = FALSE)
  }

  # names are upper case, at most 8 characters and unique
  nams <- enc2utf8(names(dat))
  nvarnames <- character(length(nams))
  for (i in seq_along(nams)) {
    cand <- toupper(iconv(nams[i], "UTF-8", "ASCII", sub = ""))
    cand <- gsub("[^A-Z0-9_.@#$]", "", cand)
    cand <- substr(cand, 1L, 8L)
    if (!nzchar(cand) || !grepl("^[A-Z@#$]", cand))
      cand <- substr(paste0("VAR", cand), 1L, 8L)
    k <- 0L
    base <- cand
    while (cand %in% nvarnames[seq_len(i - 1L)]) {
      k <- k + 1L
      cand <- paste0(substr(base, 1L, 8L - nchar(k)), k)
    }
    nvarnames[i] <- cand
  }
  names(dat) <- nvarnames


  if (convert_factors) {
    # If our data.frame contains factors, we create a label.table
    factors <- which(sapply(dat, is.factor))
    f.names <- attr(factors, "names")

    label.table <- vector("list", length(f.names))
    names(label.table) <- f.names

    i <- 0
    for (v in factors)  {
      i <- i + 1
      f.levels <- levels(dat[[v]])
      f.labels <-  as.integer(labels(levels(dat[[v]])))
      attr(f.labels, "names") <- f.levels
      f.labels <- f.labels[names(f.labels) != ".."]
      label.table[[(f.names[i])]] <- f.labels
    }
    attr(dat, "labtab") <- rev(label.table)
  } else {
    attr(dat, "labtab") <- NULL
  }

  vtyp <- as.integer(sapply(dat, is.character))
  # widths are those of the strings as written in to_encoding
  vtyp[vtyp != 0] <- as.integer(sapply(dat[vtyp != 0], function(x) {
    if (nzchar(to_encoding))
      x <- iconv(enc2utf8(x), from = "UTF-8", to = to_encoding, sub = "byte")
    max(1L, nchar(x, type = "bytes"), na.rm = TRUE)
  }))

  ff <- which(sapply(dat, is.factor))

  if (identical(unname(ff), integer(0)))
    ff <- unname(ff)

  if (any(vtyp > 255)) {
    stop("Strings longer than 255 characters not yet implemented")
  }

  fun <- function(vec) {

    vartypes <- NULL
    for (i in seq_along(vec)) {

      val <- vtyp[i]

      if (val <= 8) {
        vartypes <- c(vartypes, val)
      } else {
        vartypes <- c(vartypes, c(val, rep(-1, (val / 8 - 1))))
      }
    }

    vartypes

  }

  vartypes <- fun(vtyp)

  systime <- Sys.time()
  timestamp <- gsub(pattern = ":", replacement = "",
                    x = substr(systime, 12, 19))
  datestamp <- format(Sys.Date(), "%Y%m%d")


  itc <- rep(0, NCOL(dat))

  cc <- sapply(dat, is.character)

  isint <- sapply(dat, function(x) {
    is.numeric(x) & is.integer(x)
  })

  vartyp <- vapply(dat, function(x) {
    if (inherits(x, "POSIXt")) 22
    else if (inherits(x, "Date")) 20
    else if (inherits(x, "hms")) 21
    else if (inherits(x, "difftime")) 25
    else if (is.factor(x) || is.logical(x) || is.numeric(x)) 0
    else if (is.character(x)) 1
    else NA_real_
  }, NA_real_)

  if (anyNA(vartyp))
    stop("column ", nvarnames[which(is.na(vartyp))[1]],
         " has an unsupported class")

  for (v in which(vartyp %in% c(21, 25)))
    dat[[v]] <- as.vector(as.numeric(dat[[v]], units = "secs"))

  for (v in which(vapply(dat, is.logical, NA)))
    dat[[v]] <- as.integer(dat[[v]])

  if (convert_dates) {
    dates <- which(sapply(dat,
                          function(x) inherits(x, "Date"))
    )
    for (v in dates)
      dat[[v]] <- as.vector(
        julian(dat[[v]], as.Date("1582-10-14", tz = "GMT")) * 24 * 60 * 60
      )
    # date times are stored as the clock time of the time zone
    origin <- as.POSIXct("1582-10-14", tz = "GMT")
    dates <- which(
      sapply(dat, function(x) inherits(x, "POSIXt"))
    )
    for (v in dates) {
      lt <- as.POSIXlt(dat[[v]], tz = tz)
      off <- lt$gmtoff

      # the offset to UTC is not always available
      if (is.null(off))
        off <- rep(NA_real_, length(lt))

      miss <- is.na(off) & !is.na(dat[[v]])

      if (any(miss)) {
        clock <- as.POSIXct(format(dat[[v]][miss], "%Y-%m-%d %H:%M:%S",
                                   tz = tz), tz = "GMT")
        off[miss] <- as.numeric(clock) - as.numeric(dat[[v]][miss])
      }

      dat[[v]] <- as.numeric(dat[[v]]) + off - as.numeric(origin)
    }
  }



  attr(dat, "vtyp") <- vtyp
  attr(dat, "vartyp") <- vartyp
  attr(dat, "vartypes") <- vartypes
  attr(dat, "nvarnames") <- nvarnames
  attr(dat, "timestamp") <- timestamp
  attr(dat, "datestamp") <- datestamp
  attr(dat, "label") <- label
  attr(dat, "haslabel") <- ff
  attr(dat, "itc") <- itc
  attr(dat, "cc") <- cc
  attr(dat, "isint") <- isint
  attr(dat, "toEncoding") <- to_encoding

  writepor(filepath, dat, debug)
}

#' @param add.rownames,convert.factors,toEncoding,convert.dates the older names
#' of `add_rownames`, `convert_factors`, `to_encoding` and `convert_dates`, used
#' by `write.por()`
#' @rdname write_por
#' @export
write.por <- function(dat, filepath, label, add.rownames = FALSE,
                      convert.factors = TRUE, toEncoding = "CP1252",
                      convert.dates = TRUE, tz = "GMT", debug = FALSE) {
  write_por(dat, filepath, label = label, add_rownames = add.rownames,
            convert_factors = convert.factors, to_encoding = toEncoding,
            convert_dates = convert.dates, tz = tz, debug = debug)
}

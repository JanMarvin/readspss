#' read_sav
#'
#' Function to read a SPSS sav file into a data.frame(). `read.sav()` is the
#' older name of `read_sav()` with the older dotted names of the arguments. It
#' is kept so that existing code keeps working.
#'@param file _string_ a sav-file to import. can be a file on a computer
#' or an url. in this case the file will be downloaded and read before it is
#' used.
#'@param convert_factors _logical_ if true numeric or character variables
#' will be converted into a factor in R.
#'@param generate_factors _logical_ function to convert variables with
#' partial labels into factors. e.g. 1 - low and 5 - high are provided, labels
#' 2, 3 and 4 will be created. especially useful in combination with
#' `use_missings=TRUE`.
#'@param encoding _logical_ shall values be converted? If true, read.sav
#' will try the charcode stored inside the sav-file. If this value is 2 or not
#' available, from_encoding can be used to change encoding.
#'@param from_encoding _character._ encoding of the imported file. This
#' information is stored inside the sav-file, but is currently unused. Still
#' this option can be used to define the initial encoding by hand.
#'@param use_missings _logical_ should missing values be converted.
#' Defaults to TRUE.
#' @param debug _logical_ if `TRUE` what is found in the file is printed: the
#' header, every record with its offset and the data part. This helps to find
#' out why a file cannot be read. It is printed as it is read, the last lines
#' show where reading stopped.
#'@param override _logical_. The filename provided in `file` is
#' checked for the ending sav or zsav. If the file ending is different,
#' nothing is read. This option can be used to override this behavior.
#'@param convert_dates _logical_. Should dates be converted on the fly?
#'@param add_rownames _logical._ If `TRUE`, the first column will be
#'  used as rownames. Variable will be dropped afterwards.
#'@param select_rows _integer_ the rows to read. Rows are returned sorted and
#'  once, even if they are selected twice. `0` selects no rows, which returns
#'  the variables and their attributes only. Rows after the last selected one
#'  are not read. Numbers larger than the number of rows are ignored.
#'@param select_cols _character_ names or _integer_ positions of the variables
#'  to read. A name like `"a:c"` selects all variables from `a` to `c`. The
#'  variables are returned in the order of the file. Variables that are not
#'  selected are skipped while reading.
#'@param missing_type _logical_ if `TRUE` the attribute `missing` is added. It
#'  is a list with one vector for every variable. The vectors are `NA` for
#'  values which are not missing and otherwise contain the kind of the missing
#'  value: `0` for the system missing value, `1` to `3` for the first to third
#'  of the discrete user defined missing values and `4` for values of a range
#'  of missing values. The vector is `NULL` for strings without user defined
#'  missing values. With `use_missings = FALSE` the values are not replaced,
#'  but the attribute is still created.
#'@param pass _character_. If encrypted sav should be imported, this is a
#' maximum of ten character encryption key.
#'@param .fieldmap _logical_ for internal use. If `TRUE` the attribute
#'  `fieldmap` is added. It holds the fields of the file that belong to every
#'  variable and is needed to resolve `select_cols`.
#'
#'@details SPSS files are widely available, though for R long time only foreign
#' and memisc provided functions to import sav-files. Lately haven joined.
#' This package is an approach to offer another alternative, to document the
#' sav-format and provide additional options to import the data.
#' sav-files are stored most exclusively as numerics only in compression mode
#' are some integers stored as integers. Still they are returned as numerics.
#'
#'@examples
#' fl <- system.file("extdata", "electric.sav", package = "readspss")
#' dd <- read_sav(fl)
#'
#'@return `readspss` returns a data.frame with additional attributes
#'
#' * _row.names_ rownames
#' * _names_ colnames
#' * _datalabel_ datalabel
#' * _datestamp_ datestamp
#' * _timestamp_ timestamp
#' * _filelabel_ filelabel
#' * _class_ data.frame
#' * _vtype_ SPSS type 0 is usually a numeric/integer
#' * _disppar_ matrix of display parameters if available
#' * _missings_ a list containing information about the missing variables. if
#' `use_missings=TRUE` this Information will be used to generate missings.
#' * _haslabel_ list of variables that contain labels
#' * _longstring_ character vector of long strings if any in file
#' * _longmissing_ character vector of missings in longstrings if any
#' * _longlabel_ character vector of long labels
#' * _cflag_ 0 if uncompressed, 1 if compressed
#' * _endian_ 2 or 3 if little endian else 0
#' * _compression_ compression similar to cflag, somehow stored twice in the
#' sav file
#' * _doc_ list containing documentation information if any
#' * _charcode_ encoding string most likely 2 is CP1252
#' * _encoding_ sometimes sav-file contain encoding as a extra string
#' * _ownEnc_ encoding of the R-session
#' * _doenc_ was the file supposed to be encoded?
#' * _autoenc_ was encoding applied to the file?
#' * _swapit_ were the bytes swapped?
#' * _totals_ character string of totals if any
#' * _dataview_ xml file how the data should be printed
#' * _extraproduct_ additional string provided
#' * _label_ list containing label value information
#' * _varmatrix_ a matrix with information how the data is stored
#' * _var.label_ variable labels
#' * _lmissings_ missings table if any in longstrings
#' * _fileattrs_ a named list of the `DATAFILE ATTRIBUTE`s set on the file, if
#' any. Each element is a character vector, with more than one value for an
#' attribute array
#' * _varattrs_ a named list, by variable, of the `VARIABLE ATTRIBUTE`s set on
#' that variable, if any, in the same shape as `fileattrs`. Attributes left
#' behind for a variable no longer in the file, e.g. after a rename or
#' deletion in SPSS, are not included
#'
#'@note Information to decrypt the sav-format was provided by tda
#' [www.stat.rub.de/tda.html](http://www.stat.ruhr-uni-bochum.de/tda.html) and
#' pspp [www.gnu.org/software/pspp/](http://www.gnu.org/software/pspp/)
#'
#'@seealso \code{\link[foreign]{read.spss}}, \code{memisc} and
#'\code{haven}.

#' @useDynLib readspss, .registration=TRUE
#' @importFrom tools file_ext
#' @importFrom stats na.omit
#' @importFrom utils download.file localeToCharset
#' @export
read_sav <- function(file, convert_factors = TRUE, generate_factors = TRUE,
                     encoding = TRUE, from_encoding = NULL, use_missings = TRUE,
                     debug = FALSE, override = FALSE, convert_dates = TRUE,
                     add_rownames = FALSE, pass, select_rows = NULL,
                     select_cols = NULL, missing_type = FALSE,
                     .fieldmap = FALSE) {

  # Check if path is a url
  if (length(grep("^(http|ftp|https)://", file))) {
    tmp <- tempfile()
    download.file(file, tmp, quiet = TRUE, mode = "wb")
    filepath <- tmp
    on.exit(unlink(filepath), add = TRUE)
  } else {
    # construct filepath and read file
    filepath <- get.filepath(file)
  }
  if (!file.exists(filepath))
    return(message("File not found."))

  file <- file_ext(basename(filepath))

  if ((tolower(file) != "sav" && tolower(file) != "zsav") &&
      !isTRUE(override)) {
    warning("File ending is not sav or zsav.
             Use override if this check should be ignored.")
    return(NULL)
  }

  encStr <- ""
  ownEnc <- localeToCharset(locale = Sys.getlocale("LC_CTYPE"))[1]

  if (!is.null(from_encoding)) {
    encStr <- from_encoding
  }

  if (encoding == FALSE)
    encStr <- "NA"

  # rows are zero based and sorted. -1 selects no rows
  selrows <- numeric(0)

  if (!is.null(select_rows)) {

    if (!is.numeric(select_rows) || anyNA(select_rows) || any(select_rows < 0))
      stop("select_rows must be non negative numbers")

    select_rows <- sort(unique(trunc(select_rows)))
    select_rows <- select_rows[select_rows >= 1]

    selrows <- if (length(select_rows)) select_rows - 1 else -1
  }

  # the variables are selected by the final names and positions. A file with
  # long strings has more variables than columns, so the variables of every
  # column are looked up in a first read of the dictionary
  selcols <- NULL
  selfields <- integer(0)

  if (!is.null(select_cols)) {

    if (missing(pass)) {
      info <- read_sav(filepath, convert_factors = FALSE, convert_dates = FALSE,
                       use_missings = FALSE, encoding = encoding,
                       from_encoding = from_encoding, override = TRUE,
                       select_rows = 0, .fieldmap = TRUE)
    } else {
      info <- read_sav(filepath, convert_factors = FALSE, convert_dates = FALSE,
                       use_missings = FALSE, encoding = encoding,
                       from_encoding = from_encoding, override = TRUE,
                       pass = pass, select_rows = 0, .fieldmap = TRUE)
    }

    allnams <- names(info)

    if (is.numeric(select_cols)) {

      if (anyNA(select_cols) || any(select_cols < 1) ||
          any(select_cols > length(allnams)))
        stop("select_cols must be positions of the variables")

      selcols <- trunc(select_cols)

    } else if (is.character(select_cols)) {

      selcols <- integer(0)

      for (sc in select_cols) {

        pos <- match(sc, allnams)

        if (is.na(pos) && grepl(":", sc, fixed = TRUE)) {
          ends <- match(strsplit(sc, ":", fixed = TRUE)[[1]], allnams)
          if (length(ends) == 2L && !anyNA(ends))
            pos <- seq(ends[1], ends[2])
        }

        if (anyNA(pos))
          stop("select_cols: no variable ", sc)

        selcols <- c(selcols, pos)
      }

    } else {
      stop("select_cols must be names or positions of variables")
    }

    selcols <- sort(unique(selcols))
    selfields <- as.integer(unlist(attr(info, "fieldmap")[selcols])) - 1L
  }

  if (missing(pass)) {
    # import data using an rcpp routine
    data <- readsav(filepath, debug, encStr, ownEnc, selrows, selfields)
  } else {

    if (nchar(pass, type = "bytes") > 10) {
      warning("pass longer than 10 characters. most likely unwanted")
    }

    # the decrypted copy is removed even if reading fails
    tempPath <- tempfile("readspss_enc_", fileext = ".tmp")
    on.exit(unlink(tempPath), add = TRUE)

    data <- readencrypted(filepath, debug, encStr, ownEnc, pass, selrows,
                          selfields, tempPath)
  }

  attribs <- attributes(data)

  attr(data, "vallabels") <- NULL
  attr(data, "vartypes") <- NULL
  attr(data, "varnames") <- NULL
  attr(data, "varmat") <- NULL
  attr(data, "label") <- NULL
  attr(data, "res") <- NULL

  encStr     <- attribs$encStr
  label      <- attribs$label
  val.labels <- attribs$vallabels
  varmat     <- do.call("rbind", attribs$varmat)
  disppar    <- attribs$disppar
  if (!identical(disppar, integer(0))) {
    disppar    <- t(matrix(disppar, ncol = NCOL(data)))
  } else {
    disppar <- NULL
  }
  if (NROW(data) == 0)
    use_missings <- FALSE

  # convert NAs by missing information provided by SPSS. The kind of every
  # missing value is kept if requested: 0 system missing, 1 to 3 discrete user
  # defined values, 4 a value in a range.
  mtype <- NULL

  if (missing_type) {
    mtype <- vector("list", NCOL(data))
    for (j in seq_len(NCOL(data))) {
      if (is.numeric(data[[j]])) {
        mtype[[j]] <- rep(NA_integer_, NROW(data))
        mtype[[j]][is.na(data[[j]])] <- 0L
      }
    }
  }

  if (use_missings || missing_type) {
    if (!identical(attribs$missings, list())) {

      mvtab <- attribs$missings
      missinfo <- varmat[, 3]
      missinfo <- which(missinfo %in% missinfo[missinfo != 0])

      for (i in seq_along(mvtab)) {

        mvtabi <- mvtab[[i]]
        col <- missinfo[i]
        nmiss <- as.numeric(mvtabi[1])
        vals <- mvtabi[-1]
        x <- data[[col]]

        kind <- integer(length(x))

        if (nmiss > 0) {
          m <- match(x, vals)
          kind <- ifelse(is.na(m), 0L, as.integer(m))
        } else if (nmiss == -2) {
          x1 <- as.numeric(vals[1])
          x2 <- as.numeric(vals[2])
          kind[!is.na(x) & x >= x1 & x <= x2] <- 4L
        } else if (nmiss == -3) {
          x1 <- as.numeric(vals[1])
          x2 <- as.numeric(vals[2])
          kind[!is.na(x) & x >= x1 & x <= x2] <- 4L
          kind[!is.na(x) & x == as.numeric(vals[3])] <- 1L
        }

        ismiss <- kind != 0L

        if (missing_type) {
          if (is.null(mtype[[col]]))
            mtype[[col]] <- rep(NA_integer_, NROW(data))
          mtype[[col]][ismiss] <- kind[ismiss]
        }

        if (use_missings && any(ismiss)) {
          x[ismiss] <- NA
          data[[col]] <- x
        }
      }
    }
  }

  labnames <- attribs$haslabel
  varnames <- attribs$varnames

  if (convert_factors) {
    # vnames <- names(data)
    for (i in seq_along(label)) {

      labname <- labnames[[i]]
      labtable <- label[[i]]

      for (j in labname) {
        varname <- varnames[j]
        isNum   <- is.numeric(data[, varname])
        anyNA   <- any(is.na(labtable))

        # get unique values / omit NA unless NA already in labtable
        if (anyNA) {
          varunique <- unique(data[[varname]])
        } else {
          varunique <- na.omit(unique(data[[varname]]))
        }

        if (isNum && all(is.na(labtable))) {
          nam <- names(labtable)
          labtable <- as.numeric(labtable)
          names(labtable) <- nam
        }

        # assign label if label set is complete
        if (all(varunique %in% labtable)) {
          data[[varname]] <- fast_factor(data[[varname]], y = labtable)

          # else generate labels from codes
        } else {
          if (generate_factors) {

            names(varunique) <- as.character(varunique)

            gen.lab  <-
              sort(c(varunique[!varunique %in% labtable], labtable),
                   na.last = TRUE)

            if (isNum) {
              nam <- names(gen.lab)
              gen.lab <- as.numeric(gen.lab)
              names(gen.lab) <- nam
            }

            data[[varname]] <- fast_factor(data[[varname]], y = gen.lab)
          } else {
            warning(
              paste(
                names(data)[i], "Missing factor labels - no labels assigned.
                Set option generate_factors=T to generate labels."
              )
            )
          }
        }
      }
    }
  }

  if (convert_dates) {

    nams   <- names(data)
    isdate <- varmat[, 6] %in% c(20, 23, 24, 28, 29, 30, 38, 39)
    isdatetime <- varmat[, 6] %in% c(22, 41)
    istime <- varmat[, 6] %in% c(21, 40)
    isdur <- varmat[, 6] %in% 25

    if (any(isdate)) {
      for (nam in nams[isdate]) {
        data[[nam]] <- convert_to_date(data[[nam]])
      }
    }
    if (any(isdatetime)) {
      for (nam in nams[isdatetime]) {
        data[[nam]] <- convert_to_datetime(data[[nam]])
      }
    }
    if (any(istime)) {
      for (nam in nams[istime])
        data[[nam]] <- convert_to_time(data[[nam]])
    }
    if (any(isdur)) {
      for (nam in nams[isdur])
        data[[nam]] <- as.difftime(data[[nam]], units = "secs")
    }

  }


  # the variables of every column. More than one for long strings
  fmap <- as.list(seq_len(NCOL(data)))

  # contains varname and absolute length eg
  # A258=00258
  longstring <- attribs$longstring

  haslongstring <- !identical(longstring, "") &
    !identical(longstring, character(0))

  # only applicable, if dataset contains longstrings
  if (haslongstring) {

    longstring <- strsplit(longstring[!longstring == ""], "=")

    # Strings longer than 255 bytes are stored by SPSS in segments. Each
    # segment is a variable of its own, and the segments directly follow
    # the variable that carries the real name. A segment holds 255 bytes, but
    # a variable counts for 252.
    # The segments are found by position, since the segment names are
    # derived from the first five letters of the name and are not unique.

    nams <- names(data)

    for (i in rev(seq_along(longstring))) {

      nam <- longstring[[i]][1]
      nseg <- ceiling(as.numeric(longstring[[i]][2]) / 252)

      p <- which(nams == nam)[1]

      if (is.na(p) || nseg < 2 || p + nseg - 1 > length(nams))
        next

      pos <- p:(p + nseg - 1)

      if (!all(vapply(data[pos], is.character, NA)))
        next

      merged <- do.call(paste0, unname(as.list(data[pos])))
      isutf8 <- any(Encoding(merged) == "UTF-8")

      merged <- sub("[ \t\r\n]+$", "", merged, useBytes = TRUE)

      if (isutf8) {
        Encoding(merged) <- "UTF-8"

        # the parts are cut at a number of bytes, so characters can be split.
        # Only bytes still invalid after joining the parts are replaced
        bad <- !is.na(merged) & !validUTF8(merged)

        if (any(bad)) {
          merged[bad] <- iconv(merged[bad], "UTF-8", "UTF-8", sub = "\ufffd")
          warning(sum(bad), " strings contained bytes not valid in UTF-8, ",
                  "these were replaced.")
        }
      }

      data[[p]] <- merged

      fmap[[p]] <- unlist(fmap[pos])
      fmap  <- fmap[-pos[-1]]

      if (!is.null(mtype))
        mtype <- mtype[-pos[-1]]

      data   <- data[-pos[-1]]
      nams   <- nams[-pos[-1]]
      varmat <- varmat[-pos[-1], , drop = FALSE]

      val.labels <- val.labels[-pos[-1]]

      if (!is.null(disppar))
        disppar <- disppar[-pos[-1], , drop = FALSE]

    }
  }

  longvarname <- attribs$longvarname

  haslongvarname <- !identical(longvarname, "") &
    !identical(longvarname, character(0))

  if (haslongvarname) {

    # contains long varname (e.g. when longer varnames are provided or if the
    # dataset contains long strings)
    longname <- lapply(longvarname, boost_split)

    # assign names stored in spss
    # Previously the dataset used some different internal names usefull for
    # combining different long strings. Now everything is cleaned up and we
    # can apply the correct variable names
    nams <- names(data)
    names(nams) <- nams

    # new_nams <- do.call(rbind, longname)
    new_nams <- sapply(longname, function(x) {
      z <- x[[2]]
      names(z) <- x[[1]]
      z
    })


    # for this replace was used, but in the world of sav-files everything is
    # possible even files where nams and new_nams differ. replace got confused
    # in such cases, which is why this approach is selected
    sel <- which(names(new_nams) %in% nams)

    if (!identical(integer(0), sel))
      nams[names(new_nams[sel])] <- new_nams[sel]

    names(data) <- nams

  }

  # again here, because longvarnames has been set and longmissing refers to
  # longvarnames. previous use_missings refered to varmat using default
  # varnames
  if (use_missings || missing_type) {

    longmiss <- attribs$longmissing

    if (!identical(longmiss, list())) {

      mvars <- names(longmiss)

      for (mvar in mvars) {

        # the name can differ in case from the name of the variable
        col <- match(toupper(mvar), toupper(names(data)))

        if (is.na(col)) {
          warning("Missing values declared for unknown variable ", mvar, ".")
          next
        }

        m <- match(data[[col]], longmiss[[mvar]])
        ismiss <- !is.na(m)

        if (missing_type) {
          mtype[[col]] <- rep(NA_integer_, NROW(data))
          mtype[[col]][ismiss] <- m[ismiss]
        }

        if (use_missings)
          data[[col]][ismiss] <- NA
      }
    }

  }

  longlabel <- attribs$longlabel

  if (convert_factors && !identical(longlabel, list())) {

    longlabnames  <- names(longlabel)

    for (i in seq_along(longlabel)) {

      longlabname <- longlabnames[[i]]
      labtable    <- longlabel[[longlabname]]

      # the name can differ in case from the name of the variable
      col <- match(toupper(longlabname), toupper(names(data)))

      if (is.na(col)) {
        warning("Value labels declared for unknown variable ", longlabname, ".")
        next
      }

      anyNA   <- any(is.na(labtable))

      # get unique values / omit NA unless NA already in labtable
      if (anyNA) {
        varunique <- unique(data[[col]])
      } else {
        varunique <- na.omit(unique(data[[col]]))
      }

      # assign label if label set is complete
      if (all(varunique %in% labtable)) {
        data[[col]] <- fast_factor(data[[col]], y = labtable)

        # else generate labels from codes
      } else {
        if (generate_factors) {

          names(varunique) <- as.character(varunique)

          gen.lab  <-
            sort(c(varunique[!varunique %in% labtable], labtable),
                 na.last = TRUE)

          data[[col]] <- fast_factor(data[[col]], y = gen.lab)
        } else {
          warning(
            paste(
              names(data)[i], "Missing factor labels - no labels assigned.
              Set option generate_factors=T to generate labels."
            )
          )
        }
      }
    }
  }

  # the variables that are not selected were not read
  if (!is.null(selcols)) {

    haschars <- varmat[, 3] != 0
    keepmiss <- cumsum(haschars)[selcols][haschars[selcols]]

    data <- data[selcols]
    varmat <- varmat[selcols, , drop = FALSE]

    if (!is.null(disppar))
      disppar <- disppar[selcols, , drop = FALSE]

    if (length(val.labels) == length(haschars))
      val.labels <- val.labels[selcols]

    if (!is.null(mtype))
      mtype <- mtype[selcols]

    if (length(attribs$missings))
      attribs$missings <- attribs$missings[keepmiss]

    keepnames <- toupper(names(data))

    if (length(attribs$longmissing))
      attribs$longmissing <-
        attribs$longmissing[toupper(names(attribs$longmissing)) %in% keepnames]

    if (length(attribs$longlabel))
      attribs$longlabel <-
        attribs$longlabel[toupper(names(attribs$longlabel)) %in% keepnames]
  }

  if (!is.null(mtype))
    names(mtype) <- names(data)

  # prepare for return
  attr(data, "datalabel") <- attribs$datalabel
  attr(data, "datestamp") <- attribs$datestamp
  attr(data, "timestamp") <- attribs$timestamp
  attr(data, "label")     <- label

  attr(data, "varmatrix") <- varmat
  attr(data, "disppar")   <- disppar
  # no variable has a label
  if (all(!nzchar(val.labels)))
    val.labels <- character(0)

  attr(data, "var.label") <- val.labels
  attr(data, "longlabel") <- attribs$longlabel
  attr(data, "missings")  <- attribs$missings
  if (!is.null(mtype))
    attr(data, "missing") <- mtype
  if (.fieldmap)
    attr(data, "fieldmap") <- fmap
  attr(data, "lmissing")  <- attribs$longmissing
  attr(data, "endian")    <- attribs$endian
  attr(data, "cflag")     <- attribs$cflag
  attr(data, "encStr")    <- attribs$encStr
  attr(data, "ownEnc")    <- attribs$ownEnc
  attr(data, "autoenc")   <- attribs$autoenc
  attr(data, "doenc")     <- attribs$doenc
  attr(data, "fileattrs") <- attribs$fileattrs
  attr(data, "varattrs")  <- attribs$varattrs


  if (add_rownames) {
    rownames(data) <- data[[1]]
    data[[1]] <- NULL
  }

  # return
  data

}

#' @param convert.factors,generate.factors,fromEncoding,use.missings,convert.dates,add.rownames
#' the older names of `convert_factors`, `generate_factors`, `from_encoding`,
#' `use_missings`, `convert_dates` and `add_rownames`, used by `read.sav()`
#' @rdname read_sav
#' @export
read.sav <- function(file, convert.factors = TRUE, generate.factors = TRUE,
                     encoding = TRUE, fromEncoding = NULL, use.missings = TRUE,
                     debug = FALSE, override = FALSE, convert.dates = TRUE,
                     add.rownames = FALSE, pass, select_rows = NULL,
                     select_cols = NULL, missing_type = FALSE) {
  read_sav(file, convert_factors = convert.factors,
           generate_factors = generate.factors, encoding = encoding,
           from_encoding = fromEncoding, use_missings = use.missings,
           debug = debug, override = override, convert_dates = convert.dates,
           add_rownames = add.rownames, pass = pass,
           select_rows = select_rows, select_cols = select_cols,
           missing_type = missing_type)
}

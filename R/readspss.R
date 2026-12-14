#' read_spss
#'
#' Function to read a SPSS (z)sav or por file into a data.frame(). This is just
#' a wrapper around read_sav and read_por for convenience. `read.spss()` is the
#' older name, it passes the dotted argument names of `read.sav()` and
#' `read.por()`.
#' @param x file to import
#' @param ... additional arguments passed to read_sav or read_por please see the
#'  documentation for these functions.
#' @useDynLib readspss, .registration=TRUE
#' @importFrom tools file_ext
#' @importFrom stats na.omit
#' @importFrom utils download.file localeToCharset
#' @seealso [read_sav] and [read_por]
#' @export
read_spss <- function(x, ...) {

  if (!file.exists(x))
    return(message("File not found."))

  file <- file_ext(basename(x))

  if (tolower(file) == "sav" || tolower(file) == "zsav") {
    res <- read_sav(x, ...)
  } else if (tolower(file) == "por") {
    res <- read_por(x, ...)
  } else {
    return(message("Sorry file extension is either not detected or not known. ",
                   "You could try read_sav or read_por with override option."))
  }

  res

}

#' @rdname read_spss
#' @export
read.spss <- function(x, ...) {

  if (!file.exists(x))
    return(message("File not found."))

  file <- file_ext(basename(x))

  if (tolower(file) == "sav" || tolower(file) == "zsav") {
    res <- read.sav(x, ...)
  } else if (tolower(file) == "por") {
    res <- read.por(x, ...)
  } else {
    return(message("Sorry file extension is either not detected or not known. ",
                   "You could try read.sav or read.por with override option."))
  }

  res

}

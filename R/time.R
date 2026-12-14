#' Convert SPSS dates and times
#'
#' @description SPSS stores dates as the number of seconds since 1582-10-14
#' 00:00:00 and times as the number of seconds. [read_sav()] and [read_por()]
#' apply these functions to variables with a date, datetime or time format.
#' They are useful for variables with other formats.
#'
#' @param x a numeric vector of seconds
#' @return `convert_to_date()` returns a `Date`, `convert_to_datetime()` a
#' `POSIXct` in GMT. The result of `convert_to_time()` depends on whether the
#' namespace of the package hms is loaded: if it is, an `hms` object is
#' returned, otherwise text like `"04:04:46"`.
#'
#' @examples
#' convert_to_date(13797216000)  # 2020-01-01
#' convert_to_datetime(13797219723)  # 2020-01-01 01:02:03 GMT
#' convert_to_time(3723)  # 01:02:03
#'
#' @name converttimedate
#' @export
convert_to_date <- function(x) {
  # the tda function does not always provide integers. in rare cases the
  # date conversion might be off by a day e.g. "13770950400". This is
  # avoided by rounding the value first
  as.Date(as.POSIXct(round(x), origin = "1582-10-14"))
}

#' @rdname converttimedate
#' @export
convert_to_datetime <- function(x) {
  as.POSIXct(x, origin = "1582-10-14", tz = "GMT")
}

#' @rdname converttimedate
#' @export
convert_to_time <- function(x) {
  secs <- as.numeric(x)
  if (isNamespaceLoaded("hms") || isNamespaceLoaded("hmslite"))
    return(structure(secs, units = "secs", class = c("hms", "difftime")))

  total <- floor(abs(secs))
  out <- sprintf("%02.0f:%02.0f:%02.0f", total %/% 3600, total %/% 60 %% 60, total %% 60)
  negative <- which(secs < 0)
  out[negative] <- paste0("-", out[negative])
  out[is.na(secs)] <- NA_character_
  out
}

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

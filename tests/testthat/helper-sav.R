sav_bytes <- function(dat, ...) {
  file <- tempfile(fileext = ".sav")
  on.exit(unlink(file))
  write_sav(dat, file, ...)
  readBin(file, "raw", file.size(file))
}

write_raw <- function(bytes, ext = ".sav") {
  file <- tempfile(fileext = ext)
  writeBin(bytes, file)
  file
}

i32 <- function(x) writeBin(as.integer(x), raw(), endian = "little")

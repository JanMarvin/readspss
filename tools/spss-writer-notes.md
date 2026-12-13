# What SPSS requires from files written by readspss

Observed by opening files written by `write_sav()` and `write_por()` in IBM
SPSS Statistics (Unicode mode), saving them again and reading the result with
`read_sav()`. The data, labels and user defined missing values of every file
below survived this round trip unchanged. The tests listed at the end keep
the findings from breaking again.

## Very long strings (more than 255 bytes)

* SPSS only joins the segments of a very long string if the short names of
  the variables are the upper case long names. Files using `VAR1`, `VAR2`, ...
  as short names with a long names record were opened with one variable per
  segment (`long`, `VAR80`, `VAR81`). The record with the widths, the
  position of the encoding record, the version number in the header and a
  variable label on the first segment made no difference.
* The segments are named by the first five letters of the short name and a
  suffix. A string of 32767 bytes has 131 segments, so the suffix needs two
  characters. Strings with up to 131 segments were joined.
* A last segment that holds exactly 252 bytes (widths of 504, 756, 1008 and
  1260 bytes were checked) must be 255 wide. With the width of 252 SPSS did
  not join the segments. All other widths between 250 and 32767 bytes joined,
  with or without multibyte characters at the segment boundaries.
* The widths in the very long strings record are accepted with and without
  leading zeros.

## Other

* Files with 700 variables, 20000 rows, runs of zeros and small integers
  around the compression bias, uncompressed, compressed and zsav were read
  without differences.
* Discrete, range and range plus discrete user missing values of numerics, string
  missing values and missing values of long strings were read.
* Factors with 300 levels and labels of 110 bytes, a variable label of 255
  bytes, dates from the year 1 to 9999 and date times were read.
* A variable without rows and a file with a single row were read.
* Files in big endian byte order, uncompressed, compressed and `zsav`, were
  read and saved again to files identical to those saved from the little
  endian files. The format of a variable is an int32, so its four bytes follow
  the byte order of the file. TIME8 and DTIME12 were accepted.

## Portable files

* SPSS refuses to export portable files in Unicode mode. Switch it off with
  `SET UNICODE=NO` before `EXPORT`.
* SPSS exports an empty string as a single space.
* Strings are at most 255 bytes wide. The width of a string variable and its
  format have to match (`A200` for a string of 200 bytes), numbers are
  `F8.2`, dates `DATE11` and date times `DATETIME20`. The writer used to round
  the width up to a multiple of 8, which gave a width of 256 for strings of
  249 to 255 bytes, and wrote `A8` for every string. PSPP rejected or
  warned about these files.
* A variable label of 255 characters is kept. A longer one is cut to 256
  characters on import, without an error.

## Tests

* `test_write.R`: the dictionary of very long strings is laid out as SPSS
  expects; a very long string that fills its segments has a last segment of
  full width; strings with more than 36 segments get names; short names follow
  the long names; portable files hold the widths and formats of their
  variables.
* `test_read.R`: very long string entries that do not match the variables
  are not joined.

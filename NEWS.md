# readspss 1.1 (development version)

## Bug fixes

* `read_spss()` and `read.spss()` returned an error after the message for a
  file with an unknown ending. They now return `NULL` after the message, as
  they do for a file that is not found.

## Minor changes

* Value labels and missing values of long strings declared for a variable that
  is no longer in the file are ignored without a warning, spreadsheet and
  statistics software leave such records behind when variables are removed.
  `debug = TRUE` reports them.

* Improved hardening and error messages for damaged sav and por files, and
  more tests.

# readspss 1.0

This release marks reading and writing of SPSS files as stable.

## New features

* `write_sav()` and `write.sav()` can write encrypted files with `pass`, the
  same password `read_sav()` reads with. The password must be printable
  ASCII: SPSS truncates it to 10 bytes, which can otherwise cut a multi-byte
  character and leave an unreadable or unexpectedly short password in
  effect. Non-ASCII characters, umlauts and emoji included, were checked
  against real SPSS and some were not accepted at all. This encryption is
  weak and only keeps a casual reader out: there is no salt, and a wrong or
  forgotten password can be recovered by trying candidates.

* New snake case functions `read_sav()`, `read_por()`, `read_spss()`,
  `write_sav()` and `write_por()` with snake case arguments such as
  `convert_factors` and `from_encoding`. The dotted functions and their
  arguments remain available and behave as before.

* `read.sav()` reads a file's `DATAFILE ATTRIBUTE`s and `VARIABLE
  ATTRIBUTE`s as `fileattrs` and `varattrs`. These extension records were
  previously recognized but discarded. `varattrs` excludes attributes left
  behind for a variable no longer in the file, matching what SPSS itself
  shows.

* Text is now returned as UTF-8 in every session. Conversion is done by an
  own recoder with tables for the common single byte encodings, `iconv()`
  is only used for multi byte encodings. Strings with bytes that are not
  valid in the file's encoding are replaced and reported in a warning.

* The encoding of a file is taken from the character code in the header
  and from the encoding record, whichever is more specific. Files with
  character codes 1255 and 949 and files declaring character code 2 with
  a UTF-8 encoding record are now read correctly. Characters cut in the
  middle by SPSS at a field's width are dropped.

* `read.sav()` is much faster. Data is read through a buffered reader and
  written straight into the result, compressed zsav files are inflated
  block by block and no longer go through a temporary file.

* `read_sav()` has the new arguments `select_rows` and `select_cols`. Rows
  and variables that are not selected are skipped while reading and reading
  ends after the last selected row. This is much faster than reading the
  whole file and subsetting it.

* `read_sav()` has the new argument `missing_type`. The attribute `missing`
  holds the kind of every missing value: the system missing value, which
  of the discrete user defined values or a range. The values can be kept
  with `use_missings = FALSE`.

* `write_sav()` has the new argument `missings` to define user defined
  missing values of numerics (discrete values, ranges and a range with one
  value) and strings, long strings included. The `lmissing` values of long
  strings read from a file are written again. `write_sav()` and `write.sav()`
  now compress by default, as haven does, which keeps the files small.

* The conversions of dates, datetimes and times are available as
  `convert_to_date()`, `convert_to_datetime()` and `convert_to_time()`.
  Time variables (SPSS formats TIME and MTIME) are now converted by
  `convert_to_time()`, if `convert_dates = TRUE`. It returns an `hms` object if
  the namespace of the package hms is loaded and text like `"01:02:03"`
  otherwise. Time differences (format DTIME) are read as `difftime` in seconds.
  They used to be numeric with a message. `write_sav()` and `write_por()`
  write `hms` columns with the format TIME and other `difftime` columns with
  the format DTIME, both as seconds.

* The formats of variables in big endian files were read with the bytes in the
  wrong order. `write_sav()` writes the byte order of the system, formats
  included.

* The decrypted copy of an encrypted file is written to the temporary directory
  of the session and is removed if reading fails. It was written to the
  working directory, where it stayed if reading failed.

* Numeric values stored as eight spaces in a compressed file are now read
  as `NA`. They used to contain arbitrary values.

* `read.por()` now converts date and time variables for every variable, not
  only when the last variable carries a date format, and exposes the
  variable labels as the `var.label` attribute. Date and time formats of
  files written by older software are recognized.

* `read.sav()` keeps leading spaces of variable labels, value labels and
  string values of value labels. They used to be removed, so labels of a
  file written by `write.sav()` could differ from the factor levels.
  Value labels no longer end with a stray byte when the padding of the
  label was not blank.

* `read.sav()` no longer shifts variable labels. The attribute `var.label`
  only held the labels of variables that have one, so a variable without a
  label moved the labels of all variables after it, and a label could be
  shown for a different variable. Data and variable names were not affected.
  Labels now stay with their variable, also when very long strings are
  present, and labels of some old files no longer end with a stray character.

* Very long strings are merged by position, which also works for similar
  variable names. Old files declaring character code 2 or 3 and many more
  code pages are converted to UTF-8, and unknown records now give a warning.

* `read.sav()` truncates strings to their declared width and keeps leading
  spaces. Very long strings are merged also when the file has no long
  variable names record. Long missing values and long value labels are
  matched case insensitively to the variables, and extended multiple
  response sets (subtype 19) are recognized.

* `write.sav()` was rewritten. It now writes strings longer than 255 bytes,
  measures string widths in bytes (UTF-8), writes date times with a date
  time format, writes user defined missing values if the `missings` and
  `varmatrix` attributes are present, and writes variable labels per
  variable. Compressed files no longer store -100 wrongly, and writing
  large data frames is much faster. The temporary file for zsav files is
  now a tempfile instead of a file in the working directory. Variable
  labels longer than 255 bytes are truncated with a warning.

* `write.sav()` writes very long strings as SPSS expects them. The short
  names of the variables are now the upper case long names, which is needed
  for SPSS to join the segments of a very long string, a last segment of
  252 bytes has the full width and strings with more than 36 segments get
  names. Before, SPSS opened such strings as several variables.

* `write.por()` writes widths and formats of strings and numbers the way SPSS
  and PSPP expect. Strings of 249 to 255 bytes were written with a width of
  256, which cannot be read by PSPP, every string had the format `A8`, numbers
  and dates carried invalid formats and a column of empty strings was written
  as numeric.

* `write.por()` writes logical columns and times (`difftime`, `hms`). Columns
  of a class that cannot be written stop with an error. They used to end the R
  session.

* `write.por()` writes the value labels of every factor, the time of date
  times and distinct variable names. Only the labels of the last factor were
  written, date times lost their time and names that agreed in their first
  eight characters were written twice.

* `write.por()` writes strings in `to_encoding` ("CP1252" by default) as
  documented. The conversion was never carried out, so a por file held
  whatever encoding the R session used, which could differ from the encoding
  declared by `to_encoding` and from what `read.por()` assumed on reading it
  back. A character with no representation in `to_encoding` is replaced by
  the hex codes of its original bytes and reported in a warning, rather than
  turning the whole string into `NA` or silently losing it. `read.por()` now
  defaults `from_encoding` to "CP1252" to match; pass `from_encoding = NULL`
  for a file written in the session's own encoding, as `write.por()` did
  before.

* `write.sav()` recognizes a `.ZSAV` file ending the same as `.zsav`. The
  comparison was case sensitive, so an uppercase ending silently wrote an
  uncompressed sav file instead.

* `read.sav()` checks the variables of a very long string against its
  declared width before joining them: all segments but the last are 255 wide
  and the last one fits the rest. Files that do not match give a warning and
  the variables stay separate. Files read so far were not affected.

* Padding is no longer trimmed with a locale dependent check. On some
  platforms this could classify a byte of a multi byte character, such as
  the second byte of some CP932 characters, as whitespace and cut it from
  the end of a string. Only blanks are removed, tabs and line breaks at the
  end of a string are kept.

# readspss 0.20

## Bug fixes

* `read.sav()` can now read files in which the dictionary has no continuation
  records for string variables wider than 8 bytes, as written by IBM SPSS
  Modeler. These files used to be read with no rows or failed with a binary
  read error (ReadStat issue #319).

* `write.por()` no longer fails on negative numbers. The sign was
  dropped before the number was encoded, which produced an unreadable
  value and on some platforms crashed the session (#36). Files also
  carry two more digits of precision than before.

* `read.por()` no longer loses precision on values with long mantissas.
  The digits were accumulated into a single number that grew past what a
  double can hold exactly, so the low bits were lost before the value
  was assembled. `1e6` used to read back slightly wrong; it is now
  exact.

Portable files still do not round-trip bit-for-bit: about 75% of
arbitrary doubles survive a write and read unchanged, the rest differ in
the last decimal digit. That is far below any practical
significance, but exact comparisons such as `identical()` will fail on
some values.

These changes have been checked against readspss itself. They have not been
checked against SPSS.

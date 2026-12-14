#ifndef WRITE_DATA_H
#define WRITE_DATA_H

#include <Rcpp.h>
#include <fstream>

// One field is a column or, for strings wider than 255 bytes, a segment of a
// column. Numeric fields have a width of 0.
struct fields_t {
  Rcpp::IntegerVector col;   // zero based column in the data frame
  Rcpp::IntegerVector off;   // first byte of the string held by the field
  Rcpp::IntegerVector len;   // number of bytes of the string held by the field
  Rcpp::IntegerVector wid;   // width in bytes. 0 for numerics
};

void write_data(Rcpp::DataFrame dat, int32_t cflag, int64_t n,
                const fields_t &fields, std::fstream& sav, bool swapit);

#endif

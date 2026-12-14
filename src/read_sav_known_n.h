#ifndef READ_SAV_KNOWN_N_H
#define READ_SAV_KNOWN_N_H

#include <Rcpp.h>

#include "bytesource.h"
#include "recode.h"

// how the variables of a file are stored and read
struct SavColumns {
  // number of variables, string variables are 1 for the first part only
  int32_t kv;
  // 0 for numerics, else the width of the string in bytes
  std::vector<int32_t> width;
  // number of 8 byte pieces of a string
  std::vector<int32_t> pieces;
  // 1 for parts of a very long string with trailing spaces as data, 2 for its last part
  std::vector<uint8_t> keep;
  // missing value boundaries, bias of compressed values
  double lowest, highest;
  int32_t bias;
  // 1 for the variables that are read, empty if all are read
  std::vector<uint8_t> sel;
  // the rows that are read, sorted and zero based. Only used if rowsel is set
  std::vector<int64_t> rows;
  bool rowsel = false;
  // column vectors, null if only counting
  std::vector<SEXP> col;
};

/* Reads the data section. Counts the rows if no columns are given. Returns the
 * number of rows read, at most nmax. If
 * rowsel is set only the rows listed in rows are stored. replaced counts the strings with invalid
 * bytes. */
int64_t read_sav_rows (ByteSource& src, bool swapit, int32_t cflag,
                       int64_t nmax, SavColumns const& cols,
                       Recoder const& rec, int64_t& replaced);

#endif

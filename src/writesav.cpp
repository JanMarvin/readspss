/*
 * Copyright (C) 2014-2026 Jan Marvin Garbuszus
 *
 * This program is free software; you can redistribute it and/or modify it
 * under the terms of the GNU General Public License as published by the
 * Free Software Foundation; either version 2 of the License, or (at your
 * option) any later version.
 *
 * This program is distributed in the hope that it will be useful, but WITHOUT
 * ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
 * FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License for
 * more details.
 *
 * You should have received a copy of the GNU General Public License along
 * with this program. If not, see <http://www.gnu.org/licenses/>.
 */

#include <Rcpp.h>
#include <stdint.h>
#include <string>
#include <vector>
#include <cfloat>
#include <cmath>
#include <cstring>
#include <fstream>
#include <streambuf>

#include "spss.h"
#include "write_data.h"
#include "write_sav_compress.h"

//' writes the binary SPSS file
//'
//' @param filePath The full systempath to the sav file.
//' @param dat the data frame
//' @param info a list describing the fields of the file
//' @param compress the file
//' @param debug print debug information
//' @param is_zsav write zsav
//' @param tempPath path of a temporary file used for zsav files
//' @import Rcpp
//' @keywords internal
//' @noRd
// [[Rcpp::export]]
void writesav(const char * filePath, Rcpp::DataFrame dat, Rcpp::List info,
              uint8_t compress, bool debug, bool is_zsav,
              const char * tempPath, bool big_endian)
{
  fields_t fields;
  fields.col = info["col"];
  fields.off = info["off"];
  fields.len = info["len"];
  fields.wid = info["wid"];

  Rcpp::IntegerVector fclass = info["class"];   // see write.sav
  Rcpp::CharacterVector fname = info["name"];   // short name
  Rcpp::CharacterVector flabel = info["label"];
  Rcpp::IntegerVector fnmiss = info["nmiss"];
  Rcpp::List fmiss = info["miss"];
  Rcpp::IntegerVector disppar = info["disppar"];
  Rcpp::IntegerVector haslabel = info["haslabel"];
  Rcpp::List labtab = info["labtab"];

  std::string const product = Rcpp::as<std::string>(info["product"]);
  std::string const timestamp = Rcpp::as<std::string>(info["timestamp"]);
  std::string const datestamp = Rcpp::as<std::string>(info["datestamp"]);
  std::string const longvarname = Rcpp::as<std::string>(info["longvarnames"]);
  Rcpp::CharacterVector longstrings = info["longstrings"];
  Rcpp::List lmiss = info["lmiss"];

  // every entry is terminated by NUL and TAB
  std::string longstring;
  for (R_xlen_t i = 0; i < longstrings.size(); ++i) {
    longstring += Rcpp::as<std::string>(longstrings[i]);
    longstring += '\0';
    longstring += '\t';
  }

  int32_t const nfields = static_cast<int32_t>(fields.col.size());
  int64_t const n = dat.nrows();

  // number of 8 byte slots in a case
  int32_t k = 0;
  for (int32_t i = 0; i < nfields; ++i)
    k += (fields.wid[i] == 0) ? 1 : (fields.wid[i] + 7) / 8;

  std::fstream sav (filePath, std::ios::out | std::ios::binary);
  if (!sav.is_open())
    Rcpp::stop("Could not open %s for writing.", filePath);

  // big_endian is the byte order of the file, bytes are swapped if the system
  // has the other one
  int32_t const probe = 1;
  unsigned char first_byte = 0;
  memcpy(&first_byte, &probe, 1);
  bool const host_big = first_byte == 0;
  bool const swapit = big_endian != host_big;

  int32_t rtype = 0, subtyp = 0, size = 0, count = 0;

  std::string spss = "$FL2@(#)";
  if (is_zsav)
    spss = "$FL3@(#)";
  writestr(spss, static_cast<int32_t>(spss.size()), sav);

  std::string datalabel = product;
  datalabel.resize(56, ' ');
  sav.write(datalabel.data(), 56);

  int32_t const arch = 2;
  writebin(arch, sav, swapit);

  writebin(k, sav, swapit);

  int32_t cflag = 0, cwvariables = 0;

  if (compress)
    cflag = 1;
  if (is_zsav)
    cflag = 2;

  writebin(cflag, sav, swapit);
  writebin(cwvariables, sav, swapit);

  int32_t const ncases = static_cast<int32_t>(n);
  writebin(ncases, sav, swapit);

  double const bias = 100;
  writebin(bias, sav, swapit);

  std::string datestr = datestamp;
  datestr.resize(9, ' ');
  sav.write(datestr.data(), 9);

  std::string timestr = timestamp;
  timestr.resize(8, ' ');
  sav.write(timestr.data(), 8);

  std::string filelabel (64, ' ');
  sav.write(filelabel.data(), 64);

  // padding to the 176 bytes of the header
  std::string pad (3, '\0');
  sav.write(pad.data(), 3);

  // rtype 2 -----------------------------------------------------------------
  for (int32_t i = 0; i < nfields; ++i) {

    int32_t const wid = fields.wid[i];

    rtype = 2;
    writebin(rtype, sav, swapit);

    int32_t const vartype = wid;
    writebin(vartype, sav, swapit);

    std::string lab = Rcpp::as<std::string>(flabel[i]);

    int32_t const vlflag = lab.empty() ? 0 : 1;
    writebin(vlflag, sav, swapit);

    int32_t const nmiss = fnmiss[i];
    writebin(nmiss, sav, swapit);

    // print and write format: decimals, width, type, 0
    uint8_t fmt[4] = {0, 0, 0, 0};

    switch (fclass[i]) {
    case 0: // double
      fmt[0] = 2; fmt[1] = 8; fmt[2] = 5;
      break;
    case 2: // integer, factor and logical
      fmt[0] = 0; fmt[1] = 8; fmt[2] = 5;
      break;
    case 20: // date: SDATE
      fmt[0] = 0; fmt[1] = 10; fmt[2] = 39;
      break;
    case 21: // time: TIME
      fmt[0] = 0; fmt[1] = 8; fmt[2] = 21;
      break;
    case 25: // time difference: DTIME
      fmt[0] = 0; fmt[1] = 12; fmt[2] = 25;
      break;
    case 22: // date and time: DATETIME
      fmt[0] = 0; fmt[1] = 20; fmt[2] = 22;
      break;
    default: // string
      fmt[0] = 0; fmt[1] = static_cast<uint8_t>(wid); fmt[2] = 1;
      break;
    }

    int32_t const fmt32 = static_cast<int32_t>(
      (static_cast<uint32_t>(fmt[2]) << 16) |
      (static_cast<uint32_t>(fmt[1]) << 8) | static_cast<uint32_t>(fmt[0]));
    writebin(fmt32, sav, swapit);
    writebin(fmt32, sav, swapit);

    std::string nvarname = Rcpp::as<std::string>(fname[i]);
    nvarname.resize(8, ' ');
    sav.write(nvarname.data(), 8);

    if (vlflag == 1) {

      int32_t const origlen = static_cast<int32_t>(lab.size());
      writebin(origlen, sav, swapit);

      lab.resize(static_cast<size_t>((origlen + 3) / 4) * 4, ' ');
      sav.write(lab.data(), static_cast<std::streamsize>(lab.size()));
    }

    // missing values
    if (nmiss != 0) {

      int32_t const nvals = std::abs(nmiss);

      if (wid == 0) {
        Rcpp::NumericVector mv = Rcpp::as<Rcpp::NumericVector>(fmiss[i]);
        for (int32_t m = 0; m < nvals; ++m) {
          double val_d = mv[m];
          writebin(val_d, sav, swapit);
        }
      } else {
        Rcpp::CharacterVector mv = Rcpp::as<Rcpp::CharacterVector>(fmiss[i]);
        for (int32_t m = 0; m < nvals; ++m) {
          std::string val_s = Rcpp::as<std::string>(mv[m]);
          val_s.resize(8, ' ');
          sav.write(val_s.data(), 8);
        }
      }
    }

    // continuation records of strings wider than 8 bytes
    int32_t const ncont = (wid > 8) ? (wid + 7) / 8 - 1 : 0;

    for (int32_t c = 0; c < ncont; ++c) {
      rtype = 2;
      writebin(rtype, sav, swapit);

      int32_t const cont = -1;
      writebin(cont, sav, swapit);

      int32_t const zero = 0;
      writebin(zero, sav, swapit);
      writebin(zero, sav, swapit);
      writebin(zero, sav, swapit);
      writebin(zero, sav, swapit);

      std::string blank (8, ' ');
      sav.write(blank.data(), 8);
    }
  }

  // rtype 3 and 4 -----------------------------------------------------------
  bool trimmed = false;
  for (int32_t i = 0; i < haslabel.size(); ++i) {

    rtype = 3;
    writebin(rtype, sav, swapit);

    Rcpp::IntegerVector code = Rcpp::as<Rcpp::IntegerVector>(labtab[i]);

    std::vector<std::string> labs = code.attr("names");

    int32_t const nolab = static_cast<int32_t>(code.size());
    writebin(nolab, sav, swapit);

    for (int32_t j = 0; j < nolab; ++j) {

      double const coden = code[j];
      std::string lab = labs[static_cast<size_t>(j)];

      writebin(coden, sav, swapit);

      if (lab.size() > 120) {
        // do not cut in the middle of a UTF-8 character
        size_t cut = 120;
        while (cut > 0 && (static_cast<unsigned char>(lab[cut]) & 0xC0) == 0x80)
          --cut;
        lab.resize(cut);
        trimmed = true;
      }

      uint8_t const lablen = static_cast<uint8_t>(lab.size());
      writebin(lablen, sav, swapit);

      // the length byte and the label fill a multiple of 8 bytes
      lab.resize(static_cast<size_t>((lablen + 1 + 7) / 8) * 8 - 1, ' ');
      sav.write(lab.data(), static_cast<std::streamsize>(lab.size()));
    }

    rtype = 4;
    writebin(rtype, sav, swapit);

    int32_t const nolabel = 1;
    writebin(nolabel, sav, swapit);

    int32_t const lab_id = haslabel[i];
    writebin(lab_id, sav, swapit);
  }

  if (trimmed)
    Rcpp::warning("Label longer than 120 bytes found. Trimmed to 120 bytes.");

  // rtype 7 -----------------------------------------------------------------

  // subtype 3: machine integer info
  rtype = 7; subtyp = 3; size = 4; count = 8;
  writebin(rtype, sav, swapit);
  writebin(subtyp, sav, swapit);
  writebin(size, sav, swapit);
  writebin(count, sav, swapit);
  {
    int32_t const mach[8] = {
      22, 0, 0,  // version
      -1,        // machine code
      1,         // IEEE floating point
      1,         // bytecode compression
      big_endian ? 1 : 2, // endianness
      65001      // UTF-8
    };
    for (int32_t m = 0; m < 8; ++m) {
      int32_t val_i = mach[m];
      writebin(val_i, sav, swapit);
    }
  }

  // subtype 4: machine floating point info
  rtype = 7; subtyp = 4; size = 8; count = 3;
  writebin(rtype, sav, swapit);
  writebin(subtyp, sav, swapit);
  writebin(size, sav, swapit);
  writebin(count, sav, swapit);
  {
    double const flt[3] = {
      -DBL_MAX,                      // system missing
      DBL_MAX,                       // highest
      std::nextafter(-DBL_MAX, 0.0)  // lowest
    };
    for (int32_t m = 0; m < 3; ++m) {
      double val_d = flt[m];
      writebin(val_d, sav, swapit);
    }
  }

  // subtype 11: display parameters
  rtype = 7; subtyp = 11; size = 4;
  count = static_cast<int32_t>(disppar.size());
  writebin(rtype, sav, swapit);
  writebin(subtyp, sav, swapit);
  writebin(size, sav, swapit);
  writebin(count, sav, swapit);

  for (int32_t i = 0; i < count; ++i) {
    int32_t val_i = disppar[i];
    writebin(val_i, sav, swapit);
  }

  // subtype 13: long variable names
  if (!longvarname.empty()) {
    rtype = 7; subtyp = 13; size = 1;
    count = static_cast<int32_t>(longvarname.size());
    writebin(rtype, sav, swapit);
    writebin(subtyp, sav, swapit);
    writebin(size, sav, swapit);
    writebin(count, sav, swapit);
    sav.write(longvarname.data(), count);
  }

  // subtype 14: very long strings
  if (!longstring.empty()) {
    rtype = 7; subtyp = 14; size = 1;
    count = static_cast<int32_t>(longstring.size());
    writebin(rtype, sav, swapit);
    writebin(subtyp, sav, swapit);
    writebin(size, sav, swapit);
    writebin(count, sav, swapit);
    sav.write(longstring.data(), count);
  }

  // subtype 22: missing values of strings wider than 8 bytes
  if (lmiss.size() > 0) {

    Rcpp::CharacterVector lmissnames = Rcpp::as<Rcpp::CharacterVector>(lmiss.names());
    std::string payload;

    for (R_xlen_t i = 0; i < lmiss.size(); ++i) {

      std::string const vn = Rcpp::as<std::string>(lmissnames[i]);
      Rcpp::CharacterVector vals = Rcpp::as<Rcpp::CharacterVector>(lmiss[i]);

      int32_t vnlen = static_cast<int32_t>(vn.size());
      int8_t const nvals = static_cast<int8_t>(vals.size());
      int32_t vlen = 8;

      if (swapit) {
        vnlen = swap_endian(vnlen);
        vlen = swap_endian(vlen);
      }

      payload.append(reinterpret_cast<const char *>(&vnlen), sizeof(vnlen));
      payload += vn;
      payload.push_back(static_cast<char>(nvals));
      payload.append(reinterpret_cast<const char *>(&vlen), sizeof(vlen));

      for (R_xlen_t m = 0; m < vals.size(); ++m) {
        std::string val = Rcpp::as<std::string>(vals[m]);
        val.resize(8, ' ');
        payload += val;
      }
    }

    rtype = 7; subtyp = 22; size = 1;
    count = static_cast<int32_t>(payload.size());
    writebin(rtype, sav, swapit);
    writebin(subtyp, sav, swapit);
    writebin(size, sav, swapit);
    writebin(count, sav, swapit);
    sav.write(payload.data(), count);
  }

  // subtype 16: number of cases
  rtype = 7; subtyp = 16; size = 8; count = 2;
  writebin(rtype, sav, swapit);
  writebin(subtyp, sav, swapit);
  writebin(size, sav, swapit);
  writebin(count, sav, swapit);
  {
    int64_t const one = 1;
    writebin(one, sav, swapit);
    writebin(n, sav, swapit);
  }

  // subtype 20: character encoding
  {
    std::string const enc = "UTF-8";
    rtype = 7; subtyp = 20; size = 1;
    count = static_cast<int32_t>(enc.size());
    writebin(rtype, sav, swapit);
    writebin(subtyp, sav, swapit);
    writebin(size, sav, swapit);
    writebin(count, sav, swapit);
    sav.write(enc.data(), count);
  }

  rtype = 999;
  writebin(rtype, sav, swapit);

  int32_t const unk8 = 0;
  writebin(unk8, sav, swapit);

  if (is_zsav) {

    // the data is written to a temporary file and compressed from there
    std::string const tempstr = tempPath;
    std::fstream tmp (tempstr, std::ios::out | std::ios::binary);
    // #nocov start
    if (!tmp.is_open())
      Rcpp::stop("Could not open the temporary file %s.", tempPath);
    // #nocov end

    try {
      write_data(dat, cflag, n, fields, tmp, swapit);
      tmp.close();

      write_sav_compress(sav, tempstr, swapit, debug);
    } catch (...) {
      tmp.close();
      std::remove(tempstr.c_str());
      throw;
    }

    std::remove(tempstr.c_str());

  } else {
    write_data(dat, cflag, n, fields, sav, swapit);
  }

  sav.close();
}

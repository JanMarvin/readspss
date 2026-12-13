/*
 * Copyright (C) 2018-2026 Jan Marvin Garbuszus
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

#ifndef READSPSS_SAVENC_H
#define READSPSS_SAVENC_H

#include <Rcpp.h>

#include <ctype.h>
#include <string>

#include "recode.h"

// lower case letters and digits of a name, without a revision like :1987
inline std::string normalize_encoding(std::string const& name) {

  std::string out;
  for (size_t i = 0; i < name.size(); ++i) {
    if (name[i] == ':')
      break;
    unsigned char const c = static_cast<unsigned char>(name[i]);
    if (isalnum(c))
      out += static_cast<char>(tolower(c));
  }
  return out;
}

/* The name of an encoding as it is used here: the name of a table of the
 * recoder if there is one, else a name for iconv. Unknown names stay as they
 * are.
 */
inline std::string canonical_encoding(std::string const& name) {

  std::string const norm = normalize_encoding(name);

  if (norm.empty())
    return "";

  if (norm == "utf8" || norm == "cp65001")
    return "UTF-8";

  if (norm == "ascii" || norm == "usascii" || norm == "ansix341968" ||
      norm == "cp20127")
    return "US-ASCII";

  if (norm == "latin1" || norm == "l1" || norm == "cp28591")
    return "ISO-8859-1";

  if (norm == "latin2" || norm == "cp28592")
    return "ISO-8859-2";

  if (norm == "latin9" || norm == "cp28605")
    return "ISO-8859-15";

  if (norm == "macintosh" || norm == "macroman" || norm == "xmacroman" ||
      norm == "cp10000")
    return "x-MacRoman";

  for (SingleByteEncoding const& enc : single_byte_encodings) {
    std::string const tab = normalize_encoding(enc.name);

    if (norm == tab)
      return enc.name;

    // cp1252, cp437
    if (tab.compare(0, 7, "windows") == 0 && norm == "cp" + tab.substr(7))
      return enc.name;

    if (tab.compare(0, 3, "ibm") == 0 && norm == "cp" + tab.substr(3))
      return enc.name;
  }

  return name;
}

// the encoding of the character code of a file
inline std::string charcode_encoding(int32_t cc) {

  switch (cc) {
  case 2:  // supposed to be ASCII, but files with 8 bit characters exist
  case 3:
    return "windows-1252";
  case 4:
  case 932:
    return "CP932";
  case 437:
    return "IBM437";
  case 850:
    return "IBM850";
  case 852:
    return "IBM852";
  case 857:
    return "IBM857";
  case 862:
    return "IBM862";
  case 866:
    return "IBM866";
  case 874:
    return "CP874";
  case 936:
    return "CP936";
  case 949:
    return "CP949";
  case 950:
    return "BIG5";
  case 1200:
    return "UCS-2LE";
  case 1201:
    return "UCS-2BE";
  case 1250:
  case 1251:
  case 1252:
  case 1253:
  case 1254:
  case 1255:
  case 1256:
  case 1257:
  case 1258:
    return "windows-" + std::to_string(cc);
  case 10000:
    return "x-MacRoman";
  case 20127:
    return "US-ASCII";
  case 28591:
    return "ISO-8859-1";
  case 28592:
    return "ISO-8859-2";
  case 28593:
    return "ISO-8859-3";
  case 28594:
    return "ISO-8859-4";
  case 28595:
    return "ISO-8859-5";
  case 28596:
    return "ISO-8859-6";
  case 28597:
    return "ISO-8859-7";
  case 28598:
    return "ISO-8859-8";
  case 28599:
    return "ISO-8859-9";
  case 28603:
    return "ISO-8859-13";
  case 28605:
    return "ISO-8859-15";
  case 65001:
    return "UTF-8";
  }

  return "";
}

/* The number of bytes of a UTF-8 string without an incomplete sequence at its
 * end. Fields of a file have a fixed width in bytes and a character can be cut
 * at the end of it.
 */
inline size_t utf8_complete_length(const char* s, size_t n) {

  const unsigned char* const b = reinterpret_cast<const unsigned char*>(s);

  for (size_t back = 1; back <= 3 && back <= n; ++back) {
    unsigned char const c = b[n - back];

    // continuation byte, look further back
    if (c >= 0x80 && c < 0xC0)
      continue;

    size_t need = 0;
    if (c >= 0xC2 && c <= 0xDF) need = 2;
    else if (c >= 0xE0 && c <= 0xEF) need = 3;
    else if (c >= 0xF0 && c <= 0xF4) need = 4;

    return need > back ? n - back : n;
  }

  return n;
}

/* Converts the text of a file to UTF-8. Single byte encodings and UTF-8 are
 * converted here, other encodings by iconv of R.
 */
class TextConverter {

public:

  TextConverter() {}

  explicit TextConverter(std::string const& encoding)
    : name_(encoding), rec_(make_recoder(encoding)) {}

  bool active() const { return !name_.empty(); }
  Recoder const& recoder() const { return rec_; }
  std::string const& name() const { return name_; }

  // the strings of encodings without a table are converted by iconv
  bool by_iconv() const { return active() && !rec_.active(); }

  int64_t replaced = 0;

  std::string operator()(std::string const& x) {

    if (!rec_.active())
      return x;

    unsigned char bits = 0;
    for (size_t i = 0; i < x.size(); ++i)
      bits = static_cast<unsigned char>(bits | static_cast<unsigned char>(x[i]));

    if (bits < 0x80)
      return x;

    size_t const len = rec_.utf8 ? utf8_complete_length(x.data(), x.size()) : x.size();

    std::string out;
    if (!to_utf8(x.data(), len, rec_, out))
      ++replaced;

    return out;
  }

  // all strings of a vector, also by iconv
  std::vector<std::string> operator()(std::vector<std::string> const& x) {

    std::vector<std::string> out(x);

    if (!active())
      return out;

    if (by_iconv()) {
      Rcpp::CharacterVector v = (*this)(Rcpp::wrap(x));
      for (size_t i = 0; i < out.size(); ++i)
        out[i] = Rcpp::as<std::string>(v[static_cast<R_xlen_t>(i)]);
      return out;
    }

    for (size_t i = 0; i < out.size(); ++i)
      out[i] = (*this)(x[i]);

    return out;
  }

  std::string text(std::string const& x) {
    if (by_iconv())
      return (*this)(std::vector<std::string>(1, x))[0];
    return (*this)(x);
  }

  Rcpp::CharacterVector operator()(Rcpp::CharacterVector const& x) {

    if (!active() || x.size() == 0)
      return x;

    if (by_iconv()) {
      Rcpp::Function iconv("iconv");
      return iconv(x, Rcpp::Named("from", name_), Rcpp::Named("to", "UTF-8"),
                   Rcpp::Named("sub", "byte"));
    }

    Rcpp::CharacterVector out = Rcpp::clone(x);

    for (R_xlen_t i = 0; i < x.size(); ++i) {
      SEXP const s = STRING_ELT(x, i);
      if (s == NA_STRING)
        continue;

      std::string const in(CHAR(s), static_cast<size_t>(LENGTH(s)));
      std::string const conv = (*this)(in);

      if (conv != in || rec_.utf8)
        SET_STRING_ELT(out, i, Rf_mkCharLenCE(conv.data(),
                                              static_cast<int>(conv.size()),
                                              CE_UTF8));
    }

    return out;
  }

private:

  std::string name_;
  Recoder rec_;
};

// R strings of text converted to UTF-8, marked as such
inline Rcpp::CharacterVector utf8_vector(std::vector<std::string> const& x,
                                         bool converted) {

  Rcpp::CharacterVector out(static_cast<R_xlen_t>(x.size()));

  for (size_t i = 0; i < x.size(); ++i) {
    // R strings end at the first zero byte
    size_t const len = x[i].find('\0') == std::string::npos ?
      x[i].size() : x[i].find('\0');

    SET_STRING_ELT(out, static_cast<R_xlen_t>(i),
                   Rf_mkCharLenCE(x[i].data(), static_cast<int>(len),
                                  converted ? CE_UTF8 : CE_NATIVE));
  }

  return out;
}

inline Rcpp::CharacterVector utf8_scalar(std::string const& x, bool converted) {
  return utf8_vector(std::vector<std::string>(1, x), converted);
}

#endif

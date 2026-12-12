#ifndef READSPSS_RECODE_H
#define READSPSS_RECODE_H

#include <stdint.h>
#include <string>
#include <vector>

#include "encodings.h"

// conversion of strings between UTF-8 and the encoding of a file. UTF-8 and the
// single byte encodings are converted here, others in R
struct Recoder {
  // the encoding is UTF-8, strings are only checked
  bool utf8 = false;
  // the table of a single byte encoding
  const SingleByteEncoding* table = nullptr;

  bool active() const { return utf8 || table != nullptr; }
};

inline Recoder make_recoder(const std::string& encoding) {

  Recoder rec;

  if (encoding == "UTF-8") {
    rec.utf8 = true;
    return rec;
  }

  for (SingleByteEncoding const& enc : single_byte_encodings) {
    if (encoding != enc.name) continue;

    rec.table = &enc;
    break;
  }

  return rec;
}

inline void append_utf8(std::string& out, uint32_t cp) {
  if (cp < 0x80) {
    out += static_cast<char>(cp);
  } else if (cp < 0x800) {
    out += static_cast<char>(0xC0 | (cp >> 6));
    out += static_cast<char>(0x80 | (cp & 0x3F));
  } else if (cp < 0x10000) {
    out += static_cast<char>(0xE0 | (cp >> 12));
    out += static_cast<char>(0x80 | ((cp >> 6) & 0x3F));
    out += static_cast<char>(0x80 | (cp & 0x3F));
  } else {
    out += static_cast<char>(0xF0 | (cp >> 18));
    out += static_cast<char>(0x80 | ((cp >> 12) & 0x3F));
    out += static_cast<char>(0x80 | ((cp >> 6) & 0x3F));
    out += static_cast<char>(0x80 | (cp & 0x3F));
  }
}

/* The UTF-8 sequence at the start of s with n bytes. Returns its length and its
 * code point in cp, or 0 if it is invalid. Then skip is the number of bytes
 * replaced by a single replacement character: the start of a sequence and the
 * continuation bytes valid so far, or a single byte that starts no sequence.
 */
inline size_t utf8_sequence(const unsigned char* s, size_t n, uint32_t& cp, size_t& skip) {

  unsigned char const b0 = s[0];
  skip = 1;

  if (b0 < 0x80) {
    cp = b0;
    return 1;
  }

  size_t len = 0;
  unsigned char lo = 0x80, hi = 0xBF;
  if (b0 >= 0xC2 && b0 <= 0xDF) {
    len = 2;
    cp = b0 & 0x1F;
  } else if (b0 >= 0xE0 && b0 <= 0xEF) {
    len = 3;
    cp = b0 & 0x0F;
    if (b0 == 0xE0) lo = 0xA0;
    if (b0 == 0xED) hi = 0x9F;
  } else if (b0 >= 0xF0 && b0 <= 0xF4) {
    len = 4;
    cp = b0 & 0x07;
    if (b0 == 0xF0) lo = 0x90;
    if (b0 == 0xF4) hi = 0x8F;
  } else {
    return 0;
  }

  for (size_t k = 1; k < len; ++k) {
    // only the second byte has narrower limits
    unsigned char const min = k == 1 ? lo : 0x80;
    unsigned char const max = k == 1 ? hi : 0xBF;
    if (k >= n || s[k] < min || s[k] > max) {
      skip = k;
      return 0;
    }
    cp = (cp << 6) | (s[k] & 0x3F);
  }

  return len;
}

// converts the n bytes of s to UTF-8 in out, returns false if bytes were replaced
inline bool to_utf8(const char* s, size_t n, Recoder const& rec, std::string& out) {

  out.clear();
  bool ok = true;
  const unsigned char* const bytes = reinterpret_cast<const unsigned char*>(s);

  if (rec.table != nullptr) {
    for (size_t i = 0; i < n; ++i) {
      unsigned char const b = bytes[i];
      if ((rec.table->invalid[b / 64] >> (b % 64)) & 1) ok = false;
      append_utf8(out, rec.table->to_unicode[b]);
    }
    return ok;
  }

  size_t i = 0;
  while (i < n) {
    uint32_t cp = 0;
    size_t skip = 1;
    size_t const len = utf8_sequence(bytes + i, n - i, cp, skip);
    if (len > 0) {
      out.append(s + i, len);
      i += len;
    } else {
      // U+FFFD
      out += "\xEF\xBF\xBD";
      ok = false;
      i += skip;
    }
  }
  return ok;
}

#endif

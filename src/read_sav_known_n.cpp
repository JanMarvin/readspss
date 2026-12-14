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

#include <math.h>
#include <float.h>

#include "spss.h"
#include "read_sav_known_n.h"
#include "savenc.h"

namespace {

// bytes of the pieces of a string to a CHARSXP. Bytes after the declared width
// and after a zero byte are padding, trailing blanks are padding unless they
// are data of a part of a very long string. part is 1 for a part of a very
// long string with more parts following, 2 for the last part
inline SEXP make_cell (const char* s, size_t len, size_t width, uint8_t part,
                       Recoder const& rec, int64_t& replaced) {

  if (len > width)
    len = width;

  const void* const zero = memchr(s, 0, len);
  if (zero != nullptr)
    len = static_cast<size_t>(static_cast<const char*>(zero) - s);

  if (part != 1) {
    while (len > 0 && s[len - 1] == ' ')
      --len;
  }

  unsigned char bits = 0;
  for (size_t i = 0; i < len; ++i)
    bits = static_cast<unsigned char>(bits | static_cast<unsigned char>(s[i]));

  // the parts of a very long string are cut at a number of bytes, which can
  // be in the middle of a character. They are checked after they are joined
  if (bits >= 0x80 && rec.utf8 && part != 0)
    return Rf_mkCharLenCE(s, static_cast<int>(len), CE_UTF8);

  if (bits >= 0x80 && rec.utf8)
    len = utf8_complete_length(s, len);

  if (bits < 0x80 || !rec.active())
    return Rf_mkCharLenCE(s, static_cast<int>(len), CE_NATIVE);

  std::string out;
  if (!to_utf8(s, len, rec, out))
    ++replaced;

  return Rf_mkCharLenCE(out.data(), static_cast<int>(out.size()), CE_UTF8);
}

}

int64_t read_sav_rows (ByteSource& src, bool swapit, int32_t cflag,
                       int64_t nmax, SavColumns const& cols,
                       Recoder const& rec, int64_t& replaced) {

  size_t const kv = static_cast<size_t>(cols.kv);
  bool const fill = !cols.col.empty();
  int64_t nn = 0;

  // buffer for the parts of a string
  std::vector<char> sbuf;

  if (cflag == 0) {

    // the bytes of a row
    int64_t rowbytes = 0;
    for (size_t k = 0; k < kv; ++k)
      rowbytes += cols.width[k] == 0 ? 8 : 8 * cols.pieces[k];

    if (!fill) {
      int64_t const rows = rowbytes > 0 ? src.total() / rowbytes : 0;
      return std::min(rows, nmax);
    }

    size_t ri = 0;

    for (int64_t row = 0; nn < nmax; ++row) {

      bool store = true;

      if (cols.rowsel) {
        store = cols.rows[ri] == row;
      }

      if (!store) {
        // #nocov start
        if (!src.ensure(static_cast<size_t>(rowbytes)))
          return nn;
        // #nocov end
        src.skip(static_cast<size_t>(rowbytes));
        continue;
      }

      for (size_t k = 0; k < kv; ++k) {

        bool const use = cols.sel.empty() || cols.sel[k] != 0;

        if (cols.width[k] == 0) {

          // #nocov start
          if (!src.ensure(8))
            return nn;
          // #nocov end

          if (use) {
            double val;
            memcpy(&val, src.data(), 8);
            if (swapit)
              val = swap_endian(val);

            // Not sure why, but -DBL_MAX is a missing in some sav-files
            if (val < cols.lowest || val > cols.highest || val == -DBL_MAX)
              val = NA_REAL;

            REAL(cols.col[k])[nn] = val;
          }

          src.skip(8);

        } else {

          size_t const bytes = static_cast<size_t>(cols.pieces[k]) * 8;

          // #nocov start
          if (!src.ensure(bytes))
            return nn;
          // #nocov end

          if (use)
            SET_STRING_ELT(cols.col[k], nn,
                           make_cell(reinterpret_cast<const char*>(src.data()),
                                     bytes, static_cast<size_t>(cols.width[k]),
                                     cols.keep[k], rec, replaced));
          src.skip(bytes);
        }
      }

      ++nn;
      if (cols.rowsel)
        ++ri;
    }

    return nn;
  }

  // compressed. The command bytes of eight values are followed by the values
  // that are not stored in a command byte
  uint8_t ops[8];
  int32_t opi = 8;
  bool eof = false;

  // the next command, -1 at the end of the data. Padding is skipped
  auto next_op = [&]() -> int32_t {
    for (;;) {
      if (opi == 8) {
        if (!src.ensure(8))
          return -1;
        memcpy(ops, src.data(), 8);
        src.skip(8);
        opi = 0;
      }
      int32_t const op = ops[opi++];
      if (op != 0)
        return op;
    }
  };

  size_t ri = 0;
  int64_t row = 0;

  while (nn < nmax && !eof) {

    bool store = true;

    if (cols.rowsel) {
      store = cols.rows[ri] == row;
    }

    size_t k = 0;

    for (; k < kv; ++k) {

      if (cols.width[k] == 0) {

        int32_t const op = next_op();

        if (op < 0 || op == 252) {
          eof = true;
          break;
        }

        double val = NA_REAL;

        if (op <= 251) {
          if (!(op < cols.lowest || op > cols.highest))
            val = op - cols.bias;
        } else if (op == 253) {
          if (!src.ensure(8)) {
            eof = true;
            break;
          }
          memcpy(&val, src.data(), 8);
          src.skip(8);
          if (swapit)
            val = swap_endian(val);
          if (val < cols.lowest || val > cols.highest || val == -DBL_MAX)
            val = NA_REAL;
        }

        if (fill && store && (cols.sel.empty() || cols.sel[k] != 0))
          REAL(cols.col[k])[nn] = val;

      } else {

        size_t const np = static_cast<size_t>(cols.pieces[k]);
        sbuf.resize(np * 8);
        bool na = false;

        for (size_t p = 0; p < np; ++p) {

          int32_t const op = next_op();

          if (op < 0 || op == 252) {
            eof = true;
            break;
          }

          if (op == 254) {
            memset(&sbuf[p * 8], ' ', 8);
          } else if (op == 255) {
            na = true;
            break;
          } else {
            // 253, the values 1 to 251 are not expected for strings
            if (!src.ensure(8)) {
              eof = true;
              break;
            }
            memcpy(&sbuf[p * 8], src.data(), 8);
            src.skip(8);
          }
        }

        if (eof)
          break;

        if (fill && store && (cols.sel.empty() || cols.sel[k] != 0))
          SET_STRING_ELT(cols.col[k], nn,
                         na ? NA_STRING :
                         make_cell(sbuf.data(), sbuf.size(),
                                   static_cast<size_t>(cols.width[k]),
                                   cols.keep[k], rec, replaced));
      }
    }

    if (k == kv) {
      ++row;
      if (store) {
        ++nn;
        if (cols.rowsel)
          ++ri;
      }
    }
  }

  return nn;
}

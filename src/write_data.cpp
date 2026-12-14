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
#include <algorithm>
#include <cmath>
#include <cfloat>
#include <cstring>
#include <fstream>

#include "spss.h"
#include "write_data.h"

void write_data(Rcpp::DataFrame dat, int32_t cflag, int64_t n,
                const fields_t &fields, std::fstream& sav, bool swapit) {

  // #nocov start
  if (!sav.is_open())
    Rcpp::stop("Could not write data");
  // #nocov end

  int32_t const nfields = static_cast<int32_t>(fields.col.size());

  // convert every column once instead of every cell
  std::vector<Rcpp::NumericVector> numcol(static_cast<size_t>(nfields));
  std::vector<Rcpp::CharacterVector> chrcol(static_cast<size_t>(nfields));

  for (int32_t j = 0; j < nfields; ++j) {
    if (fields.wid[j] == 0)
      numcol[static_cast<size_t>(j)] =
        Rcpp::as<Rcpp::NumericVector>(dat[fields.col[j]]);
    else
      chrcol[static_cast<size_t>(j)] =
        Rcpp::as<Rcpp::CharacterVector>(dat[fields.col[j]]);
  }

  if (cflag) {

    // The data is stored in blocks. A block starts with 8 opcodes, followed
    // by the payload of the opcodes that need one (253).
    uint8_t ops[8] = {0, 0, 0, 0, 0, 0, 0, 0};
    int32_t nops = 0;
    std::vector<char> payload;

    for (int64_t i = 0; i < n; ++i) {
      for (int32_t j = 0; j < nfields; ++j) {

        int32_t const wid = fields.wid[j];
        // numerics use one slot, strings one slot per 8 bytes
        int32_t const nslots = (wid == 0) ? 1 : (wid + 7) / 8;

        std::string val_s;
        if (wid > 0) {
          SEXP const elt = chrcol[static_cast<size_t>(j)][i];
          if (elt != NA_STRING)
            val_s = Rcpp::as<std::string>(elt);

          size_t const off = static_cast<size_t>(fields.off[j]);
          if (off < val_s.size())
            val_s = val_s.substr(off, static_cast<size_t>(fields.len[j]));
          else
            val_s.clear();

          val_s.resize(static_cast<size_t>(nslots) * 8, ' ');
        }

        for (int32_t s = 0; s < nslots; ++s) {

          uint8_t op = 0;
          char bytes[8] = {0, 0, 0, 0, 0, 0, 0, 0};
          bool haspayload = false;

          if (wid == 0) {

            double const val_d = numcol[static_cast<size_t>(j)][i];

            if (std::isnan(val_d) || std::isinf(val_d)) {
              op = 255; // sysmis
            } else if (val_d == std::floor(val_d) && val_d >= -99 &&
                       val_d <= 151) {
              op = static_cast<uint8_t>(val_d + 100);
            } else {
              op = 253;
              haspayload = true;
              std::memcpy(bytes, &val_d, 8);
              if (swapit)
                std::reverse(bytes, bytes + 8);
            }

          } else {

            std::string const slot = val_s.substr(static_cast<size_t>(s) * 8, 8);

            if (slot == "        ") {
              op = 254; // 8 blanks
            } else {
              op = 253;
              haspayload = true;
              std::memcpy(bytes, slot.data(), 8);
            }
          }

          ops[nops] = op;
          ++nops;
          if (haspayload)
            payload.insert(payload.end(), bytes, bytes + 8);

          if (nops == 8) {
            sav.write(reinterpret_cast<const char*>(ops), 8);
            sav.write(payload.data(), static_cast<std::streamsize>(payload.size()));
            std::memset(ops, 0, 8);
            nops = 0;
            payload.clear();
          }
        }
      }
    }

    // opcode 252 marks the end of the data. It is not written to zsav files.
    if (cflag != 2) {
      ops[nops] = 252;
      ++nops;
    }

    if (nops > 0) {
      sav.write(reinterpret_cast<const char*>(ops), 8);
      sav.write(payload.data(), static_cast<std::streamsize>(payload.size()));
    }

  } else {

    for (int64_t i = 0; i < n; ++i) {
      for (int32_t j = 0; j < nfields; ++j) {

        int32_t const wid = fields.wid[j];

        if (wid == 0) {

          double val_d = numcol[static_cast<size_t>(j)][i];

          if (std::isnan(val_d) || std::isinf(val_d))
            val_d = -DBL_MAX;

          writebin(val_d, sav, swapit);

        } else {

          std::string val_s;
          SEXP const elt = chrcol[static_cast<size_t>(j)][i];
          if (elt != NA_STRING)
            val_s = Rcpp::as<std::string>(elt);

          size_t const off = static_cast<size_t>(fields.off[j]);
          if (off < val_s.size())
            val_s = val_s.substr(off, static_cast<size_t>(fields.len[j]));
          else
            val_s.clear();

          val_s.resize(static_cast<size_t>((wid + 7) / 8) * 8, ' ');

          sav.write(val_s.data(), static_cast<std::streamsize>(val_s.size()));
        }
      }
    }
  }
}

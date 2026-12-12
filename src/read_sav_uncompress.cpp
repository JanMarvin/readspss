/*
 * Copyright (C) 2018-2025 Jan Marvin Garbuszus
 *
 * zlib header information by Evan Miller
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

#include <fstream>
#include <string>
#include <zlib.h>

#include "spss.h"

std::string read_sav_uncompress (std::fstream& sav,
                                 const bool swapit, bool debug) {
  uint64_t zhead_ofs = 0, ztail_ofs = 0, ztail_len = 0;

  int64_t bias = 0;
  int64_t zero = 0;
  int32_t block_size = 0;
  int32_t n_blocks = 0;

  int64_t uncompr_ofs = 0;
  int64_t compr_ofs = 0;
  int32_t uncompr_size = 0;
  int32_t compr_size = 0;

  // read zheader
  zhead_ofs = readbin(zhead_ofs, sav, swapit);
  ztail_ofs = readbin(ztail_ofs, sav, swapit);
  ztail_len = readbin(ztail_len, sav, swapit);


  sav.seekg(0, std::ios_base::end);
  int64_t const filesize = static_cast<int64_t>(sav.tellg());

  if (ztail_ofs > static_cast<uint64_t>(filesize))
    Rcpp::stop("Invalid zlib trailer offset.");

  sav.seekg(static_cast<std::streamoff>(ztail_ofs), std::ios_base::beg);

  // read ztrailer
  bias = readbin(bias, sav, swapit);
  zero = readbin(zero, sav, swapit);
  block_size = readbin(block_size, sav, swapit);
  n_blocks = readbin(n_blocks, sav, swapit);

  // each block needs 24 bytes in the trailer
  if (block_size <= 0 || n_blocks < 0 ||
      n_blocks > (filesize - static_cast<int64_t>(sav.tellg())) / 24)
    Rcpp::stop("Invalid zlib block header.");

  std::vector<int64_t> u_ofs(n_blocks), c_ofs(n_blocks);
  std::vector<int32_t> u_size(n_blocks), c_size(n_blocks);


  for (int32_t i = 0; i < n_blocks; ++i) {
    // read uncompr and compr ofset and size
    u_ofs[i]   = readbin(uncompr_ofs, sav, swapit);
    c_ofs[i]     = readbin(compr_ofs, sav, swapit);
    u_size[i]  = readbin(uncompr_size, sav, swapit);
    c_size[i]    = readbin(compr_size, sav, swapit);

    if (c_ofs[i] < 0 || c_size[i] < 0 || u_size[i] < 0 ||
        u_size[i] > block_size || c_ofs[i] > filesize ||
        c_size[i] > filesize - c_ofs[i])
      Rcpp::stop("Invalid zlib block %d.", i);

    if(debug) {
      Rcpp::Rcout << "uofs " << u_ofs[i] << std::endl;
      Rcpp::Rcout << "cofs " << c_ofs[i] << std::endl;
      Rcpp::Rcout << "usize " << u_size[i] << std::endl;
      Rcpp::Rcout << "csize " << c_size[i] << std::endl;
    }
  }

  if(debug) {
    Rcpp::Rcout << "zhead_ofs " << zhead_ofs <<
      "\nztail_ofs " << ztail_ofs <<
        "\nztail_len " << ztail_len <<
          "\nbias " << bias <<
            "\nzero " << zero <<
              "\nblock_size " << block_size <<
                "\nn_blocks " << n_blocks <<
                  std::endl;
  }


  // write to temporary file in the temporary directory of the R session
  Rcpp::Function tempfile("tempfile");
  const std::string tempstr = Rcpp::as<std::string>(
    tempfile("readspss_unc_", Rcpp::Named("fileext", ".tmp")));

  std::fstream outfile (tempstr, std::ios::out | std::ios::binary);
  if (outfile) {

    // the temporary file is removed on errors
    try {

    for (int32_t i = 0; i < n_blocks; ++i) {
      // seek to compr ofset
      sav.seekg(c_ofs[i], std::ios_base::beg);

      // Bytef is unsigned char *
      std::vector<unsigned char>   compr_block(c_size[i], 0);
      std::vector<unsigned char> uncompr_block(u_size[i], 0);

      // read the complete compr data part
      if (c_size[i] > 0 && !sav.read((char*)compr_block.data(), c_size[i]))
        Rcpp::stop("zlib block could not be read.");

      int32_t status = 0;
      uLong uncompr_block_len = u_size[i];
      uLong compr_block_len = c_size[i];

      // uncompress should be 0
      status = uncompress(uncompr_block.data(), &uncompr_block_len,
                          compr_block.data(), compr_block_len);

      if (status != 0) Rcpp::stop("uncompress failed.");

      if (uncompr_block_len > 0)
        outfile.write((char *)(uncompr_block.data()),
                      static_cast<std::streamsize>(uncompr_block_len));
    }

    } catch (...) {
      outfile.close();
      std::remove(tempstr.c_str());
      throw;
    }

    if (debug) Rcpp::Rcout << tempstr.c_str() << std::endl;
    outfile.close();
  } else {
    Rcpp::stop("outfile could not be opend");
  }

  return tempstr;
}

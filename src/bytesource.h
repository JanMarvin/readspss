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

#ifndef READSPSS_BYTESOURCE_H
#define READSPSS_BYTESOURCE_H

#include <Rcpp.h>
#include <zlib.h>

#include <algorithm>
#include <istream>
#include <stdint.h>
#include <string.h>
#include <vector>

// a block of a zsav file
struct ZBlock {
  int64_t c_ofs;
  int32_t c_size;
  int32_t u_size;
};

/* The data section of a file, read in large pieces. Either the rest of an open
 * file or the blocks of a zsav file, which are inflated one after another.
 */
class ByteSource {

public:

  // the rest of the stream
  explicit ByteSource(std::istream& in) : in_(in), zlib_(false) {
    start_ = in.tellg();
    in.seekg(0, std::ios_base::end);
    total_ = static_cast<int64_t>(in.tellg() - start_);
    in.seekg(start_);
    file_left_ = total_;
  }

  ByteSource(std::istream& in, std::vector<ZBlock> const& blocks)
    : in_(in), zlib_(true), blocks_(blocks) {
    total_ = 0;
    for (size_t i = 0; i < blocks_.size(); ++i)
      total_ += blocks_[i].u_size;
  }

  // number of bytes in the data section
  int64_t total() const { return total_; }

  // at least n bytes are available at data(), false at the end of the data
  bool ensure(size_t n) {
    while (end_ - pos_ < n) {
      if (!refill())
        return false;
    }
    return true;
  }

  const uint8_t* data() const { return buf_.data() + pos_; }
  void skip(size_t n) { pos_ += n; }

  // back to the start of the data
  void rewind() {
    pos_ = end_ = 0;
    if (zlib_) {
      next_block_ = 0;
    } else {
      in_.clear();
      in_.seekg(start_);
      file_left_ = total_;
    }
  }

private:

  bool refill() {

    Rcpp::checkUserInterrupt();

    if (pos_ > 0) {
      if (end_ > pos_)
        memmove(buf_.data(), buf_.data() + pos_, end_ - pos_);
      end_ -= pos_;
      pos_ = 0;
    }

    if (!zlib_) {

      if (file_left_ <= 0)
        return false;

      size_t const want = static_cast<size_t>(
        std::min<int64_t>(file_left_, kBlock));

      if (buf_.size() < end_ + want)
        buf_.resize(end_ + want);

      in_.read(reinterpret_cast<char*>(buf_.data() + end_),
               static_cast<std::streamsize>(want));
      std::streamsize const got = in_.gcount();

      if (got <= 0) {
        file_left_ = 0;
        return false;
      }

      end_ += static_cast<size_t>(got);
      file_left_ -= got;
      return true;
    }

    if (next_block_ >= blocks_.size())
      return false;

    ZBlock const& b = blocks_[next_block_++];

    cbuf_.resize(static_cast<size_t>(b.c_size));
    in_.clear();
    in_.seekg(static_cast<std::streamoff>(b.c_ofs), std::ios_base::beg);
    // #nocov start
    if (b.c_size > 0 &&
        !in_.read(reinterpret_cast<char*>(cbuf_.data()), b.c_size))
      Rcpp::stop("zlib block could not be read.");
    // #nocov end

    if (buf_.size() < end_ + static_cast<size_t>(b.u_size))
      buf_.resize(end_ + static_cast<size_t>(b.u_size));

    uLongf len = static_cast<uLongf>(b.u_size);
    int const status = uncompress(buf_.data() + end_, &len, cbuf_.data(),
                                  static_cast<uLong>(b.c_size));

    if (status != Z_OK)
      Rcpp::stop("uncompress failed.");

    end_ += static_cast<size_t>(len);
    return true;
  }

  // a multiple of 8
  enum : int64_t { kBlock = 1 << 20 };

  std::istream& in_;
  bool zlib_;
  std::vector<ZBlock> blocks_;
  size_t next_block_ = 0;
  std::streampos start_ = 0;
  int64_t total_ = 0;
  int64_t file_left_ = 0;
  std::vector<uint8_t> buf_, cbuf_;
  size_t pos_ = 0, end_ = 0;
};

#endif

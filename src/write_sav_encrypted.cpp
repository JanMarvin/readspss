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

#include <Rcpp.h>
#include <stdint.h>
#include <string>
#include <vector>
#include <fstream>
#include <memory>

#include <openssl/evp.h>

#include "spss_aes_key.h"

//' Write an encrypted SPSS file
//'
//' @param plainPath path of the unencrypted file to wrap and encrypt
//' @param filePath path the encrypted file is written to
//' @param pass the password the file is encrypted with
//' @import Rcpp
//' @keywords internal
//' @noRd
// [[Rcpp::export]]
void writeencrypted(const char * plainPath, const char * filePath,
                    std::string pass) {

  std::fstream plain (plainPath, std::ios::in | std::ios::binary);
  // #nocov start
  if (!plain.is_open())
    Rcpp::stop("Could not open the temporary file %s.", plainPath);
  // #nocov end

  std::vector<uint8_t> data(
    (std::istreambuf_iterator<char>(plain)), std::istreambuf_iterator<char>());
  plain.close();

  // pad with PKCS#7: 1 to 16 bytes, each holding the number of bytes added
  size_t const pad = 16 - (data.size() % 16);
  data.resize(data.size() + pad, static_cast<uint8_t>(pad));

  uint8_t key[32];
  derive_key(pass.c_str(), key);

  std::unique_ptr<EVP_CIPHER_CTX, decltype(&EVP_CIPHER_CTX_free)>
    aes (EVP_CIPHER_CTX_new (), &EVP_CIPHER_CTX_free);
  // #nocov start
  if (aes == nullptr)
    Rcpp::stop("could not create the cipher context");
  // #nocov end

  int32_t retval = EVP_EncryptInit_ex (
    aes.get (), EVP_aes_256_ecb (), nullptr, key, nullptr);
  // #nocov start
  if (retval != 1)
    Rcpp::stop("could not initialize the cipher context");
  // #nocov end
  EVP_CIPHER_CTX_set_padding (aes.get (), 0);

  std::fstream sav (filePath, std::ios::out | std::ios::binary);
  // #nocov start
  if (!sav.is_open())
    Rcpp::stop("Could not open %s for writing.", filePath);
  // #nocov end

  // the 36 byte common wrapper header, file type "SAV"
  uint8_t const header[36] = {
    0x1c, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
    'E', 'N', 'C', 'R', 'Y', 'P', 'T', 'E', 'D', 'S', 'A', 'V',
    0x15, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
    0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
  };
  sav.write(reinterpret_cast<const char*>(header), sizeof(header));

  for (size_t off = 0; off < data.size(); off += 16) {
    uint8_t outblock[16];
    int32_t outlen = 0;
    // #nocov start
    if (EVP_EncryptUpdate (aes.get (), outblock, &outlen,
                          data.data() + off, 16) != 1 || outlen != 16)
      Rcpp::stop("encryption failed");
    // #nocov end
    sav.write(reinterpret_cast<const char*>(outblock), 16);
  }
}

/*
 * Copyright (C) 2018-2026 Jan Marvin Garbuszus
 * Copyright (c) 2013 Ben Pfaff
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
#include <fstream>
#include <streambuf>

#include <memory>

#include <openssl/evp.h>


#include "spss.h"
#include "read_sav_encrypted.h"
#include "spss_password_decode.h"
#include "readsav.h"


int32_t encryptfile (const char * filePath, std::string const &outpath,
                     std::string pass)
{
  uint8_t inblock[36];
  char pw[11];
  int32_t outlen = 0;

  std::unique_ptr<EVP_CIPHER_CTX, decltype(&EVP_CIPHER_CTX_free)>
    aes (EVP_CIPHER_CTX_new (), &EVP_CIPHER_CTX_free);
  // #nocov start
  if (aes == nullptr)
    Rcpp::stop("could not create the cipher context");
  // #nocov end

  char *argv = (char *)pass.c_str();

  // currently unused do not know if swapping is required
  // bool swapit = false;


  std::fstream sav(filePath, std::ios::in | std::ios::binary);
  if (sav) {

    std::string fileheader(36, '\0');
    fileheader = readstring(fileheader, sav);

    if (fileheader.find("ENCRYPTEDSAV") == std::string::npos) {
      Rcpp::stop("The file header indicates that it is not an SPSS sav file.");
    }

    /* Read first ciphertext block and use it to verify the password.  Try the
     password as plaintext first, then try decoding it. */

    sav.read((char*)inblock, 16);

    if (!init (argv, inblock, aes.get ())
          && !(decode_password (argv, pw) && init (pw, inblock, aes.get ())))
    {
      Rprintf ("wrong password, sorry\n");
      return (1);
    } else {
      // rewind so that a full sav file is returned
      sav.seekg(36, std::ios_base::beg);
    }

    // the decrypted file is written to a file in the session temp directory
    std::fstream outfile (outpath, std::ios::out | std::ios::binary);
    // #nocov start
    if (!outfile.is_open())
      Rcpp::stop("Could not open the temporary file %s.", outpath);
    // #nocov end

    /* Decrypt entire input. */
    while (sav.read ((char*)inblock, 16))
    {
      uint8_t outblock[16];

      // #nocov start
      if (EVP_DecryptUpdate (aes.get (), outblock, &outlen, inblock, 16) != 1 ||
          outlen != 16)
        Rcpp::stop("decryption failed");
      // #nocov end
      outfile.write((char *)(&outblock[0]), 16);
    }
    outfile.close();

    return 0;

  } else {
    return -1;
  }

}


//' Read encrypted SPSS file
//'
//' @param filePath The full systempath to the dta file you want to import.
//' @param debug print debug information
//' @param encStr encoding string
//' @param ownEnc encoding provided by localeToCharset
//' @param pass passkey required for encoding
//' @param selrows sorted zero based rows to read, all if empty
//' @param selfields zero based variables to read, all if empty
//' @param tempPath path of the file the decrypted data is written to
//' @import Rcpp
//' @keywords internal
//' @noRd
// [[Rcpp::export]]
Rcpp::List readencrypted(const char * filePath, const bool debug,
                         std::string encStr,
                         std::string const ownEnc,
                         std::string const pass,
                         Rcpp::NumericVector selrows,
                         Rcpp::IntegerVector selfields,
                         std::string const tempPath) {

  std::string const outPath = tempPath;
  Rcpp::List df;

  // encrypt the sav-file
  if (encryptfile(filePath, outPath, pass) == 0) {
    df = readsav(outPath.c_str(), debug, encStr, ownEnc, selrows, selfields);

    // remove encrypted sav-file
    std::remove(outPath.c_str());
  } else {
    Rcpp::stop("stopping");
  }

  return df;
}

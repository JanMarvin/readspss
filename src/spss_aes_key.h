/*
 * Copyright (c) 2013 Ben Pfaff.
 *
 * Permission is hereby granted, free of charge, to any person obtaining a copy
 * of this software and associated documentation files (the "Software"), to
 * deal in the Software without restriction, including without limitation the
 * rights to use, copy, modify, merge, publish, distribute, sublicense, and/or
 * sell copies of the Software, and to permit persons to whom the Software is
 * furnished to do so, subject to the following conditions:
 *
 * The above copyright notice and this permission notice shall be included in
 * all copies or substantial portions of the Software.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
 * AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS
 * IN THE SOFTWARE.
 */

#include <stdint.h>
#include <string.h>

#include <memory>

#include <openssl/evp.h>

#define Rf_assert(cond) if (!(cond)) Rcpp::stop(#cond);

/* Derives the 32 byte AES-256 key from PASSWORD, as described in the
 portable file wrapper format. */
static void
derive_key(const char *password, uint8_t key[32])
{
  /* NIST SP 800-108 fixed data. */
  static const uint8_t fixed[] = {
    /* i */
    0x00, 0x00, 0x00, 0x01,

    /* label */
    0x35, 0x27, 0x13, 0xcc, 0x53, 0xa7, 0x78, 0x89,
    0x87, 0x53, 0x22, 0x11, 0xd6, 0x5b, 0x31, 0x58,
    0xdc, 0xfe, 0x2e, 0x7e, 0x94, 0xda, 0x2f, 0x00,
    0xcc, 0x15, 0x71, 0x80, 0x0a, 0x6c, 0x63, 0x53,

    /* delimiter */
    0x00,

    /* context */
    0x38, 0xc3, 0x38, 0xac, 0x22, 0xf3, 0x63, 0x62,
    0x0e, 0xce, 0x85, 0x3f, 0xb8, 0x07, 0x4c, 0x4e,
    0x2b, 0x77, 0xc7, 0x21, 0xf5, 0x1a, 0x80, 0x1d,
    0x67, 0xfb, 0xe1, 0xe1, 0x83, 0x07, 0xd8, 0x0d,

    /* L */
    0x00, 0x00, 0x01, 0x00,
  };

  static_assert(sizeof fixed % 16 != 0,
                "the CMAC code below expects an incomplete last block");

  char padded_password[32];
  size_t password_len;
  uint8_t cmac[16];
  uint8_t block[16];
  uint8_t sub[16];
  int32_t outlen = 0;
  int32_t retval;

  /* Truncate password to at most 10 bytes. */
  password_len = strlen (password);
  if (password_len > 10)
    password_len = 10;

  /* padded_password = password padded with zeros to 32 bytes. */
  memset (padded_password, 0, sizeof padded_password);
  memcpy (padded_password, password, password_len);

  /* cmac = CMAC(padded_password, fixed) with AES-256 (NIST SP 800-38B). The
   CMAC functions of OpenSSL are deprecated and EVP_MAC requires OpenSSL 3, so
   it is computed from AES-256 in ECB mode. */
  std::unique_ptr<EVP_CIPHER_CTX, decltype(&EVP_CIPHER_CTX_free)>
    cctx (EVP_CIPHER_CTX_new (), &EVP_CIPHER_CTX_free);
  Rf_assert (cctx != nullptr);

  retval = EVP_EncryptInit_ex (cctx.get (), EVP_aes_256_ecb (), nullptr,
                               reinterpret_cast<const uint8_t *>(padded_password),
                               nullptr);
  Rf_assert (retval == 1);
  EVP_CIPHER_CTX_set_padding (cctx.get (), 0);

  /* Subkeys: sub = AES(0), doubled in GF(2^128) twice. The first doubling is
   the subkey for a complete last block, the second one for an incomplete
   last block. Only the latter is needed. */
  memset (block, 0, sizeof block);
  retval = EVP_EncryptUpdate (cctx.get (), sub, &outlen, block, 16);
  Rf_assert (retval == 1);
  Rf_assert (outlen == 16);

  for (int32_t d = 0; d < 2; ++d) {
    uint8_t const msb = static_cast<uint8_t>(sub[0] >> 7);
    for (int32_t i = 0; i < 15; ++i)
      sub[i] = static_cast<uint8_t>((sub[i] << 1) | (sub[i + 1] >> 7));
    sub[15] = static_cast<uint8_t>(sub[15] << 1);
    if (msb)
      sub[15] = static_cast<uint8_t>(sub[15] ^ 0x87);
  }

  /* All complete blocks of fixed are chained. */
  uint8_t chain[16];
  memset (chain, 0, sizeof chain);

  size_t const nblocks = sizeof fixed / 16;
  for (size_t b = 0; b < nblocks; ++b) {
    for (size_t i = 0; i < 16; ++i)
      block[i] = static_cast<uint8_t>(chain[i] ^ fixed[b * 16 + i]);

    retval = EVP_EncryptUpdate (cctx.get (), chain, &outlen, block, 16);
    Rf_assert (retval == 1);
    Rf_assert (outlen == 16);
  }

  /* The incomplete last block is padded with 0x80 and zeros. */
  size_t const rest = sizeof fixed - nblocks * 16;
  memset (block, 0, sizeof block);
  memcpy (block, fixed + nblocks * 16, rest);
  block[rest] = 0x80;

  for (size_t i = 0; i < 16; ++i)
    block[i] = static_cast<uint8_t>(block[i] ^ chain[i] ^ sub[i]);

  retval = EVP_EncryptUpdate (cctx.get (), cmac, &outlen, block, 16);
  Rf_assert (retval == 1);
  Rf_assert (outlen == 16);

  /* The key is the cmac repeated twice. */
  memcpy(key, cmac, 16);
  memcpy(key + 16, cmac, 16);
}

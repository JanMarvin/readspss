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

#include <openssl/evp.h>

#include "spss_aes_key.h"

/* Initializes AES from PASSWORD.  Returns true if CIPHERTEXT is the first
 ciphertext block in an encrypted .sav file for PASSWORD, false if PASSWORD
 is wrong. */
static bool
init(const char *password, const uint8_t ciphertext[16], EVP_CIPHER_CTX *aes)
{
  uint8_t plaintext[16];
  uint8_t key[32];
  int32_t outlen = 0;
  int32_t retval;

  derive_key(password, key);

  /* Use key to initialize AES. */
  retval = EVP_DecryptInit_ex (aes, EVP_aes_256_ecb (), nullptr, key, nullptr);
  Rf_assert (retval == 1);
  EVP_CIPHER_CTX_set_padding (aes, 0);

  /* Check for magic number "$FL" always present in SPSS .sav file. */
  retval = EVP_DecryptUpdate (aes, plaintext, &outlen, ciphertext, 16);
  Rf_assert (retval == 1);
  Rf_assert (outlen == 16);
  return !memcmp (plaintext, "$FL", 3);
}

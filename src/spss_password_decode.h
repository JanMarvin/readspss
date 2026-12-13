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

/* Password decoding. */

#define b(x) (1 << (x))

static const uint16_t m0[4][2] = {
  { b(2),                         b(2) | b(3) | b(6) | b(7) },
  { b(3),                         b(0) | b(1) | b(4) | b(5) },
  { b(4) | b(7),                  b(8) | b(9) | b(12) | b(14) },
  { b(5) | b(6),                  b(10) | b(11) | b(14) | b(15) },
};

static const uint16_t m1[4][2] = {
  { b(0) | b(3) | b(12) | b(15),  b(0) | b(1) | b(4) | b(5) },
  { b(1) | b(2) | b(13) | b(14),  b(2) | b(3) | b(6) | b(7) },
  { b(4) | b(7) | b(8) | b(11),   b(8) | b(9) | b(12) | b(13) },
  { b(5) | b(6) | b(9) | b(10),   b(10) | b(11) | b(14) | b(15) },
};

static const uint16_t m2[4][2] = {
  { b(2),                         b(1) | b(3) | b(9) | b(11) },
  { b(3),                         b(0) | b(2) | b(8) | b(10) },
  { b(4) | b(7),                  b(4) | b(6) | b(12) | b(14) },
  { b(5) | b(6),                  b(5) | b(7) | b(13) | b(15) },
};

static const uint16_t m3[4][2] = {
  { b(0) | b(3) | b(12) | b(15),  b(0) | b(2) | b(8) | b(10) },
  { b(1) | b(2) | b(13) | b(14),  b(1) | b(3) | b(9) | b(11) },
  { b(4) | b(7) | b(8) | b(11),   b(4) | b(6) | b(12) | b(14) },
  { b(5) | b(6) | b(9) | b(10),   b(5) | b(7) | b(13) | b(15) },
};

static int32_t
  decode_nibble (const uint16_t table[4][2], int32_t nibble)
  {
    int32_t i;

    for (i = 0; i < 4; i++) {
      if (table[i][0] & (1 << nibble))
        return table[i][1];
    }

      return 0;
  }

/* Returns true if X has exactly one 1-bit, false otherwise. */
static bool
  is_pow2 (int32_t x)
  {
    return x && (x & (x - 1)) == 0;
  }

/* If X has exactly one 1-bit, returns its index, where bit 0 is the LSB.
 Otherwise, returns 0. */
static int32_t
  find_1bit (uint16_t x)
  {
    int32_t i;

    if (!is_pow2 (x))
      return -1;

    for (i = 0; i < 16; i++)
      if (x & (1u << i))
        return i;

    // hopefully never reachead. was abort(), but
    // check() does not like that
    return 0;
  }

/* Attempts to decode a pair of encoded password characters A and B into a
 single byte of the plaintext password.  Returns 0 if A and B are not a valid
 encoded password pair, otherwise a byte of the plaintext password. */
static int32_t
  decode_password_2bytes (uint8_t a, uint8_t b)
  {
    uint16_t const hi = static_cast<uint16_t>(decode_nibble (m0, a >> 4) &
                                              decode_nibble (m2, b >> 4));
    uint16_t const lo = static_cast<uint16_t>(decode_nibble (m1, a & 15) &
                                              decode_nibble (m3, b & 15));
    int32_t x = find_1bit (hi);
    int32_t y = find_1bit (lo);
    return x < 0 || y < 0 ? 0 : (x << 4) | y;
  }

/* Decodes an SPSS so-called "encrypted" password INPUT into OUTPUT.

 An encoded password is always an even number of bytes long and no longer
 than 20 bytes.  A decoded password is never longer than 10 bytes plus a null
 terminator.

 Returns true if successful, otherwise false. */
static bool
  decode_password (const char *input, char output[11])
  {
    size_t len;

    len = strlen (input);
    if (len > 20 || len % 2)
      return false;

    for (; *input; input += 2)
    {
      int32_t c = decode_password_2bytes (static_cast<uint8_t>(input[0]),
                                             static_cast<uint8_t>(input[1]));
      if (!c)
        return false;
      *output++ = static_cast<char>(c);
    }
    *output = '\0';

    return true;
  }

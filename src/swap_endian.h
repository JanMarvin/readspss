#ifndef SWAP_ENDIAN
#define SWAP_ENDIAN

#include <stdint.h>
#include <string.h>

#define GCC_VERSION (__GNUC__ * 10000 \
+ __GNUC_MINOR__ * 100                \
+ __GNUC_PATCHLEVEL__)

/* Test for GCC < 4.8.0 */
#if GCC_VERSION < 40800 & !__clang__
static inline unsigned short __builtin_bswap16(unsigned short a)
{
  return (a<<8)|(a>>8);
}
#endif

/* Only the exact fixed width types are swapped. All other types are returned
 as they are. */
template <typename T>
T swap_endian(T t) {
  return t;
}

inline int16_t swap_endian(int16_t t) {
  return static_cast<int16_t>(__builtin_bswap16(static_cast<uint16_t>(t)));
}

inline uint16_t swap_endian(uint16_t t) {
  return __builtin_bswap16(t);
}

inline int32_t swap_endian(int32_t t) {
  return static_cast<int32_t>(__builtin_bswap32(static_cast<uint32_t>(t)));
}

inline uint32_t swap_endian(uint32_t t) {
  return __builtin_bswap32(t);
}

inline int64_t swap_endian(int64_t t) {
  return static_cast<int64_t>(__builtin_bswap64(static_cast<uint64_t>(t)));
}

inline uint64_t swap_endian(uint64_t t) {
  return __builtin_bswap64(t);
}

inline float swap_endian(float t) {
  uint32_t i = 0;
  memcpy(&i, &t, sizeof i);
  i = __builtin_bswap32(i);
  memcpy(&t, &i, sizeof t);
  return t;
}

inline double swap_endian(double t) {
  uint64_t i = 0;
  memcpy(&i, &t, sizeof i);
  i = __builtin_bswap64(i);
  memcpy(&t, &i, sizeof t);
  return t;
}

#endif

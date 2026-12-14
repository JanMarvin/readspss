#ifndef SPSS_H
#define SPSS_H


#include <Rcpp.h>
#include <fstream>
#include <string>
#include <unordered_set>
#include "swap_endian.h"

// std::isspace is locale dependent for bytes outside the ASCII range, and on
// some platforms classifies a byte of a multibyte encoding as whitespace
// (e.g. 0xA0, the second byte of some CP932 characters). Only ASCII bytes
// are treated as whitespace here.
inline bool is_ascii_space(unsigned char ch) {
  return ch < 0x80 && std::isspace(ch) != 0;
}

inline void rtrim(std::string& s) {
  s.erase(std::find_if(s.rbegin(), s.rend(),
                       [](unsigned char ch) { return !is_ascii_space(ch); }).base(),
                       s.end());
}

inline void trim(std::string& s) {
    // Trim leading spaces
    s.erase(s.begin(), std::find_if(s.begin(), s.end(),
                                    [](unsigned char ch) { return !is_ascii_space(ch); }));
    // Trim trailing spaces
    rtrim(s);
}

inline std::vector<std::string> split(
    const std::string& input,
    const std::string& delimiters,
    bool compress = true
) {
  std::vector<std::string> result;
  std::string token;
  std::unordered_set<char> delims(delimiters.begin(), delimiters.end());

  for (char c : input) {
    if (delims.count(c)) {
      if (!token.empty() || !compress) {
        result.push_back(token);
        token.clear();
      }
      // if compress == true, skip consecutive delimiters
    } else {
      token += c;
    }
  }
  if (!token.empty() || !compress)
    result.push_back(token);

  if (result.empty())
    result.push_back("");

  return result;
}


template <typename T>
T readbin( T t , std::istream& sav, bool swapit)
{
  if (sav.peek() == EOF) {
    Rcpp::stop("Reached EOF");
  }

  if (!sav.read ((char*)&t, sizeof(t)))
    Rcpp::stop("readbin: a binary read error occurred");
  if (swapit==0)
    return(t);
  else
    return(swap_endian(t));
}


inline const std::string codepage(int32_t cp) {
  std::string res;

  switch(cp) {
  case 2:  // supposed to be ASCII, but files with 8 bit characters exist
  case 3:
    res = "CP1252";
    break;
  case 4:
    res = "CP932";
    break;
  case 437:
    res = "CP437";
    break;
  case 850:
    res = "CP850";
    break;
  case 852:
    res = "CP852";
    break;
  case 866:
    res = "CP866";
    break;
  case 932:
    res = "CP932";
    break;
  case 949:
    res = "CP949";
    break;
  case 950:
    res = "BIG5";
    break;
  case 874:
    res = "CP874";
    break;
  case 936:
    res = "CP936";
    break;
  case 1200:
    res = "UCS-2LE";
    break;
  case 1201:
    res = "UCS-2BE";
    break;
  case 1250:
    res = "CP1250";
    break;
  case 1251:
    res = "CP1251";
    break;
  case 1252:
    res = "CP1252";
    break;
  case 1253:
    res = "CP1253";
    break;
  case 1254:
    res = "CP1254";
    break;
  case 1255:
    res = "CP1255";
    break;
  case 1256:
    res = "CP1256";
    break;
  case 1257:
    res = "CP1257";
    break;
  case 1258:
    res = "CP1258";
    break;
  case 10000:
    res = "macroman";
    break;
  case 12000:
    res = "UCS-4LE";
    break;
  case 12001:
    res = "UCS-4BE";
    break;
  case 20127:
    res = "ASCII";
    break;
  case 20866:
    res = "koi8-r";
    break;
  case 21866:
    res = "koi8-u";
    break;
  case 28591:
    res = "latin1";
    break;
  case 28592:
    res = "latin2";
    break;
  case 28593:
    res = "latin3";
    break;
  case 28594:
    res = "latin4";
    break;
  case 28595:
    res = "ISO-8859-5";
    break;
  case 28596:
    res = "ISO-8859-6";
    break;
  case 28597:
    res = "ISO-8859-7";
    break;
  case 28598:
    res = "ISO-8859-8";
    break;
  case 28599:
    res = "ISO-8859-9";
    break;
  case 28605:
    res = "latin-9";
    break;
  case 50221:
    res = "ISO-2022-JP";
    break;
  case 51932:
    res = "euc-jp";
    break;
  case 51936:
    res = "GBK";
    break;
  case 51949:
    res = "EUC-KR";
    break;
  case 54936:
    res = "GB18030";
    break;
  case 65001:
    res = "UTF-8";
    break;
  }

  return(res);
}


template <typename T>
inline std::string readstring(std::string &mystring, T& sav)
{

  if (!sav.read(&mystring[0], static_cast<std::streamsize>(mystring.size())))
    Rcpp::stop("char: a binary read error occurred");

  return(mystring);
}


template <typename T>
inline std::string readstringsize(std::string &mystring, T& sav, int32_t size)
{

  // #nocov start
  if (size < 0 || static_cast<size_t>(size) > mystring.size())
    Rcpp::stop("char: invalid size %d", size);

  if (!sav.read(&mystring[0], size))
    Rcpp::stop("char: a binary read error occurred");
  // #nocov end

  return(mystring);
}

template <typename T>
inline std::string readtostring(T& sav)
{

  std::string res(1, '\0');
  res = readstring(res, sav);

  // run until EOF is reached. file does not end on "/" but "Z"
  while (sav.peek() != EOF)
  {

    std::string next(1, '\0');
    next = readstring(next, sav);

    if ( (res.compare("*") == 0) &&
         (((next.compare(".") == 0)) || (next.compare("1") == 0) ) ) {
      // missing (combine so we can check for "*.")
      res = res + next;

      break;

    } else if (next.compare("/") == 0) {
      // slash reached return w/o slash

      break;

    } else {
      // all good read another value
      res = res + next;
    }

  }

  return(res);
}


// Part of TDA. Program for Transition Data Analysis, written by Goetz Rohwer.
// Copyright (C) 1989,1991-97 Goetz Rohwer. GPL-2
inline int32_t getdigit(char *p, int32_t *err)
{
  *err = 0;
  int32_t z = 0;
  if (*p >= '0' && *p <= '9')
    z = (int32_t)(*p - '0');
  else if (*p >= 'A' && *p <= 'T')
    z = (int32_t)(10 + *p - 'A');
  else
    *err = 1;

  return(z);
}


// modified Part of TDA. Program for Transition Data Analysis, written by Goetz
// Rohwer.
// Copyright (C) 1989,1991-97 Goetz Rohwer. GPL-2
inline double dnum(std::string strng)
{
  double x = 0.0, mex = 0.0;            /* result and exponent */
  /* The mantissa is accumulated as an exact integer. A double holds
   integers exactly only to 2^53 = 9.0e15, and thirteen base-30 digits
   reach 30^13 = 1.6e19, so accumulating into a double lost the low
   bits before the rescale below could run. uint64_t covers 1.8e19,
   which is exactly the thirteen digits the k > 13 check allows. */
  uint64_t man = 0;
  int32_t err,  neg = 0, pnt = 0, ex  = 0, k = 0,  n = 0;
  char *p = &strng[0], *q;

  q = p;
  while (*p && *p == ' ') {
    p++;
  }

  if (*p == '*') {                /* check for internal missing value */
    p += 2;
    x = NA_REAL;
    return(x);
  }

  if (*p == '-') {
    neg = 1;
    p++;
  }
  while (*p && *p != '/') {

    if (*p == '.') {
      pnt = 1;
      n = k;
    }
    else if (*p == '+')
      ex = 1;
    else if (*p == '-')
      ex = -1;
    else {
      if (!ex) {
        man *= 30;
        man += (uint64_t) getdigit(p, &err);

        if (err) {
          Rcpp::stop("Invalid digit in the number \"%s\" in portable file.", q);
        }
        k++;
        if (k > 13)
          Rcpp::warning("Found a number with %d base-30 digits.", k);
      }
      else {
        mex *= 30.0;
        mex += (double) getdigit(p, &err);

        if (err) {
          Rcpp::stop("Invalid digit in the exponent of the number \"%s\" in "
                     "portable file.", q);
        }
      }
    }
    p++;
  }

  /* one conversion, then one division: three roundings in total rather
   than one per digit */
  x = (double) man;

  if (neg)
    x = -x;

  if (pnt) {
    k -= n;
    x /= pow(30.0, (double) k);
  }
  if (ex == 1)
    x *= pow(30.0, mex);
  else if (ex == -1)
    x /= pow(30.0, mex);

  return(x);
}


/*--------------------------------------------------------------------------*/
/*  pnum1(fd,n)     print integer n to fd (base 30). Update SPSSPtr.        */

static char DIG30[] = {'0','1','2','3','4','5','6','7','8','9',
                       'A','B','C','D','E','F','G','H','I','J',
                       'K','L','M','N','O','P','Q','R','S','T'};

inline std::string pnum1(int32_t n)
{
  int32_t m, r;
  char *p, buf[100];
  std::string val_s;

  p = buf;
  while (n >= 30) {
    m = (int32_t) (n / 30);
    r = n - 30 * m;
    snprintf(p++, 100, "%c",DIG30[r]);
    n = m;
  }
  val_s += DIG30[n];
  while (p > buf) {
    val_s += *--p;
  }

  return(val_s);
}

/*--------------------------------------------------------------------------*/
/*  pfnum(fd,x)     print floating point number x to fd (base 30).          */
/*                  Update SPSSPtr. Note: x >= 0.0                          */

inline std::string pfnum(double x)
{
  int32_t i;
  double b, c, d, e;
  double EPSI = std::numeric_limits<double>::epsilon();

  std::string val_s;

  if (x == 0)
    return ("0");

  if (x < 0) {
    val_s += "-";
    x = -x;
  }

  // integers are written as exact base 30 digits. Scaling them by a power of
  // 30 is inexact (99 / 30 is not 3.3), 99 would be read back as 98.999...
  if (x == floor(x) && x < 9007199254740992.0) {
    uint64_t n = static_cast<uint64_t>(x);
    std::string digits;
    while (n > 0) {
      digits.insert(digits.begin(), DIG30[n % 30]);
      n /= 30;
    }
    return val_s + digits;
  }

  e = floor(log(x) / log(30.0));
  b = x / pow(30.0, e);
  c = floor(b);
  // #nocov start
  if (c < 0.0 || c >= 30.0)
    Rcpp::stop("Invalid number in portable file.");
  // #nocov end

  val_s += DIG30[(int32_t)c];
  b -= c;
  if (b > EPSI) {
    val_s += ".";

    /* Rescale b each step instead of growing c to 30^12 and doing
     b -= d/c: with the growing form both b*c and the subtraction
     shed low bits, and the loop can break early on a b that is
     small only because of accumulated rounding. */
    for (i = 0; i < 12 ; ++i) {
      b *= 30.0;
      d = floor(b);
      val_s += DIG30[(int32_t)d];
      b -= d;
      if (b <= EPSI)
        break;
    }
  }
  i = (int32_t)e;
  if (i) {
    if (i < 0) {
      val_s += "-";
      i = -i;
    }
    else {
      val_s += "+";
    }
    val_s += pnum1(i);
  };

  return(val_s);
}

inline std::string linebreak(std::string& str)
{
  for (size_t i = 80; i < str.size(); i += 81)
    str.insert(i, "\n");

  return(str);
}

inline std::string writestr(std::string mystring) {

  std::string val;

  val += pnum1(static_cast<int32_t>(mystring.size()));
  val += "/";
  val += mystring;

  return(val);

}


template <typename T>
inline T Riconv(T &mystring, std::string &encStr) {

  std::string empty = "";

  if (encStr.compare(empty) != 0) {

    Rcpp::Environment base("package:base");
    Rcpp::Function iconv(base.get("iconv"));

    mystring = Rcpp::as<T>(
      iconv(mystring, Rcpp::Named("from", encStr), Rcpp::Named("to",""),
            Rcpp::Named("sub", "byte"))
    );
  }

  return(mystring);

}

// converts mystring (a std::string or a Rcpp::CharacterVector) from the
// session's encoding to encStr. A character that has no representation in
// encStr is replaced by the hex codes of its bytes in the source encoding,
// instead of silently dropping it or turning the whole string into NA.
// lossy is set to true if any such replacement happened; it is not reset,
// so the same flag can be reused across several calls to get one summary.
template <typename T>
inline T Riconv2(T const &mystring, std::string const &encStr, bool &lossy) {

  if (encStr.empty())
    return mystring;

  Rcpp::Environment base("package:base");
  Rcpp::Function iconv(base.get("iconv"));
  Rcpp::Function enc2utf8(base.get("enc2utf8"));

  // a genuinely missing string stays NA after conversion regardless of sub;
  // that is not a lossy replacement and must not be counted as one.
  Rcpp::CharacterVector const orig = Rcpp::wrap(mystring);

  Rcpp::CharacterVector const utf8 = enc2utf8(mystring);

  Rcpp::CharacterVector const exact = iconv(utf8, Rcpp::Named("from", "UTF-8"),
                                            Rcpp::Named("to", encStr),
                                            Rcpp::Named("sub", Rcpp::CharacterVector::create(NA_STRING)));

  for (R_xlen_t i = 0; !lossy && i < exact.size(); ++i)
    lossy = !Rcpp::CharacterVector::is_na(orig[i]) &&
      Rcpp::CharacterVector::is_na(exact[i]);

  return Rcpp::as<T>(
    iconv(utf8, Rcpp::Named("from", "UTF-8"), Rcpp::Named("to", encStr),
          Rcpp::Named("sub", "byte"))
  );

}


template <typename T>
inline void writebin(T t, std::fstream& sav, bool swapit)
{
  if (swapit==1){
    T t_s = swap_endian(t);
    sav.write((char*)&t_s, sizeof(t_s));
  } else {
    sav.write((char*)&t, sizeof(t));
  }
}


inline void writestr(std::string val_s, int32_t len, std::fstream& sav)
{

  std::stringstream val_stream;
  val_stream << std::left << std::setw(len) << std::setfill(' ') << val_s;
  std::string val_strl = val_stream.str();

  sav.write(val_strl.c_str(), static_cast<std::streamsize>(val_strl.length()));

}

inline std::string b30str (std::string &val_s) {
  return std::to_string(std::strtol(val_s.c_str(), NULL, 30));
}

inline int32_t b30int (std::string &val_s) {
  return static_cast<int32_t>(std::strtol(val_s.c_str(), NULL, 30));
}

#endif

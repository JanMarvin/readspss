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
#include <fstream>
#include <streambuf>
#include <locale>

#include "spss.h"

//' writes the binary SPSS file
//'
//' @param filePath The full systempath to the dta file you want to import.
//' @param dat the data frame
//' @param debug print the records while they are written
//' @import Rcpp
//' @keywords internal
//' @noRd
// [[Rcpp::export]]
void writepor(const char * filePath, Rcpp::DataFrame dat, const bool debug)
{

  int32_t k = static_cast<int32_t>(dat.size());
  int64_t n = dat.nrows();


  std::fstream por(filePath, std::ios::out | std::ios::binary);
  if (por.is_open())
  {

    Rcpp::CharacterVector nvarnames = Rcpp::as<Rcpp::CharacterVector>(dat.attr("nvarnames"));
    Rcpp::IntegerVector vartyp = Rcpp::as<Rcpp::IntegerVector>(dat.attr("vartyp"));
    Rcpp::IntegerVector vartypes = Rcpp::as<Rcpp::IntegerVector>(dat.attr("vartypes"));
    Rcpp::IntegerVector vtyp = Rcpp::as<Rcpp::IntegerVector>(dat.attr("vtyp"));
    std::string timestamp = Rcpp::as<std::string>(dat.attr("timestamp"));
    std::string datestamp = Rcpp::as<std::string>(dat.attr("datestamp"));
    std::string toEncoding = Rcpp::as<std::string>(dat.attr("toEncoding"));
    Rcpp::CharacterVector label = Rcpp::as<Rcpp::CharacterVector>(dat.attr("label"));

    Rcpp::IntegerVector haslabel = Rcpp::as<Rcpp::IntegerVector>(dat.attr("haslabel"));
    Rcpp::List labtabs = Rcpp::as<Rcpp::List>(dat.attr("labtab"));
    Rcpp::List missings = Rcpp::as<Rcpp::List>(dat.attr("missings"));

    bool lossy = false;

    int32_t nolabtab = 0;


    std::string file =
      "ASCII SPSS PORT FILE SCII SPSS PORT FILE"
      "ASCII SPSS PORT FILE SCII SPSS PORT FILE"
      "ASCII SPSS PORT FILE SCII SPSS PORT FILE"
      "ASCII SPSS PORT FILE SCII SPSS PORT FILE"
      "ASCII SPSS PORT FILE SCII SPSS PORT FILE"
      "0000000000000000000000000000000000000000"
      "0000000000000000000000000123456789ABCDEF"
      "GHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrst"
      "uvwxyz .<(+0&[]!$*);^-/|,%_>?`:#@'=\"000"
      "000~000000000000000000000{}\\00000000000"
      "0000000000000000000000000000000000000000"
      "000000000000000000SPSSPORT";


    file += "A"; // vers

    file += writestr(datestamp, 0);

    file += writestr(timestamp, 0);

    file += "1";

    file += writestr("readspss reads and writes por files", 0);

    file += "4"; // varrec
    file += pnum1(k);
    file += "/";

    file += "5"; // prec
    file += pnum1(11);
    file += "/";


    for (size_t i = 0; i < static_cast<size_t>(k); ++i) {

      int32_t vartypi = vtyp(i);
      int32_t isdate = vartyp(i);

      std::string nvarname = Rcpp::as<std::string>(nvarnames(i));

      if (debug) {
        if (vartypi == 0)
          Rcpp::Rcout << tfm::format("record 7 at %d: variable \"%s\", numeric\n",
                                     file.size(), nvarname);
        else
          Rcpp::Rcout << tfm::format("record 7 at %d: variable \"%s\", string "
                                     "of width %d\n", file.size(), nvarname,
                                     vartypi);
      }

      file += "7"; //var

      file += pnum1(vartypi);
      file += "/";

      file += writestr(Riconv2(nvarname, toEncoding, lossy), 0);

      int32_t pfmt1 = 0, wfmt1 = 0;
      int32_t pfmt2 = 8, wfmt2 = 8;
      int32_t pfmt3 = 0, wfmt3 = 0;

      if (vartypi == 0) {
        // F8.2 for numbers, DATE11 and DATETIME20 for dates
        pfmt1 = isdate == 0 ? 5 : isdate, wfmt1 = pfmt1;
        pfmt2 = isdate == 0 ? 8 : (isdate == 20 ? 11 : (isdate == 21 ? 8 : (isdate == 25 ? 12 : 20))), wfmt2 = pfmt2;
        pfmt3 = isdate == 0 ? 2 : 0, wfmt3 = pfmt3;
      } else {
        pfmt1 = 1, wfmt1 = 1;
        pfmt2 = vartypi, wfmt2 = vartypi;
        pfmt3 = 0, wfmt3 = 0;
      }


      // printfmt
      file += pnum1(pfmt1);
      file += "/";

      file += pnum1(pfmt2);
      file += "/";

      file += pnum1(pfmt3);
      file += "/";

      // writefmt
      file += pnum1(wfmt1);
      file += "/";

      file += pnum1(wfmt2);
      file += "/";

      file += pnum1(wfmt3);
      file += "/";

      if (!Rf_isNull(missings) &&
          missings.containsElementNamed(nvarname.c_str())) {

        if (debug)
          Rcpp::Rcout << tfm::format("record 8 at %d: missing value of "
                                     "variable \"%s\"\n", file.size(),
                                     nvarname);

        file += "8";

        if (vartypi == 0) {
          file += pfnum(Rcpp::as<double>(missings[nvarname]));
          file += "/";
        } else {
          std::string const missval = Rcpp::as<std::string>(missings[nvarname]);
          file += writestr(Riconv2(missval, toEncoding, lossy), 0);
        }

      }


      if (!Rf_isNull(label) && (Rf_length(label) == k )) {

        std::string lab = Rcpp::as<std::string>(label(i));

        if (debug)
          Rcpp::Rcout << tfm::format("record C at %d: label \"%s\"\n",
                                     file.size(), lab);

        file += "C"; //var

        file += writestr(Riconv2(lab, toEncoding, lossy), 0);
      }

    }

    // one value label record per factor
    while (!Rf_isNull(labtabs) && nolabtab < Rf_length(labtabs)) {

      const size_t recpos = file.size();

      file += "D";

      // labtabnam
      Rcpp::CharacterVector labtabnams = Rcpp::as<Rcpp::CharacterVector>(labtabs.attr("names"));
      Rcpp::NumericVector   labtab     =
        Rcpp::as<Rcpp::NumericVector>(labtabs[nolabtab]);
      Rcpp::CharacterVector labtn = Rcpp::as<Rcpp::CharacterVector>(labtab.attr("names"));

      const std::string nlabs = Rcpp::as<std::string>(labtabnams[nolabtab]);

      file += pnum1(1); // nolab
      file += "/";
      file += writestr(Riconv2(nlabs, toEncoding, lossy), 0); // labelsetnam

      file += pnum1(static_cast<int32_t>(labtab.size())); // labnums
      file += "/";

      if (debug)
        Rcpp::Rcout << tfm::format("record D at %d: value labels \"%s\", %d "
                                   "labels\n", recpos, nlabs, labtab.size());

      // numerics requires pnum1()
      for (size_t j = 0; j < static_cast<size_t>(labtab.size()); ++j) {

        file += pfnum(labtab(j));
        file += "/";
        std::string const labtext = Rcpp::as<std::string>(labtn(j));
        file += writestr(Riconv2(labtext, toEncoding, lossy), 0);

      }

      ++nolabtab;
    }

    if (debug)
      Rcpp::Rcout << tfm::format("record F at %d: data, %d cases of %d "
                                 "variables\n", file.size(), n, k);

    file += "F";

    // convert every column once instead of every cell
    std::vector<Rcpp::NumericVector> numcol(static_cast<size_t>(k));
    std::vector<Rcpp::CharacterVector> chrcol(static_cast<size_t>(k));

    for (int32_t j = 0; j < k; ++j) {
      if (vtyp[j] == 0) {
        numcol[static_cast<size_t>(j)] = Rcpp::as<Rcpp::NumericVector>(dat[j]);
      } else {
        Rcpp::CharacterVector const orig = Rcpp::as<Rcpp::CharacterVector>(dat[j]);
        chrcol[static_cast<size_t>(j)] = Riconv2(orig, toEncoding, lossy);
      }
    }

    for (int64_t i = 0; i < n; ++i) {

      Rcpp::checkUserInterrupt();

      for (int32_t j = 0; j < k; ++j) {

        int32_t const type = vtyp[j];

        switch(type)
        {

        case 0:
        {
          double val_d = numcol[static_cast<size_t>(j)][i];

          if ( (R_IsNA(val_d)) | R_IsNaN(val_d) | std::isinf(val_d) ) {
            file += "*.";
          } else {
            file += pfnum(val_d);
            file += "/";
          }

          break;
        }

          default:
          {

            SEXP const elt = chrcol[static_cast<size_t>(j)][i];

            std::string val_s = "";

            if (elt != NA_STRING)
              val_s = Rcpp::as<std::string>(elt);

            // values are padded to the width of the variable
            if (val_s.size() < static_cast<size_t>(type))
              val_s.append(static_cast<size_t>(type) - val_s.size(), ' ');

            file += writestr(val_s, 0);
            break;
          }
        }
      }
    }

    if (debug)
      Rcpp::Rcout << tfm::format("end of data at %d\n", file.size());

    // end with a "Z" even if the line is already
    // 80 chars long
    if ( file.size() % 80 == 0)
      file += "Z";

    while ( file.size() % 80 != 0)
      file += "Z";


    file = linebreak(file);
    file += "\n";

    // std::locale mylocale("");
    // por.imbue(mylocale);
    por << file;

    por.close();

    if (lossy)
      Rcpp::warning("Characters without a representation in %s were "
                    "replaced by hex codes of their original bytes.",
                    toEncoding.c_str());

  }
}

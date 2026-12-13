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
#include <fstream>
#include <streambuf>

#include "spss.h"

//' Reads the binary SPSS file
//'
//' @param filePath The full systempath to the dta file you want to import.
//' @param debug print debug information
//' @param encStr encoding string
//' @param override override bool
//' @import Rcpp
//' @keywords internal
//' @noRd
// [[Rcpp::export]]
Rcpp::List readpor(const char * filePath, const bool debug, std::string encStr,
             bool override)
{

  // not used for portable files yet, kept for the R interface
  (void)encStr;

  std::string input;
  std::string file;
  std::stringstream por;

  std::fstream por_file(filePath, std::ios::in | std::ios::binary);
  if (por_file.is_open()) {

    while (getline(por_file, input)) {
      // some EDCDIC file I found is shorter than 80 characters
      // and contains at least a single empty line. Not sure if
      // SPSS causes this or the file host

      // remove all newline characters \r and \n
      input.erase( std::remove(input.begin(), input.end(), '\r'), input.end() );
      input.erase( std::remove(input.begin(), input.end(), '\n'), input.end() );

      while ((input.size() > 1) && (input.size() < 80)) {
        input += " ";
      }
      file += input;
    }

  } else {
    Rcpp::stop ("No file was read.");
  }
  por_file.close();


  por << file;


  if (por) {


    Rcpp::List missings;
    Rcpp::List varrange;
    Rcpp::List labtab;
    Rcpp::List file_info;
    Rcpp::List loThruX;
    Rcpp::List xThruHi;
    Rcpp::List fmt;
    Rcpp::List doc;

    std::vector<int32_t> vartypes;

    std::vector<std::string> ftime;
    std::vector<std::string> fdate;
    std::vector<std::string> varnames;
    std::vector<std::string> varrangnams;
    std::vector<std::string> vn;
    std::vector<std::string> varlabels;
    std::vector<std::string> labelsetnams;
    std::vector<std::string> weightvars;


    std::string unkstr (static_cast<size_t>(1), '\0');


    Rcpp::NumericVector fmt_print_write(6);

    int32_t nvarnames = 0, nlabelsetnams = 0;

    // 10 x "ASCII SPSS PORT FILE" in different encodings or all in the same
    // EBCDIC, 7-bit ASCII, CDC 6-bit ASCII, 6-bit ASCII, Honeywell 6-bit
    // ASCII

    std::string spss (static_cast<size_t>(200), '\0');
    spss = readstring(spss, por);

    if (!override) {
        if (spss.find("ASCII SPSS PORT FILE") == std::string::npos &&
            spss.find("EBCDIC SPSS PORT FILE") == std::string::npos) {
            Rcpp::stop("The file header indicates that it is not an SPSS por file. "
                       "Use 'override = TRUE' to ignore this check.");
        }
    }

    // Controll characters
    por.seekg(61, std::ios::cur);

    // Reserved
    por.seekg(3, std::ios::cur);

    // Digits 0 - 9
    std::string digits (static_cast<size_t>(10), '\0');
    digits = readstring(digits, por);

    // #nocov start
    if (debug)
      Rcpp::Rcout << "digits: " << digits << std::endl;
    // #nocov end

    // Capitals
    std::string capitals (static_cast<size_t>(26), '\0');
    capitals = readstring(capitals, por);

    // #nocov start
    if (debug)
      Rcpp::Rcout << "capitals: " << capitals << std::endl;
    // #nocov end

    // lowercase
    std::string lower (static_cast<size_t>(26), '\0');
    lower = readstring(lower, por);

    // #nocov start
    if (debug)
      Rcpp::Rcout << "lower: " << lower << std::endl;
    // #nocov end

    // random
    std::string random (static_cast<size_t>(61), '\0');
    random = readstring(random, por);

    // #nocov start
    if (debug)
      Rcpp::Rcout << "random: " << random << std::endl;
    // #nocov end

    // Reserved
    std::string reserved (static_cast<size_t>(69), '\0');
    reserved = readstring(reserved, por);

    // tag
    std::string tag (static_cast<size_t>(8), '\0');
    tag = readstring(tag, por);

    // #nocov start
    if (debug)
      Rcpp::Rcout << "tag: " << tag << std::endl;
    // #nocov end

    // #nocov start
    if (debug)
      Rcpp::Rcout << "Pos: " << por.tellg() << std::endl;
    // #nocov end

    // end of header -----------------------------------------------------------


    // version and date record
    std::string vers (static_cast<size_t>(1), '\0');
    vers = readstring(vers, por);

    // filedate is yyyymmdd should be 8
    std::string filedatelen = std::string(1, '\0');
    filedatelen = readtostring(por);

    std::string slash = std::string(1, '\0');

    if (std::stoi(filedatelen) < 0 || static_cast<size_t>(std::stoi(filedatelen)) > file.size())
      Rcpp::stop("Invalid string length in portable file.");

    std::string filedate (static_cast<size_t>(std::stoi(filedatelen)), '\0');
    filedate = readstring(filedate, por);
    fdate.push_back(filedate);

    // filetime is hhmmss should be 6
    std::string filetimelen = std::string(1, '\0');
    filetimelen = readtostring(por);

    if (std::stoi(filetimelen) < 0 || static_cast<size_t>(std::stoi(filetimelen)) > file.size())
      Rcpp::stop("Invalid string length in portable file.");

    std::string filetime (static_cast<size_t>(std::stoi(filetimelen)), '\0');
    filetime = readstring(filetime, por);
    ftime.push_back(filetime);


    // #nocov start
    if (debug)
      Rcpp::Rcout << vers << " " << filedate << " " << filetime << std::endl;
    // #nocov end


    std::string varrec (static_cast<size_t>(1), '\0');

    // 1 : identification record
    varrec = readstring(varrec, por);

    // can be base-30 digit
    std::string prodlen;
    prodlen = readtostring(por);

    // strtoi as in R
    if (b30int(prodlen) < 0 || static_cast<size_t>(b30int(prodlen)) > file.size())
      Rcpp::stop("Invalid string length in portable file.");
    std::string prod ( static_cast<size_t>(b30int(prodlen)), '\0');
    prod = readstring(prod, por);

    file_info.push_back(prod);


    // #nocov start
    if (debug)
      Rcpp::Rcout << prod << std::endl;
    // #nocov end

    // optional
    // 2 or 3 : author and extra record
    varrec = readstring(varrec, por);

    // optional
    // 2 : author
    if (varrec.compare("2") == 0) {

      // can be base-30 digit if 0 then read until next digit
      std::string authorlen;
      authorlen = readtostring(por);

      // author name
      if (b30int(authorlen) < 0 || static_cast<size_t>(b30int(authorlen)) > file.size())
        Rcpp::stop("Invalid string length in portable file.");
      std::string author ( static_cast<size_t>(b30int(authorlen)), '\0');
      author = readstring(author, por);

      file_info.push_back(author);

      // #nocov start
      if (debug)
        Rcpp::Rcout << author << std::endl;
      // #nocov end

      varrec = readstring(varrec, por);
    }

    // 3 : extra record
    if (varrec.compare("3") == 0) {

      // can be base-30 digit if 0 then read until next digit
      std::string extralen;
      extralen = readtostring(por);

      // extra information
      if (b30int(extralen) < 0 || static_cast<size_t>(b30int(extralen)) > file.size())
        Rcpp::stop("Invalid string length in portable file.");
      std::string extra ( static_cast<size_t>(b30int(extralen)), '\0');
      extra = readstring(extra, por);

      file_info.push_back(extra);

      // #nocov start
      if (debug)
        Rcpp::Rcout << extra << std::endl;
      // #nocov end

      varrec = readstring(varrec, por);
    }

    int32_t vars = 0;

    while (1) {
      Rcpp::checkUserInterrupt();


      // 4 : variables record
      if (varrec.compare("4") == 0) {

        // number of vars
        std::string varsize;
        varsize = readtostring(por);

        vars = b30int(varsize);

        // #nocov start
        if (debug)
          Rprintf("varsize: %d\n", vars);
        // #nocov end

        varrec = readstring(varrec, por);
      }


      // 5 : precision record
      if (varrec.compare("5") == 0) {

        // #nocov start
        if (debug)
          Rcpp::Rcout << "--- 5 ---" << std::endl;
        // #nocov end

        std::string prec;
        prec = readtostring(por);
        prec = b30str(prec);

        varrec = readstring(varrec, por);

      }

      // 6 : weighting record
      if (varrec.compare("6") == 0) {

        // #nocov start
        if (debug)
          Rcpp::Rcout << "--- 6 ---" << std::endl;
        // #nocov end

        // single string
        std::string len;
        len = readtostring(por);

        if (b30int(len) < 0 || static_cast<size_t>(b30int(len)) > file.size())
          Rcpp::stop("Invalid string length in portable file.");

        std::string wvar( static_cast<size_t>(b30int(len)), '\0');
        wvar = readstring(wvar, por);
        weightvars.push_back(wvar);

        varrec = readstring(varrec, por);

      }

      // 7 : variable records
      if (varrec.compare("7") == 0)
      {

        // #nocov start
        if (debug)
          Rcpp::Rcout << "--- 7 ---" << std::endl;
        // #nocov end

        // 0 or 1-255
        std::string vartyp;
        vartyp = readtostring(por);

        // vartype
        vartypes.push_back( b30int(vartyp) );

        // varnamelen (1 - 8)
        std::string varnamelen;
        varnamelen = readtostring(por);

        if (b30int(varnamelen) < 0 || static_cast<size_t>(b30int(varnamelen)) > file.size())
          Rcpp::stop("Invalid string length in portable file.");

        std::string varname ( static_cast<size_t>(b30int(varnamelen)), '\0' );
        varname = readstring(varname, por);

        // varname
        varnames.push_back(varname);

        // labels are aligned with the variables, empty if there is none
        varlabels.push_back("");
        ++nvarnames;

        double fmt_d = 0.0;

        /* Printformat */
        // 5 Format typ
        unkstr = readtostring(por);

        fmt_d = dnum(unkstr);
        // some files have the date and time format types shifted by 82
        if (fmt_d > 82)
          fmt_d -= 82;

        fmt_print_write(0) = fmt_d;


        // 8 Format width:  1-40
        unkstr = readtostring(por);

        fmt_d = dnum(unkstr);
        fmt_print_write(1) = fmt_d;

        // 2 Number of decimalplaces: 1-40
        unkstr = readtostring(por);

        fmt_d = dnum(unkstr);
        fmt_print_write(2) = fmt_d;

        /* Writeformat */
        // 5
        unkstr = readtostring(por);

        fmt_d = dnum(unkstr);
        // some files have the date and time format types shifted by 82
        if (fmt_d > 82)
          fmt_d -= 82;

        fmt_print_write(3) = fmt_d;

        // 8
        unkstr = readtostring(por);

        fmt_d = dnum(unkstr);
        fmt_print_write(4) = fmt_d;

        // 2
        unkstr = readtostring(por);

        fmt_d = dnum(unkstr);
        fmt_print_write(5) = fmt_d;


        fmt.push_back(Rcpp::clone(fmt_print_write));

        // varrec
        varrec = readstring(varrec, por);


        // #nocov start
        if (debug) {
          Rcpp::Rcout << varname << std::endl;
          Rcpp::Rcout << varnamelen << std::endl;
        }
        // #nocov end
      }


      // missing values
      if (varrec.compare("8") == 0) {

        // #nocov start
        if (debug)
          Rcpp::Rcout << "--- 8 ---" << std::endl;
        // #nocov end
        int32_t vartyp = 0;

        std::string misslen;
        misslen = readtostring(por);

        if (varnames.empty())
          Rcpp::stop("Missing values without a variable in portable file.");

        // char for > 0 otherwise its integer
        size_t pos = 0;
        pos = static_cast<size_t>(distance(varnames.begin(), find(varnames.begin(),
                                      varnames.end(),
                                      varnames[static_cast<size_t>(nvarnames-1)])));

        vartyp = vartypes[pos];
        std::string miss_nam = varnames[pos];
        std::string miss_val;

        if (vartyp > 0) {
          if (b30int(misslen) < 0 || static_cast<size_t>(b30int(misslen)) > file.size())
            Rcpp::stop("Invalid string length in portable file.");
          std::string miss( static_cast<size_t>(b30int(misslen)), '\0' );
          miss = readstring(miss, por);

          miss_val = miss;
        } else {
          // same name as char
          miss_val = b30str(misslen);
        }

        // create named char and push back
        Rcpp::CharacterVector missCV = miss_val;
        missCV.attr("names") = miss_nam;
        missings.push_back(missCV);

        varrec = readstring(varrec, por);

      }


      // low thru x
      if (varrec.compare("9") == 0) {

        std::string lowthrux;
        lowthrux = readtostring(por);

        if (varnames.empty())
          Rcpp::stop("Missing range without a variable in portable file.");

        std::string varname;
        size_t pos = 0;

        pos = static_cast<size_t>(distance(varnames.begin(), find(varnames.begin(),
                                      varnames.end(),
                                      varnames[static_cast<size_t>(nvarnames-1)])));

        varname = varnames[pos];

        Rcpp::NumericVector res(1);
        res(0) = b30int(lowthrux);

        res.attr("names") = varname;


        loThruX.push_back(res);

        varrec = readstring(varrec, por);
      }


      // x thru high
      if (varrec.compare("A") == 0) {

        std::string xthruhigh;
        xthruhigh = readtostring(por);

        if (varnames.empty())
          Rcpp::stop("Missing range without a variable in portable file.");

        std::string varname;
        size_t pos = 0;

        pos = static_cast<size_t>(distance(varnames.begin(), find(varnames.begin(),
                                      varnames.end(),
                                      varnames[static_cast<size_t>(nvarnames-1)])));

        varname = varnames[pos];

        Rcpp::NumericVector res(1);
        res(0) = b30int(xthruhigh);

        res.attr("names") = varname;


        xThruHi.push_back(res);

        varrec = readstring(varrec, por);

      }


      // range of min and max val
      if (varrec.compare("B") == 0) {

        // #nocov start
        if (debug)
          Rcpp::Rcout << "--- B ---" << std::endl;
        // #nocov end
        if (varnames.empty())
          Rcpp::stop("Missing range without a variable in portable file.");

        std::string varname;

        size_t pos = 0;
        pos = static_cast<size_t>(distance(varnames.begin(), find(varnames.begin(),
                                      varnames.end(),
                                      varnames[static_cast<size_t>(nvarnames-1)])));

        varname = varnames[pos];

        std::string minval;
        std::string maxval;

        Rcpp::CharacterVector varrangCV(2);

        minval = readtostring(por); // min value
        maxval = readtostring(por); // max value

        varrangCV(0) = b30str(minval);
        varrangCV(1) = b30str(maxval);

        varrangnams.push_back(varname);

        varrange.push_back(varrangCV);
        varrange.attr("names") = varrangnams;

        varrec = readstring(varrec, por);

      }


      // variable label
      if (varrec.compare("C") == 0) {

        // #nocov start
        if (debug)
          Rcpp::Rcout << "--- C ---" << std::endl;
        // #nocov end

        std::string labellen;

        labellen = readtostring(por);

        if (b30int(labellen) < 0 || static_cast<size_t>(b30int(labellen)) > file.size())
          Rcpp::stop("Invalid string length in portable file.");

        std::string label( static_cast<size_t>(b30int(labellen)), '\0');
        label = readstring(label, por);

        // #nocov start
        if (debug)
          Rcpp::Rcout << label << std::endl;
        // #nocov end

        if (varlabels.empty())
          Rcpp::stop("Variable label without a variable in portable file.");

        varlabels.back() = label;

        varrec = readstring(varrec, por);

      }

      // D : value labels
      if (varrec.compare("D") == 0) {

        // #nocov start
        if (debug)
          Rcpp::Rcout << "--- D ---" << std::endl;
        // #nocov end

        std::string unk1;
        unk1 = readtostring(por);

        int32_t nolab = 0;
        nolab = b30int(unk1);

        if (nolab < 0 || static_cast<size_t>(nolab) > file.size())
          Rcpp::stop("Invalid number of label sets in portable file.");

        // chained labelsets
        for (int32_t i = 0; i < nolab; ++i) {

          std::string labelset;
          labelset = readtostring(por);

          if (b30int(labelset) < 0 || static_cast<size_t>(b30int(labelset)) > file.size())
            Rcpp::stop("Invalid string length in portable file.");

          std::string labelsetnam( static_cast<size_t>(b30int(labelset)), '\0');
          labelsetnam = readstring(labelsetnam, por);

          // #nocov start
          if (debug)
            Rcpp::Rcout << labelsetnam << std::endl;
          // #nocov end

          labelsetnams.push_back(labelsetnam);
          ++nlabelsetnams;

        }

        std::string labelnum;
        labelnum = readtostring(por);

        // #nocov start
        if (debug)
          Rcpp::Rcout << labelnum << std::endl;
        // #nocov end

        int32_t labnums = 0;
        labnums = b30int(labelnum);
        if (labnums < 0 || static_cast<size_t>(labnums) > file.size())
          Rcpp::stop("Invalid number of labels in portable file.");

        Rcpp::CharacterVector labvals(labnums);
        Rcpp::CharacterVector labtxts(labnums);

        if (labelsetnams.empty())
          Rcpp::stop("Value labels without a variable in portable file.");

        ptrdiff_t pos = distance(varnames.begin(),
                                 find(varnames.begin(),
                                      varnames.end(),
                                      labelsetnams[static_cast<size_t>(nlabelsetnams-1)]));

        if (pos < 0 || static_cast<size_t>(pos) >= vartypes.size())
          Rcpp::stop("Value labels for an unknown variable in portable file.");

        int32_t vartyp = 0;
        vartyp = vartypes[static_cast<size_t>(pos)];

        if (vartyp == 0) {

          for (int32_t i = 0; i < labnums; ++i) {

            std::string labval;
            std::string labtxtlen;

            labval = readtostring(por);
            labtxtlen = readtostring(por);

            // #nocov start
            if (debug) {
              Rcpp::Rcout << "l & t: " << labval << " " << labtxtlen << std::endl;
            }
            // #nocov end

            if (b30int(labtxtlen) < 0 || static_cast<size_t>(b30int(labtxtlen)) > file.size())
              Rcpp::stop("Invalid string length in portable file.");

            std::string labtxt ( static_cast<size_t>(b30int(labtxtlen)), '\0');
            labtxt = readstring(labtxt, por);

            double lab_d = 0.0;
            lab_d = dnum(labval);

            labvals[i] = std::to_string(lab_d);
            labtxts[i] = labtxt;
          }

          labvals.attr("names") = labtxts;

        } else {

          for (int32_t i = 0; i < labnums; ++i) {
            std::string labval_len;
            labval_len = readtostring(por);

            if (b30int(labval_len) < 0 || static_cast<size_t>(b30int(labval_len)) > file.size())
              Rcpp::stop("Invalid string length in portable file.");

            std::string labval( static_cast<size_t>(b30int(labval_len)), '\0');
            labval = readstring(labval, por);

            std::string labtxtlen;
            labtxtlen = readtostring(por);

            if (b30int(labtxtlen) < 0 || static_cast<size_t>(b30int(labtxtlen)) > file.size())
              Rcpp::stop("Invalid string length in portable file.");

            std::string labtxt( static_cast<size_t>(b30int(labtxtlen)), '\0');
            labtxt = readstring(labtxt, por);

            labvals[i] = labval;
            labtxts[i] = labtxt;

          }

          labvals.attr("names") = labtxts;
        }

        // #nocov start
        if (debug) {
          Rcpp::Rcout << labtxts << std::endl;
          Rcpp::Rcout << labvals <<std::endl;
        }
        // #nocov end

        // push it back nolab times so that it matches the labelsetnams
        for (int32_t i = 0; i < nolab; ++i)
          labtab.push_back(labvals);

        labtab.attr("names") = labelsetnams;

        varrec = readstring(varrec, por);

      }


      // documentation
      if (varrec.compare("E") == 0) {

        // #nocov start
        if (debug)
          Rcpp::Rcout << "--- E ---" << std::endl;
        // #nocov end

        std::string doclen;
        int32_t doclen_i = 0;

        doclen = readtostring(por);
        doclen_i = b30int(doclen);


        if (doclen_i < 0 || static_cast<size_t>(doclen_i) > file.size())
          Rcpp::stop("Invalid number of document lines in portable file.");

        for (int32_t i = 0; i < doclen_i; ++i)
        {
          std::string linelen;
          linelen = readtostring(por);

          if (b30int(linelen) < 0 || static_cast<size_t>(b30int(linelen)) > file.size())
            Rcpp::stop("Invalid string length in portable file.");

          std::string docline( static_cast<size_t>(b30int(linelen)), '\0');
          docline = readstring(docline, por);

          // #nocov start
          if (debug)
            Rcpp::Rcout << docline << std::endl;
          // #nocov end

          doc.push_back(docline);
        }

        varrec = readstring(varrec, por);

      }


      // data part reached
      if ((varrec.compare("F") == 0) || (varrec.compare("Z") == 0))
        break;

      if (varrec.size() != 1 || std::string("456789ABCDE").find(varrec[0]) == std::string::npos)
        Rcpp::stop("Unknown record type %s. Please report this file.", varrec.c_str());
    }


    // #nocov start
    if (debug)
      Rcpp::Rcout << "varrec " << varrec << std::endl;
    // #nocov end

    int32_t n = 0;
    int32_t nvars = 0;
    nvars = static_cast<int32_t>(varnames.size());

    if (nvars == 0)
      Rcpp::stop("The file contains no variables.");

    bool eof = false;

    // Create Rcpp::List
    Rcpp::List df(nvars);


    // Data part found. Starts with F ends with Z...
    if ( varrec.compare("F") == 0) {

      // #nocov start
      if (debug)
        Rcpp::Rcout << "--- F ---" << std::endl;
      // #nocov end

      if (vars <= 0 || vars > nvars || static_cast<size_t>(vars) > vartypes.size())
        Rcpp::stop("The number of variables in the data record is invalid.");

      size_t data_begin = static_cast<size_t>(por.tellg());

      // dry run until end of file is reached ----------------------------------
      for (int32_t kk = 0; kk < R_PosInf; ++kk) {
        for (int32_t ii = 0; ii < vars; ++ii) {

          std::string val;
          val = readtostring(por);

          // #nocov start
          if (debug)
            Rcpp::Rcout << val << std::endl;
          // #nocov end

          // check that eof is really reached and not only a string "Z"
          // if (por.peek() == EOF)
          eof = val.find_first_not_of("Z") == std::string::npos;

          if (eof) {
            // #nocov start
            if (debug)
              Rcpp::Rcout << "End of file found. n is " << n << std::endl;
            // #nocov end
            break;
          }

          int32_t const type = vartypes[static_cast<size_t>(ii)];

          // #nocov start
          if (debug)
            Rprintf("type: %d\n", type);
          // #nocov end

          switch(type)
          {
          case 0:
            {
              // if (debug)
              //   Rcpp::Rcout << "numeric do nothing" << std::endl;
              break;
            }

          default:
            {
              int32_t val_s_len = b30int(val);

              if (val_s_len < 0 || static_cast<size_t>(val_s_len) > file.size())
                Rcpp::stop("Invalid string length in portable file.");


              std::string val_s (static_cast<size_t>(val_s_len), '\0');
              val_s = readstring(val_s, por);

              break;
            }
          }

        }

        if (eof)
          break;

        ++n;

      }


      // #nocov start
      if (debug)
        Rcpp::Rcout << "Dry run finished. n is known import beginns" << std::endl;
      // #nocov end

      // back to the data_begin part
      por.seekg(static_cast<std::streamoff>(data_begin));

    }


    // 1. Create data frame --------------------------------------------------
    for (int32_t i=0; i<nvars; ++i)
    {
      int32_t const type = vartypes[static_cast<size_t>(i)];
      switch(type)
      {
      case 0:
        SET_VECTOR_ELT(df, i, Rcpp::NumericVector(Rcpp::no_init(n)));
        break;

      default:
        SET_VECTOR_ELT(df, i, Rcpp::CharacterVector(Rcpp::no_init(n)));
      break;
      }
    }


    if ( varrec.compare("F") == 0) {
      // 2 . fill list with data -----------------------------------------------
      for (int32_t kk = 0; kk < n; ++kk) {
        for (int32_t ii = 0; ii < vars; ++ii) {

          std::string val;
          val = readtostring(por);

          int32_t const type = vartypes[static_cast<size_t>(ii)];

          switch(type)
          {
          case 0:
          {
            double val_d = 0.0;
            val_d = dnum(val);

            // #nocov start
            if (debug) {
              Rcpp::Rcout << varnames[static_cast<size_t>(ii)] << std::endl;

              Rcpp::Rcout << val << std::endl;
              Rprintf("%f\n", val_d);
            }
            // #nocov end


            REAL(VECTOR_ELT(df,ii))[kk] = val_d;

            break;
          }

          default:
          {
            int32_t val_s_len = b30int(val);

            if (val_s_len < 0 || static_cast<size_t>(val_s_len) > file.size())
              Rcpp::stop("Invalid string length in portable file.");


            std::string val_s (static_cast<size_t>(val_s_len), '\0');
            val_s = readstring(val_s, por);

            Rcpp::as<Rcpp::CharacterVector>(df[ii])[kk] = val_s;

            break;
          }
          }

        }

      }
    }


    // 3. Create a data.frame
    R_xlen_t nrows = Rf_length(df[0]);
    df.attr("row.names") = Rcpp::IntegerVector::create(NA_INTEGER, nrows);
    df.attr("names") = varnames;
    df.attr("class") = "data.frame";

    df.attr("filetime") = ftime;
    df.attr("filedate") = fdate;
    df.attr("label") = varlabels;
    df.attr("missings") = missings;
    df.attr("labtab") = labtab;
    df.attr("vartypes") = vartypes;
    df.attr("varrange") = varrange;
    df.attr("weightvars") = weightvars;

    df.attr("fmt") = fmt;
    df.attr("file_info") = file_info;
    df.attr("lothrux") = loThruX;
    df.attr("xthruhi") = xThruHi;
    df.attr("doc") = doc;

    return(df);


  } else {
    return (-1);
  }
}

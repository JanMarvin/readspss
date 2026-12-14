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
#include <utility>
#include <fstream>
#include <streambuf>
#include <unordered_set>

#include "spss.h"
#include "savenc.h"
#include "read_sav_known_n.h"
#include "read_sav_uncompress.h"

// parses one attribute set: a concatenation of name('value'\n...)
// blocks with no separator between them, as used in a data file attributes
// record and for each variable of a variable attributes record. Advances pos
// past what it consumed, stopping at '/' or at the end of s. Values of an
// attribute are not escaped and need not be quoted in pairs: a value ends at
// the last quote before the next line feed, as the format provides no other
// way to tell. Names and values are marked as UTF-8 if the text was converted.
inline Rcpp::List parse_attribute_set(std::string const &s, size_t &pos,
                                      bool converted) {

  std::vector<std::string> names;
  std::vector<Rcpp::CharacterVector> values;

  while (pos < s.size() && s[pos] != '/') {

    size_t const nstart = pos;
    while (pos < s.size() && s[pos] != '(')
      ++pos;

    if (pos >= s.size())
      break;

    std::string const name = s.substr(nstart, pos - nstart);
    ++pos; // skip '('

    std::vector<std::string> vals;

    while (pos < s.size() && s[pos] == '\'') {

      ++pos; // skip the opening quote

      size_t const lf = s.find('\n', pos);
      if (lf == std::string::npos)
        break;

      size_t closing = lf;
      while (closing > pos && s[closing - 1] != '\'')
        --closing;

      vals.push_back(closing > pos ? s.substr(pos, closing - 1 - pos) :
                     std::string());

      pos = lf + 1;
    }

    if (pos < s.size() && s[pos] == ')')
      ++pos;

    names.push_back(name);
    values.push_back(utf8_vector(vals, converted));
  }

  Rcpp::List out(values.size());
  for (size_t i = 0; i < values.size(); ++i)
    out[static_cast<int>(i)] = values[i];
  out.attr("names") = utf8_vector(names, converted);

  return out;
}

// parses a variable attributes record: one or more "varname:" prefixed
// attribute sets, separated by '/'. Some writers emit one such record per
// variable instead of combining them; those are joined with '/' beforehand.
// A set whose name is not in upperValidNames (matched case insensitively, as
// SPSS variable names are) is dropped: SPSS itself does not show attributes
// left behind for a variable that was since renamed or removed, and the on
// disk record is not cleaned up when that happens.
inline Rcpp::List parse_variable_attributes(
    std::string const &s,
    std::unordered_set<std::string> const &upperValidNames, bool converted) {

  std::vector<std::string> varnames;
  std::vector<Rcpp::List> varattrs;

  size_t pos = 0;
  while (pos < s.size()) {

    size_t const cstart = pos;
    while (pos < s.size() && s[pos] != ':')
      ++pos;

    if (pos >= s.size())
      break;

    std::string const vname = s.substr(cstart, pos - cstart);
    ++pos; // skip ':'

    Rcpp::List const attrs = parse_attribute_set(s, pos, converted);

    std::string upperVname = vname;
    for (char &c : upperVname)
      if (c >= 'a' && c <= 'z')
        c = static_cast<char>(c - 'a' + 'A');

    if (upperValidNames.find(upperVname) != upperValidNames.end()) {
      varnames.push_back(vname);
      varattrs.push_back(attrs);
    }

    if (pos < s.size() && s[pos] == '/')
      ++pos;
  }

  Rcpp::List out(varattrs.size());
  for (size_t i = 0; i < varattrs.size(); ++i)
    out[static_cast<int>(i)] = varattrs[i];
  out.attr("names") = utf8_vector(varnames, converted);

  return out;
}

//' Reads the binary SPSS file
//'
//' @param filePath The full systempath to the dta file you want to import.
//' @param debug print debug information
//' @param encStr encoding string
//' @param ownEnc encoding provided by localeToCharset
//' @param selrows sorted zero based rows to read, all if empty
//' @param selfields zero based variables to read, all if empty
//' @import Rcpp
//' @keywords internal
//' @noRd
// [[Rcpp::export]]
Rcpp::List readsav(const char * filePath, const bool debug, std::string encStr,
             std::string const ownEnc, Rcpp::NumericVector selrows,
             Rcpp::IntegerVector selfields)
{

  std::fstream sav;
  sav.open(filePath, std::ios::in | std::ios::binary);
  if (sav.is_open()) {

    // file size, used to check sizes and counts read from the file
    sav.seekg(0, std::ios_base::end);
    int64_t const filesize = static_cast<int64_t>(sav.tellg());
    sav.seekg(0, std::ios_base::beg);

    bool is_spss = false, is_sav = false, is_zsav = false,
      ml_sav = false, ml_zsav = false,
      swapit = false, autoenc = false;

    int64_t n = 0;
    int32_t k = 0;

    int32_t charcode = 0, arch = 0;

    std::string na = "NA", empty = "";

    // by default encode. This changes if the user specified encoding FALSE
    bool doenc = true, noenc = 0;

    // if encStr == NA, set doenc = false and encStr to "" to avoid messing
    // with iconv
    if (encStr.compare(na) == 0) {
      encStr = "";
      doenc = false, noenc = true;
    }
    if (encStr.compare(empty) == 0)
      doenc = false;

    // the encoding given by the user
    std::string const userenc = canonical_encoding(encStr);


    std::string spss (static_cast<size_t>(8), '\0');
    spss = readstring(spss, sav);

    is_sav  = (spss == "$FL2@(#)");
    is_zsav = (spss == "$FL3@(#)");

    ml_sav  = (spss.size() >= 4 && spss.compare(0, 4, "$FL2") == 0);
    ml_zsav = (spss.size() >= 4 && spss.compare(0, 4, "$FL3") == 0);

    // most likely: "$FL2" can be followed by "SPSS"
    is_spss = (is_sav == true) || (is_zsav == true) ||
      (ml_sav == true) || (ml_zsav == true);



    if (!is_spss) {
      std::string fileheader(static_cast<size_t>(28), '\0');
      fileheader = readstring(fileheader, sav);

      fileheader = spss + fileheader;
      if (fileheader.find("ENCRYPTEDSAV") != std::string::npos)
        Rcpp::stop("The file header indicates that this file is encrypted. "
                   "A password is required to decode this file");


      throw std::range_error("Can not read this file. Is it no SPSS sav file?");
    }

    // Textfield 1
    //  SPSS DATA FILE
    //  OS
    //  (Software) Version?
    std::string datalabel (static_cast<size_t>(56), '\0');
    datalabel = readstring(datalabel, sav);

    // trim additional whitespaces
    trim(datalabel);

    // file format? should be 2 or 3
    arch = readbin(arch, sav, swapit);

    if (arch < 2 || arch > 3)
      swapit = true;

    k = readbin(k, sav, swapit);

    // nothing?
    // Number of base 30 digits
    // Case weight variable
    // Number of string variables
    // Number of unkown types

    int32_t cflag = 0, cwvariables = 0;

    cflag = readbin(cflag, sav, swapit); // cflag compression
    cwvariables = readbin(cwvariables, sav, swapit); // case weight variables

    n = readbin((int32_t)n, sav, swapit);

    int32_t bias = 0; double biasd = 0; // 100: compression bias
    biasd = readbin(biasd, sav, swapit);
    if (!(biasd > -1e9 && biasd < 1e9))
      Rcpp::stop("Invalid compression bias in file header.");
    bias = static_cast<int32_t>(biasd);

    // #nocov start
    if (debug)
      Rcpp::Rcout << tfm::format(
        "header at 0: %s, \"%s\", byte order swapped: %s, %d variable slots, %d cases, "
        "compression %d, bias %d, case weight variable %d\n",
        spss, datalabel, swapit ? "yes" : "no", k, n, cflag, bias,
        cwvariables);
    // #nocov end

    if (cflag < 0 || cflag > 2)
      Rcpp::warning("Unknown compression flag %d.", cflag);

    if (cflag == 1 && bias != 100)
      Rcpp::warning("Cflag = 1. Found bias = %d. Using this. Expected 100.",
                    bias);

    // creation date 9 dd_mmm_yy
    std::string datestamp (static_cast<size_t>(9), '\0');
    datestamp = readstring(datestamp, sav);

    // creation time 8 hh:mm:ss
    std::string timestamp (static_cast<size_t>(8), '\0');
    timestamp = readstring(timestamp, sav);

    std::string filelabel (static_cast<size_t>(67), '\0');
    filelabel = readstring(filelabel, sav);

    trim(filelabel);


    uint8_t lablen = 0;
    int32_t rtype = 0;

    std::string name (static_cast<size_t>(8), '\0');

    int32_t vtype=0, vlflag=0, nmiss=0, nolab = 0;
    int32_t subtyp = 0, size = 0, count = 0;
    int32_t major = 0, minor = 0, rev = 0, macode = 0;
    int32_t floatp = 0, compr = 0, endian = 0;
    int32_t measure = 0;
    int64_t unk = 0, bign = 0;

    double sysmiss = 0;
    double highest = R_PosInf, lowest = R_NegInf;


    Rcpp::List missings, varlist, Label_list, haslabel, doc,
    longmlist, longllist;

    std::vector<std::string> lvname, lstr, varnames, vallabels,
    longmissvn, longlabvn;
    std::vector<int32_t> vartype, disppar;

    std::string longstring, longvarname, encoding, totals,
    dataview, extraproduct, fileattrs, varattrs;

    rtype = readbin(rtype, sav, swapit);


    while(rtype < 999)
    {
      Rcpp::checkUserInterrupt();

      // the record type is already read
      int64_t const recpos = static_cast<int64_t>(sav.tellg()) - 4;

      // 3 reading variable labels
      // first int: 3
      // second int: number of labels
      // first double: value coresponding to label
      // first short: label size
      // first char: labeltext
      //
      // if second int >1 restart at double

      bool noNum = 0;

      int32_t len = 0, nolabels = 0, lab_id = 0;

      if (rtype == 2) {

        // skip 20 bytes or read 5 unks
        vtype  = readbin(vtype, sav, swapit);     // Variable type
        vlflag = readbin(vlflag, sav, swapit);    // Label flag
        nmiss  = readbin(nmiss, sav, swapit);

        if (vtype < -1 || vtype > 255)
          Rcpp::stop("Invalid variable type %d in variable record.", vtype);

        if (nmiss < -3 || nmiss > 3)
          Rcpp::stop("Invalid number of missing values %d in variable record.",
                     nmiss);

        // bits of int32_t define digits, width and type
        int8_t unk41 = 0, unk42 = 0, unk43 = 0, unk44 = 0;
        unk41 = readbin(unk41, sav, swapit);
        unk42 = readbin(unk42, sav, swapit);
        unk43 = readbin(unk43, sav, swapit);
        unk44 = readbin(unk44, sav, swapit);

        int8_t unk51 = 0, unk52 = 0, unk53 = 0, unk54 = 0;
        unk51 = readbin(unk51, sav, swapit);
        unk52 = readbin(unk52, sav, swapit);
        unk53 = readbin(unk53, sav, swapit);
        unk54 = readbin(unk54, sav, swapit);

        // the bytes of a format are the bytes of an int32_t
        if (swapit) {
          std::swap(unk41, unk44);
          std::swap(unk42, unk43);
          std::swap(unk51, unk54);
          std::swap(unk52, unk53);
        }

        // Store vars in matrix export as attr varmat
        Rcpp::NumericMatrix varmat(1,11);

        varmat(0,0)  = vtype;
        varmat(0,1)  = vlflag;
        varmat(0,2)  = nmiss; // 1, 2, 3 or -1, -2, -3 (range)
        // print
        varmat(0,3)  = unk41; // digits format
        varmat(0,4)  = unk42; // field width
        varmat(0,5)  = unk43; // format type
        varmat(0,6)  = unk44; // not used
        // write
        varmat(0,7)  = unk51; // digits format
        varmat(0,8)  = unk52; // field width
        varmat(0,9)  = unk53; // format type
        varmat(0,10) = unk54; // not used

        if (vtype > -1) // -1 is of no further usage
          varlist.push_back(varmat);

        vartype.push_back(vtype);


        std::string nvarname (static_cast<size_t>(8), '\0');
        // read variable name 8 bytes long upercase letters
        nvarname = readstring(nvarname, sav);

        // trim additional whitespaces
        trim(nvarname);

        varnames.push_back(nvarname);

        // every variable gets a label, an empty one if it has none. This keeps
        // the labels aligned with the variables.
        std::string vallabel;

        if (vlflag == 1)
        {
          int32_t origlen = 0;
          origlen = readbin(origlen, sav, swapit);

          // Max length: 255.
          if (origlen < 0 || origlen > 65535 ||
              origlen > filesize - static_cast<int64_t>(sav.tellg()))
            Rcpp::stop("Invalid variable label length %d.", origlen);

          // the label is padded to a multiple of 4. The padding of some old
          // files contains garbage. Only the declared length is kept.
          int32_t const declaredlen = origlen;
          origlen = static_cast<int32_t>(ceil((double)origlen / 4) * 4);

          vallabel.assign(static_cast<size_t>(origlen), '\0');
          vallabel = readstring(vallabel, sav);
          vallabel.resize(static_cast<size_t>(declaredlen));

          // trim additional whitespaces on the right
          rtrim(vallabel);
        }

        if (vtype > -1) // -1 is of no further useage
          vallabels.push_back(vallabel);

        // -----------------------------------------
        //  missings
        //

        int8_t const nmisstype = static_cast<int8_t>(std::abs(nmiss));

        // SPSS knows 5 different missing types. -3, -2 are range types. 1, 2,
        // 3 are discrete types. Range types have min range and max range. -3
        // has an additional discrete value.


        // #nocov start
        if (debug) {
          if (vtype == -1)
            Rcpp::Rcout << tfm::format("record 2 at %d: string continuation\n",
                                       recpos);
          else
          Rcpp::Rcout << tfm::format(
            "record 2 at %d: variable %s, %s, label %s, %d missing values%s, "
            "print format type %d width %d decimals %d, write format type %d "
            "width %d decimals %d\n",
            recpos, nvarname,
            vtype == 0 ? "numeric" : tfm::format("string of %d bytes", vtype),
            vlflag == 1 ? "yes" : "no", nmisstype, nmiss < 0 ? " (range)" : "",
            unk43, unk42, unk41, unk53, unk52, unk51);
        }
        // #nocov end

        // PSPP states that long strings are handled differently
        if (nmisstype > 0) {

          // missing values
          // Vector needs to be of size n+1, because the first value will be
          // nmisstype followed by nmisstype values
          Rcpp::NumericVector missing(nmisstype+1);
          Rcpp::CharacterVector missingV(nmisstype+1);

          double miss0 = 0;

          if (vtype != 0)
            noNum = true;

          for (size_t i = 0; i < static_cast<size_t>(nmisstype); ++i) {

            if (noNum) {
              std::string mV (static_cast<size_t>(8), '\0');
              mV = readstring(mV, sav);

              rtrim(mV);

              missingV(0) = nmiss;
              missingV(i + 1) = mV;

            } else {

              miss0 = readbin(miss0, sav, swapit);

              missing(0) = nmiss;
              missing(i + 1) = miss0;
            }

          }

          if (noNum)
            missings.push_back(missingV);
          else
            missings.push_back(missing);

        }

      }

      if (rtype == 3) {

        nolab = readbin(nolab, sav, swapit);

        // each label is at least 9 bytes: value and length
        if (nolab < 0 ||
            nolab > (filesize - static_cast<int64_t>(sav.tellg())) / 9)
          Rcpp::stop("Invalid number of value labels %d.", nolab);

        // #nocov start
        if (debug)
          Rcpp::Rcout << tfm::format("record 3 at %d: %d value labels\n",
                                     recpos, nolab);
        // #nocov end

        Rcpp::CharacterVector label(nolab), codeV(nolab);
        Rcpp::NumericVector code(nolab);

        // for some reason codes can be either doubles or strings. since we do
        // not know which we want, we read everything as a string. compare it
        // to figure out, what kind of type we have.
        for (size_t i = 0; i < static_cast<size_t>(nolab); ++i)
        {
          double coden = 0;

          // read string and compare to an empty string. if the string contains
          // binary data it will be empty
          std::string cV (8, ' ');
          cV = readstring(cV, sav);

          // check for characters in the string lets hope SPSS does not allow
          // characters starting with a numeric or special character
            bool startsWithAlnum = std::isalnum(static_cast<unsigned char>(cV.front()));
            bool endsWithAt = (cV.back() == '@');
            noNum = startsWithAlnum && !endsWithAt;


            // if its a double, do a memcpy, else trim whitespaces
            if (noNum) {
              rtrim(cV);

              // return something so that we can later create a factor
              if (cV.compare(empty) != 0)
                codeV(i) = cV;

            } else {
              memcpy(&coden , cV.c_str(), sizeof(double));
              if (swapit) coden = swap_endian(coden);

              code(i) = coden;
            }


            lablen = readbin(lablen, sav, swapit);
            size_t const declared = lablen;

            // +1 is whitespace caracter
            lablen = static_cast<uint8_t>((ceil((double)(lablen + 1) / 8) * 8) - 1);

            std::string lab (static_cast<size_t>(lablen), '\0');
            lab = readstring(lab, sav);

            // the padding is not always blank
            if (lab.size() > declared)
              lab.resize(declared);

            rtrim(lab);

            label(i) = lab;
        }

        // prepare release

        if (noNum){
          codeV.attr("names") = label;
          Label_list.push_back(codeV);
        } else{
          code.attr("names") = label;
          Label_list.push_back(code);
        }

      }

      // label 4:
      // labels are combinded.
      // first int: 4
      // second int: number of combined labels
      // (second int) ints: unk
      if (rtype == 4) {
        Rcpp::checkUserInterrupt();

        nolabels = readbin(nolabels, sav, swapit); // number of labels

        if (nolabels < 0 ||
            nolabels > (filesize - static_cast<int64_t>(sav.tellg())) / 4)
          Rcpp::stop("Invalid number of labels %d.", nolabels);

        // #nocov start
        if (debug)
          Rcpp::Rcout << tfm::format("record 4 at %d: the value labels apply to "
                                     "%d variables\n", recpos, nolabels);
        // #nocov end

        Rcpp::NumericVector haslab(nolabels);


        for (size_t i = 0; i < static_cast<size_t>(nolabels); ++i) {
          lab_id = readbin(lab_id, sav, swapit); // unk

          haslab(i) = lab_id;
        }

        haslabel.push_back(haslab);
      }

      if (rtype == 6) {
        Rcpp::checkUserInterrupt();

        int32_t nlines = 0; // number of lines

        nlines = readbin(nlines, sav, swapit);

        if (nlines < 0 ||
            nlines > (filesize - static_cast<int64_t>(sav.tellg())) / 80)
          Rcpp::stop("Invalid number of document lines %d.", nlines);

        // #nocov start
        if (debug)
          Rcpp::Rcout << tfm::format("record 6 at %d: %d document lines\n",
                                     recpos, nlines);
        // #nocov end


        Rcpp::CharacterVector Document(nlines);
        std::string document (static_cast<size_t>(80), '\0');

        // Rcpp::Rcout << " --- Documentation --- " << std::endl;
        for (size_t i = 0; i < static_cast<size_t>(nlines); ++i) {
          std::string docline = readstring(document, sav);

          // if (doenc) docline = Riconv(docline, encStr);

          // trim additional whitespaces to the right
          rtrim(docline);

          Document(i) = docline;
        }

        doc.push_back( Document );

      }

      // additional information
      if (rtype == 7) {
        Rcpp::checkUserInterrupt();

        // subtype integer: 3 / floating: 4 / varsyst: 11
        subtyp = readbin(subtyp, sav, swapit);
        size   = readbin(size, sav, swapit);
        count  = readbin(count, sav, swapit);

        // #nocov start
        if (debug) {
          std::string subtyp_name;
          switch (subtyp) {
          case 3: subtyp_name = "machine integer info"; break;
          case 4: subtyp_name = "machine floating point info"; break;
          case 6: subtyp_name = "date info"; break;
          case 7: subtyp_name = "multiple response sets"; break;
          case 10: subtyp_name = "extra product info"; break;
          case 11: subtyp_name = "variable display parameters"; break;
          case 12: subtyp_name = "UUID"; break;
          case 13: subtyp_name = "long variable names"; break;
          case 14: subtyp_name = "very long strings"; break;
          case 16: subtyp_name = "number of cases"; break;
          case 17: subtyp_name = "data file attributes"; break;
          case 18: subtyp_name = "variable attributes"; break;
          case 19: subtyp_name = "extended multiple response sets"; break;
          case 20: subtyp_name = "character encoding"; break;
          case 21: subtyp_name = "long string value labels"; break;
          case 22: subtyp_name = "long string missing values"; break;
          case 24: subtyp_name = "data view table format"; break;
          default: subtyp_name = "unknown"; break;
          }
          Rcpp::Rcout << tfm::format("record 7 at %d: subtype %d (%s), %d "
                                     "elements of %d bytes\n",
                                     recpos, subtyp, subtyp_name, count, size);
        }
        // #nocov end

        if (size < 0 || count < 0 ||
            static_cast<int64_t>(size) * count >
            filesize - static_cast<int64_t>(sav.tellg()))
          Rcpp::stop("Invalid size %d or count %d in record of subtype %d.",
                     size, count, subtyp);

        int64_t const datasize = static_cast<int64_t>(size) * count;
        std::streampos const recend =
          sav.tellg() + static_cast<std::streamoff>(datasize);

        std::string data (static_cast<size_t>(datasize), '\0');

        switch(subtyp)
        {

        case 3:
        {

          major = readbin(major, sav, swapit);   // major version
          minor = readbin(minor, sav, swapit);   // minor version
          rev = readbin(rev, sav, swapit);       // revision
          macode = readbin(macode, sav, swapit); // machine code
          floatp = readbin(floatp, sav, swapit); // floating point pre
          compr = readbin(compr, sav, swapit);   // compression
          endian = readbin(endian, sav, swapit); // endianness
          charcode = readbin(charcode, sav, swapit); // charcode

          break;
        }

        case 4:
        {
          sysmiss = readbin(sysmiss, sav, swapit);  // sysmiss always 3
          highest = readbin(highest, sav, swapit);  // highest
          lowest = readbin(lowest, sav, swapit);    // lowest

          // #nocov start
          if (debug)
            Rcpp::Rcout << tfm::format("  system missing %g, highest %g, "
                                       "lowest %g\n", sysmiss, highest, lowest);
          // #nocov end

          // TODO: is this correct?
          if (std::isnan(sysmiss)) {
            lowest = highest;
            highest = R_PosInf;
          }

          break;
        }

        case 5:
        {
          // totals?
          totals = readstring(data, sav);

          break;
        }

        case 6: // PSPP : date info (TRENDS)
        case 7: // PSPP : mrsets
        case 8: // my example shows some kind of program
        case 12: // PSPP : UUID
        case 19: // PSPP : extended mrsets
        {
          // sav.seekg(size*count);

          // ignore this
          readstring(data, sav);

          break;
        }

        case 17: // data file attributes, DATAFILE ATTRIBUTE in SPSS
        {
          fileattrs = readstringsize(data, sav, count);

          break;
        }

        case 18: // variable attributes, VARIABLE ATTRIBUTE in SPSS. Some
                 // writers emit one record per variable instead of combining
                 // them into a single record.
        {
          std::string const block = readstringsize(data, sav, count);

          if (!varattrs.empty() && !block.empty())
            varattrs += "/";
          varattrs += block;

          break;
        }

        case 10:
        {

          extraproduct = readstringsize(data, sav, count);

          break;
        }


        case 11:
        {

          for (int32_t i = 0; i < count; ++i) {
          measure = readbin(measure, sav, swapit);

          disppar.push_back(measure);
        }

          break;
        }

        case 13:
        {
          longvarname = readstringsize(data, sav, count);

          break;
        }

        case 14:
        {
          longstring = readstringsize(data, sav, count);

          break;
        }

        case 16:
        {
          // unsure what this is about
          // count is 2
          // unk is a number
          // for count 2 unk appears to be N-obs: Did SPSS allow n > int32 at
          // some point of time and coud not adjust it in the header for back-
          // ward compatibilty?

          unk = readbin(unk, sav, swapit);
          bign = readbin(bign, sav, swapit);


          break;
        }

        case 20:
        {
          encoding = readstringsize(data, sav, count);

          // #nocov start
          if (debug)
            Rcpp::Rcout << tfm::format("  character encoding %s\n", encoding);
          // #nocov end

          break;
        }

        case 21:
        {
          std::streampos const end21pos = recend;

          while(sav.tellg() < end21pos)
          {

            len = readbin(len, sav, swapit);

            if (len < 0 || len > filesize - static_cast<int64_t>(sav.tellg()))
              Rcpp::stop("Invalid length %d in long value labels.", len);

            std::string vn (static_cast<size_t>(len), '\0');

            vn = readstringsize(vn, sav, len);

            // Rprintf("vn %d \n", len);
            // Rcpp::Rcout << vn << std::endl;

            // 8 is the minimal value
            int32_t varw = 0, nvars = 0;
            varw = readbin(varw, sav, swapit);
            nvars = readbin(nvars, sav, swapit);

            // each label needs at least 8 bytes: two lengths
            if (nvars < 0 ||
                nvars > (filesize - static_cast<int64_t>(sav.tellg())) / 8)
              Rcpp::stop("Invalid number of long value labels %d.", nvars);

            // Rprintf("varw %d\n", varw);

            // set size
            Rcpp::CharacterVector longv(nvars);
            Rcpp::CharacterVector longl(nvars);

            for (size_t i = 0; i < static_cast<size_t>(nvars); ++i) {

              int32_t len1 = 0, len2 = 0;

              len1 = readbin(len1, sav, swapit);

              if (len1 < 0 ||
                  len1 > filesize - static_cast<int64_t>(sav.tellg()))
                Rcpp::stop("Invalid length %d in long value labels.", len1);

              std::string val (static_cast<size_t>(len1), '\0');
              val = readstringsize(val, sav, len1);

              rtrim(val);


              len2 = readbin(len2, sav, swapit);

              if (len2 < 0 ||
                  len2 > filesize - static_cast<int64_t>(sav.tellg()))
                Rcpp::stop("Invalid length %d in long value labels.", len2);

              std::string lab (static_cast<size_t>(len2), '\0');
              lab = readstringsize(lab, sav, len2);

              // Rcpp::Rcout << val << " : "<< lab << std::endl;

              longv(i) = val;
              longl(i) = lab;
            }

            longv.attr("names") = longl;

            longlabvn.push_back(vn);
            longllist.push_back(longv);

            longllist.attr("names") = longlabvn;
          }

          break;
        }

        case 22:
        {
          // size = 1
          // count = 430

          std::streampos const endt22 = recend;

          while (sav.tellg() < endt22) {

            len = readbin(len, sav, swapit);

            if (len < 0 || len > filesize - static_cast<int64_t>(sav.tellg()))
              Rcpp::stop("Invalid length %d in long missing values.", len);

            std::string vn (static_cast<size_t>(len), '\0');
            vn = readstringsize(vn, sav, len);

            int8_t mv = 0;
            mv = readbin(mv, sav, swapit);

            if (mv < 0)
              Rcpp::stop("Invalid number of long missing values %d.", mv);

            // set size
            Rcpp::CharacterVector longmissing(mv);
            len = readbin(len, sav, swapit); // should be 8

            if (len < 0 || len > filesize - static_cast<int64_t>(sav.tellg()))
              Rcpp::stop("Invalid length %d in long missing values.", len);

            // #nocov start
            if (debug)
              Rcpp::Rcout << tfm::format("  variable %s: %d long string "
                                         "missing values\n", vn, mv);
            // #nocov end

            for (size_t mm = 0; mm < static_cast<size_t>(mv); ++mm) {

              std::string val (static_cast<size_t>(len), '\0');
              val = readstring(val, sav);
              rtrim(val);

              longmissing(mm) = val;
            }

            longmissvn.push_back(vn);
            longmlist.push_back(longmissing);
            longmlist.attr("names") = longmissvn;
          }


          break;
        }

        case 24:// seems like xml? dataview table format
        {
          // sav.seekg(size*count);

          // ignore this
          dataview = readstring(data, sav);

          break;
        }

        default:
        {
          // the record is skipped
          readstring(data, sav);

          Rcpp::warning("Unknown record of subtype %d (%d bytes) in file. "
                        "The record is ignored. Please report this file.",
                        subtyp, static_cast<int32_t>(datasize));

          break;
        }
        }

        // all known subtypes are fully read above. If the declared length
        // differs, continue at the declared end of the record.
        if (sav.tellg() != recend) {
          Rcpp::warning("Record of subtype %d has an unexpected length. "
                          "Continuing at the end of the record.", subtyp);
          sav.seekg(recend);
        }

      }

      if (rtype != 2 && rtype != 3 && rtype != 4 && rtype != 6 && rtype != 7)
        Rcpp::stop("Unknown record type %d. Please report this file.", rtype);

      rtype = readbin(rtype, sav, swapit);

    }


    // #nocov start
    if (debug)
      Rcpp::Rcout << tfm::format("end of header at %d: %d variable records, "
                                 "version %d.%d.%d, compression %d\n",
                                 static_cast<int64_t>(sav.tellg()),
                                 vartype.size(), major,
                                 minor, rev, compr);
    // #nocov end

    // A string variable wider than 8 bytes is followed by one continuation
    // record (type -1) for each additional 8 byte slot. Some writers omit
    // these records, but the data part still contains one slot per
    // continuation record. Add the missing ones, so that the data readers can
    // look up the type of every slot.
    {
      std::vector<int32_t> vartype_full;
      std::vector<std::string> varnames_full;

      size_t const nrec = vartype.size();

      for (size_t i = 0; i < nrec; ++i) {

        vartype_full.push_back(vartype[i]);
        varnames_full.push_back(varnames[i]);

        if (vartype[i] <= 8)
          continue;

        size_t const nslots = static_cast<size_t>((vartype[i] + 7) / 8 - 1);
        size_t have = 0;

        while (have < nslots && i + 1 < nrec && vartype[i + 1] == -1) {
          ++i;
          ++have;
          vartype_full.push_back(vartype[i]);
          varnames_full.push_back(varnames[i]);
        }

        for (; have < nslots; ++have) {
          vartype_full.push_back(-1);
          varnames_full.push_back("");
        }
      }

      vartype  = vartype_full;
      varnames = varnames_full;
    }

    // the long string and long name records separate the entries by a NUL
    // followed by a tab. R strings can not contain NUL.
    longstring.erase(std::remove(longstring.begin(), longstring.end(), '\0'),
                     longstring.end());
    longvarname.erase(std::remove(longvarname.begin(), longvarname.end(), '\0'),
                      longvarname.end());

    // The strings are converted to UTF-8. The encoding is the one given by the
    // user, else the one named in the file, else the one of the character code.
    std::string fileenc;
    if (!noenc) {
      if (!userenc.empty()) {
        fileenc = userenc;
      } else {
        // a specific code page is used as it is. The codes 2 and 3 only say
        // 7 and 8 bit ASCII, there the name of the encoding decides
        std::string const named = canonical_encoding(encoding);
        std::string const coded = charcode_encoding(charcode);

        if (charcode == 2 || charcode == 3 || charcode == 0)
          fileenc = !named.empty() ? named : coded;
        else
          fileenc = !coded.empty() ? coded : named;

        if (fileenc.empty() && charcode != 0)
          Rcpp::warning("Unknown character code %d. Strings are not converted.", charcode);
      }
    }

    TextConverter conv(fileenc);

    doenc = conv.active();
    autoenc = doenc && userenc.empty();
    encStr = fileenc;

    if (doenc) {
      datalabel = conv.text(datalabel);
      filelabel = conv.text(filelabel);

      // the structural bytes of an attribute set ('(', ')', '\'', '/', ':',
      // the line feed) are all below 0x40, so they never occur as a
      // continuation byte of a multi byte encoding. Converting before
      // parsing the structure is therefore safe.
      fileattrs = conv.text(fileattrs);
      varattrs  = conv.text(varattrs);

      varnames  = conv(varnames);
      vallabels = conv(vallabels);

      // the entries are NAME=value pairs. A short name can end in the middle
      // of a character
      std::string* const pairs[2] = {&longstring, &longvarname};

      for (int32_t p = 0; p < 2; ++p) {
        std::vector<std::string> entries = split(*pairs[p], "\t");
        std::string joined;

        for (size_t e = 0; e < entries.size(); ++e) {
          size_t const eq = entries[e].find('=');

          if (e > 0)
            joined += "\t";

          if (eq == std::string::npos)
            joined += conv.text(entries[e]);
          else
            joined += conv.text(entries[e].substr(0, eq)) + "=" +
              conv.text(entries[e].substr(eq + 1));
        }

        *pairs[p] = joined;
      }

      for (R_xlen_t i = 0; i < Label_list.size(); ++i) {
        SEXP const el = Label_list[i];
        Rcpp::CharacterVector nam =
          Rcpp::as<Rcpp::CharacterVector>(Rf_getAttrib(el, R_NamesSymbol));
        Rcpp::CharacterVector nnam = conv(nam);

        if (TYPEOF(el) == STRSXP) {
          Rcpp::CharacterVector nv = conv(Rcpp::CharacterVector(el));
          nv.attr("names") = nnam;
          Label_list[i] = nv;
        } else {
          Rf_setAttrib(el, R_NamesSymbol, nnam);
        }
      }

      for (R_xlen_t i = 0; i < doc.size(); ++i)
        doc[i] = conv(Rcpp::as<Rcpp::CharacterVector>(doc[i]));

      for (R_xlen_t i = 0; i < longllist.size(); ++i) {
        Rcpp::CharacterVector lv = Rcpp::as<Rcpp::CharacterVector>(longllist[i]);
        Rcpp::CharacterVector ln = Rcpp::as<Rcpp::CharacterVector>(lv.attr("names"));
        Rcpp::CharacterVector nv = conv(lv);
        nv.attr("names") = conv(ln);
        longllist[i] = nv;
      }

      for (R_xlen_t i = 0; i < longmlist.size(); ++i)
        longmlist[i] = conv(Rcpp::as<Rcpp::CharacterVector>(longmlist[i]));
    }

    // split. could fail for some locales if encoding is suppressed
    lstr   = split(longstring, "\t", true);
    lvname = split(longvarname, "\t", true);


    // Data Part -------------------------------------------------------------//

    if (rtype != 999)
      Rcpp::stop("Expected data part. Somethings wrong in this file.");

    int32_t unk8=0;
    unk8 = readbin(unk8, sav, swapit); // 0

    // c++ vector to Rcpp Vector
    Rcpp::IntegerVector Vartype = Rcpp::wrap(vartype);
    Rcpp::CharacterVector Varnames = utf8_vector(varnames, doenc);


    // select only numerics or the beginning of strings. This enables
    // reading into fewer columns and reduces the overhead in the R code
    Rcpp::CharacterVector vnam = Varnames[Vartype >= 0];
    Rcpp::IntegerVector vtyp = Vartype[Vartype >= 0];

    // if k is set to be the number of available numerics and string variables
    int32_t kv = static_cast<int32_t>(vnam.size());


    // wrangling around to get the length of the strings
    Rcpp::NumericVector vtyp2 = wrap(vtyp);
    Rcpp::NumericVector res = ceil(vtyp2 / 8);

    // #nocov start
    if (debug)
      Rcpp::Rcout << tfm::format("data at %d: %d cases of %d columns, %s\n",
                                 static_cast<int64_t>(sav.tellg()), n, kv,
                                 is_zsav ? "zlib blocks" :
                                   (cflag == 0 ? "uncompressed" :
                                      "bytecode compressed"));
    // #nocov end

    if (kv == 0)
      Rcpp::stop("The file contains no variables.");

    // 1 for the parts of a very long string that hold their trailing spaces, 2
    // for its last part
    std::vector<uint8_t> keep(static_cast<size_t>(kv), 0);

    {
      std::vector<std::string> lentries = split(longstring, "\t");
      std::vector<std::string> valid;

      for (size_t e = 0; e < lentries.size(); ++e) {
        size_t const eq = lentries[e].find('=');

        if (eq == std::string::npos) {
          valid.push_back(lentries[e]);
          continue;
        }

        std::string const lnam = lentries[e].substr(0, eq);
        int64_t const lwidth = std::atoll(lentries[e].c_str() + eq + 1);
        int64_t const nseg = (lwidth + 251) / 252;

        int32_t pos = -1;
        for (int32_t i = 0; i < kv; ++i) {
          if (Rcpp::as<std::string>(vnam[i]) == lnam) {
            pos = i;
            break;
          }
        }

        // the segments of a very long string are strings of 255 bytes, the last
        // one holds the rest, which can be rounded up to a multiple of 8.
        // Anything else is not a very long string.
        bool ok = pos >= 0 && nseg > 1 && pos + nseg <= kv;

        for (int64_t sg = 0; ok && sg < nseg; ++sg) {
          int32_t const w = vtyp[static_cast<R_xlen_t>(pos + sg)];
          if (sg < nseg - 1) {
            ok = w == 255;
          } else {
            int32_t const rest = static_cast<int32_t>(lwidth - 252 * (nseg - 1));
            ok = w >= rest && w <= (rest + 7) / 8 * 8;
          }
        }

        if (!ok) {
          // #nocov start
          if (debug)
            Rcpp::Rcout << "long string entry: " << lentries[e] << " (width "
                        << lwidth << ", " << nseg << " segments, variable "
                        << "index " << pos << ")" << std::endl;
          // #nocov end
          if (pos >= 0)
            Rcpp::warning("The very long string %s does not match the variables "
                          "of the file. It is not joined.", lnam.c_str());
          continue;
        }

        valid.push_back(lentries[e]);

        for (int64_t sg = 0; sg < nseg - 1; ++sg)
          keep[static_cast<size_t>(pos + sg)] = 1;

        keep[static_cast<size_t>(pos + nseg - 1)] = 2;
      }

      lstr = valid;
    }

    SavColumns cols;
    cols.kv = kv;
    cols.lowest = lowest;
    cols.highest = highest;
    cols.bias = bias;
    for (int32_t i = 0; i < kv; ++i) {
      cols.width.push_back(vtyp[i]);
      cols.pieces.push_back(static_cast<int32_t>(res[i]));
    }
    cols.keep = keep;

    Recoder rec = conv.recoder();
    int64_t replaced = 0;

    Rcpp::List df;

    std::vector<ZBlock> zblocks;
    if (is_zsav)
      zblocks = read_sav_zblocks(sav, swapit, debug);

    ByteSource src = is_zsav ? ByteSource(sav, zblocks) : ByteSource(sav);

    if (n < 0) {
      n = read_sav_rows(src, swapit, cflag, INT64_MAX, cols, rec, replaced);
      src.rewind();
    }

    // The data part needs at least one byte per value if compressed and
    // 8 bytes otherwise.
    if (n > 0) {
      double slots = 0.0;
      for (int32_t i = 0; i < kv; ++i)
        slots += (vtyp[i] == 0) ? 1.0 : res[i];

      double const minbytes = (cflag == 1 || cflag == 2) ? 1.0 : 8.0;

      if (static_cast<double>(n) * slots * minbytes >
          static_cast<double>(src.total()))
        Rcpp::stop("The file contains less data than expected from the "
                     "number of cases (%d).", n);
    }

    // the variables and rows that are read
    if (selfields.size() > 0) {
      cols.sel.assign(static_cast<size_t>(kv), 0);
      for (R_xlen_t i = 0; i < selfields.size(); ++i) {
        if (selfields[i] >= 0 && selfields[i] < kv)
          cols.sel[static_cast<size_t>(selfields[i])] = 1;
      }
    }

    int64_t nout = n;

    if (selrows.size() > 0) {
      cols.rowsel = true;
      for (R_xlen_t i = 0; i < selrows.size(); ++i) {
        if (selrows[i] >= 0 && selrows[i] < static_cast<double>(n))
          cols.rows.push_back(static_cast<int64_t>(selrows[i]));
      }
      nout = static_cast<int64_t>(cols.rows.size());
    }

    df = Rcpp::List(kv);
    for (int32_t i = 0; i < kv; ++i)
    {
      if (vtyp[i] == 0) {
        Rcpp::NumericVector num(Rcpp::no_init(nout));
        std::fill(num.begin(), num.end(), NA_REAL);
        SET_VECTOR_ELT(df, i, num);
      } else {
        SET_VECTOR_ELT(df, i, Rcpp::CharacterVector(Rcpp::no_init(nout)));
      }
      cols.col.push_back(VECTOR_ELT(df, i));
    }

    if (nout > 0) {
      int64_t const got = read_sav_rows(src, swapit, cflag, nout, cols, rec, replaced);

      if (got < nout) {
        Rcpp::warning("The file contains %d of %d cases.", got, nout);

        for (int32_t i = 0; i < kv; ++i) {
          for (int64_t r = got; r < nout; ++r) {
            if (vtyp[i] == 0)
              REAL(cols.col[static_cast<size_t>(i)])[r] = NA_REAL;
            else
              SET_STRING_ELT(cols.col[static_cast<size_t>(i)], r, NA_STRING);
          }
        }
      }
    }

    // close file
    sav.close();

    replaced += conv.replaced;
    if (replaced > 0)
      Rcpp::warning("%d strings contained bytes not valid in %s, these were replaced.",
                    static_cast<int>(replaced), fileenc.c_str());

    // encodings without a table are converted by R
    if (conv.by_iconv() && nout > 0) {

      // the segments of a very long string are cut at a number of bytes, so a
      // multibyte character can be split. The segments are joined into the
      // first one before the conversion, the others become empty strings
      for (size_t first = 0; first < static_cast<size_t>(kv); ++first) {
        if (keep[first] != 1)
          continue;

        size_t last = first;
        while (last < static_cast<size_t>(kv) && keep[last] != 2)
          ++last;

        bool all = last < static_cast<size_t>(kv);
        for (size_t sg = first; all && sg <= last; ++sg)
          all = cols.sel.empty() || cols.sel[sg] != 0;

        if (all) {
          Rcpp::CharacterVector head(VECTOR_ELT(df, static_cast<int>(first)));
          for (R_xlen_t row = 0; row < head.size(); ++row) {
            if (head[row] == NA_STRING)
              continue;
            std::string joined(CHAR(head[row]));
            for (size_t sg = first + 1; sg <= last; ++sg) {
              Rcpp::CharacterVector part(VECTOR_ELT(df, static_cast<int>(sg)));
              if (part[row] != NA_STRING)
                joined += CHAR(part[row]);
              part[row] = "";
            }
            head[row] = joined;
          }
        }
        first = last;
      }

      for (int32_t i = 0; i < kv; ++i) {
        if (vtyp[i] > 0 && (cols.sel.empty() || cols.sel[static_cast<size_t>(i)] != 0))
          SET_VECTOR_ELT(df, i, conv(Rcpp::CharacterVector(VECTOR_ELT(df, i))));
      }
    }

    // 3. Create a data.frame
    R_xlen_t nrows = Rf_length(df[0]);
    df.attr("row.names") = Rcpp::IntegerVector::create(NA_INTEGER, nrows);
    df.attr("names") = vnam;
    df.attr("class") = "data.frame";


    // #nocov start
    if (debug)
      Rcpp::Rcout << tfm::format("end of data: %d cases read\n", nrows);
    // #nocov end

    // close file
    sav.close();


    df.attr("datalabel") = utf8_scalar(datalabel, doenc);
    df.attr("datestamp") = datestamp;
    df.attr("timestamp") = timestamp;
    df.attr("filelabel") = utf8_scalar(filelabel, doenc);
    df.attr("vallabels") = utf8_vector(vallabels, doenc);
    df.attr("varnames") = Varnames;
    df.attr("vartypes") = Vartype;
    df.attr("vtype") = vtyp;
    df.attr("varmat") = varlist;
    df.attr("disppar") = disppar;
    df.attr("missings") = missings;
    df.attr("label") = Label_list;
    df.attr("haslabel") = haslabel;
    df.attr("longstring") = utf8_vector(lstr, doenc);
    df.attr("longvarname") = utf8_vector(lvname, doenc);
    df.attr("longmissing") = longmlist;
    df.attr("longlabel") = longllist;
    df.attr("cflag") = cflag;
    df.attr("res") = res;
    df.attr("endian") = endian;
    df.attr("compression") = compr;
    df.attr("doc") = doc;

    {
      size_t fapos = 0;
      df.attr("fileattrs") = parse_attribute_set(fileattrs, fapos, doenc);
    }

    {
      std::unordered_set<std::string> upperValidNames;
      for (int32_t i = 0; i < kv; ++i) {
        std::string nam = Rcpp::as<std::string>(vnam[i]);
        for (char &c : nam)
          if (c >= 'a' && c <= 'z')
            c = static_cast<char>(c - 'a' + 'A');
        upperValidNames.insert(nam);
      }

      df.attr("varattrs") = parse_variable_attributes(varattrs, upperValidNames,
                                                      doenc);
    }

    df.attr("charcode") = charcode;
    df.attr("encoding") = encoding;
    df.attr("encStr") = encStr;
    df.attr("ownEnc") = ownEnc;
    df.attr("doenc") = doenc;
    df.attr("autoenc") = autoenc;
    df.attr("swapit") = swapit;
    df.attr("totals") = totals;
    df.attr("dataview") = dataview;
    df.attr("extraproduct") = extraproduct;


    return(df);

  } else {
    // #nocov start
    return (-1);
    // #nocov end
  }
}

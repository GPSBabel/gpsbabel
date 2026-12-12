/*
    Utilities for parsing Character Separated Value files (CSV)

    Copyright (C) 2002 Alex Mottram (geo_alexm at cox-internet.com)
    Copyright (C) 2002-2014 Robert Lipe, robertlipe+source@gpsbabel.org

    This program is free software; you can redistribute it and/or modify
    it under the terms of the GNU General Public License as published by
    the Free Software Foundation; either version 2 of the License, or
    (at your option) any later version.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details.

    You should have received a copy of the GNU General Public License
    along with this program; if not, write to the Free Software
    Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA  02110-1301, USA.

 */

#include "csv_util.h"

#include <algorithm>                   // for remove_if, replace
#include <cctype>                      // for isspace
#include <cmath>                       // for fabs
#include <cstdarg>                     // for va_start, va_end, va_list
#include <cstdio>                      // for vsnprintf
#include <cstdlib>                     // for strtod
#include <cstring>                     // for strlen, strchr, strncmp, strcmp, memmove, strcpy, strcspn, strncpy
#include <string_view>                 // for string_view
#include <vector>                      // for vector

#include "defs.h"
#include "src/core/gbtypes.h"          // for gb::string

static gb::string gb_string_asprintf(const char* fmt, ...) {
  va_list args;
  va_start(args, fmt);
  va_list args_copy;
  va_copy(args_copy, args);
  const int len = vsnprintf(nullptr, 0, fmt, args_copy);
  va_end(args_copy);
  if (len <= 0) {
    va_end(args);
    return gb::string();
  }
  std::vector<char> buf(static_cast<size_t>(len) + 1);
  vsnprintf(buf.data(), buf.size(), fmt, args);
  va_end(args);
  return gb::string(buf.data(), static_cast<size_t>(len));
}

static gb::string replace_all(gb::string text, const gb::string& find, const gb::string& rep) {
  if (find.empty()) return text;
  size_t pos = 0;
  while ((pos = text.find(find, pos)) != gb::string::npos) {
    text = text.replace(pos, find.length(), rep);
    pos += rep.length();
  }
  return text;
}

#include "csv_util.h"
#include "src/core/logging.h"  // for Warning


/*********************************************************************/
/* csv_stringclean() - remove any unwanted characters from string.   */
/*                     returns copy of string.                       */
/*     usage: p = csv_stringclean(stringtoclean, "&,\"")             */
/*            (strip out ampersands, commas, and quotes.             */
/*********************************************************************/
gb::string
csv_stringclean(const gb::string& source, const gb::string& to_nuke)
{
  gb::string r = source;
  if (!to_nuke.empty()) {
    auto isNukeable = [&to_nuke](char ch)->bool {
        return (to_nuke.find(ch) != gb::string::npos);
    };
    r.erase(std::remove_if(r.begin(), r.end(), isNukeable), r.end());
  }
  return r;
}

// csv_stringtrim() - trim whitespace and leading and trailing
//                    enclosures (quotes)
//                    returns a copy of the modified string
//    usage: p = csv_stringtrim(string, "\"", 0)
gb::string
csv_stringtrim(const gb::string& string, const gb::string& enclosure, int strip_max)
{
  if (string.empty()) {
    return string;
  }

  int elen = enclosure.size();

  /* trim off leading and trailing whitespace */
  gb::string retval = string.trimmed();

  /* if no maximum strippage, assign a reasonable value to max */
  if (strip_max == 0) {
    strip_max = 9999;
  }

  /* if we have enclosures, skip past them in pairs */
  if (elen > 0) {
    int stripped = 0;
    while (
      (stripped < strip_max) &&
      (retval.size() >= (size_t)(elen * 2)) &&
      (retval.starts_with(enclosure)) &&
      (retval.ends_with(enclosure))) {
      retval = retval.substr(elen, retval.size() - (elen * 2));
      stripped++;
    }
  }

  return retval;
}

// RFC4180 method, but we don't handle line breaks within a field.
// for enclosure = "
// make str = blank into nothing
// make str = foo into "foo"
// make str = foo"bar into "foo""bar"
// No, that doesn't seem obvious to me, either...

gb::string
csv_enquote(const gb::string& str, const gb::string& enclosure)
{
  gb::string retval = str;
  if (!enclosure.empty()) {
    retval = enclosure + replace_all(retval, enclosure, enclosure + enclosure) + enclosure;
  }
  return retval;
}

// RFC4180 method, but we don't handle line breaks within a field,
// and we strip spaces from the ends.
// csv_dequote() - trim whitespace, leading and trailing
//                 enclosures (quotes), and de-escape
//                 internal enclosures.
//    usage: p = csv_dequote(string, "\"")
gb::string
csv_dequote(const gb::string& string, const gb::string& enclosure)
{
  if (string.empty()) {
    return string;
  }

  int elen = enclosure.size();

  /* trim off leading and trailing whitespace */
  gb::string retval = string.trimmed();

  if (elen > 0) {
    /* If the string is enclosed in enclosures */
    if (retval.starts_with(enclosure) && retval.ends_with(enclosure)) {
      /* strip the enclosures */
      retval = retval.substr(elen, retval.size() - (elen * 2));
      /* replace any contained escaped enclosures */
      retval = retval = replace_all(retval, enclosure + enclosure, enclosure);
    }
  }

  return retval;
}

/*****************************************************************************/
/* csv_linesplit() - extract data fields from a delimited string. designed   */
/*                   to handle quoted and delimited data within quotes.      */
/*    usage: p = csv_lineparse(string, ",", "\"", line)                      */
/*****************************************************************************/
std::vector<gb::string>
csv_linesplit(const gb::string& string, const gb::string& delimited_by,
              const gb::string& enclosed_in, const int line_no, CsvQuoteMethod method,
              bool* delimiter_detected)
{
  std::vector<gb::string> retval;

  const bool hyper_whitespace_delimiter = delimited_by == "\\w";

  /*
   * This is tacky.  Our "csv" format is actually "commaspace" format.
   * Changing that causes unwanted churn, but it also makes "real"
   * comma separated data (such as likely to be produced by Excel, etc.)
   * unreadable.   So we silently change it here on a read and let the
   * whitespace eater consume the space.
   */
  gb::string delimiter = delimited_by;
  bool delimiter_seen = false;
  if (delimited_by == ", ") {
    delimiter = ",";
  }

  /* length of delimiters and enclosures */
  int dlen = 0;
  if ((!delimiter.empty()) && (!hyper_whitespace_delimiter)) {
    dlen = delimiter.size();
  }
  int elen = enclosed_in.size();

  int p = 0;
  bool endofline = false;
  while (!endofline) {
    bool efound = false;
    bool dfound = false;
    bool enclosed = false;

    /* the beginning of the string we start with (this pass) */
    const int sp = p;

    while (p < (int)string.size() && !dfound) {
      if ((elen > 0) && string.substr(p).starts_with(enclosed_in)) {
        efound = true;
        p += elen;
        enclosed = !enclosed;
        continue;
      }

      if (!enclosed) {
        if ((dlen > 0) && string.substr(p).starts_with(delimiter)) {
          dfound = true;
          delimiter_seen = true;
        } else if (hyper_whitespace_delimiter && std::isspace((unsigned char)string.at(p))) {
          dfound = true;
          delimiter_seen = true;
          while ((p < (int)string.size()) && std::isspace((unsigned char)string.at(p))) {
            p++;
          }
        } else {
          p++;
        }
      } else {
        p++;
      }
    }

    gb::string value = string.substr(sp, p - sp);

    if (efound) {
      if (method == CsvQuoteMethod::rfc4180) {
        value = csv_dequote(value, enclosed_in);
      } else {
        value = csv_stringtrim(value, enclosed_in, 0);
      }
    }

    if (dfound) {
      /* skip over the delimiter */
      p += dlen;
    } else {
      endofline = true;
    }

    if (enclosed) {
      Warning() <<
              "Warning- Unbalanced Field Enclosures" <<
              enclosed_in <<
              "on line" <<
              line_no;
    }

    retval.push_back(value);

  }
  if (delimiter_detected != nullptr) {
    *delimiter_detected = delimiter_seen;
  }
  return retval;
}
/*****************************************************************************/
/* dec_to_intdeg() - convert decimal degrees to integer degreees             */
/*    usage: i = dec_to_intdeg(31.1234);                                     */
/*****************************************************************************/
int
dec_to_intdeg(const double d)
{
  int ideg = 0;

  if (d >= 0) {
    ideg = (2147483647) - (d * 8388608);
  } else {
    ideg = (2147483647) - (fabs(d) * 8388608) + 1;
  }

  return(ideg);
}

/*****************************************************************************/
/* intdeg_to_dec() - convert integer degrees to decimal degreees             */
/*    usage: lat = dec_to_intdeg(ilat);                                      */
/*****************************************************************************/
double
intdeg_to_dec(const int ideg)
{
  double d;

  if (ideg >= 0) {
    d = ((2147483647) - ideg) / 8388608.0;
  } else {
    d = ((-2147483647-1) + ideg) / 8388608.0;
  }

  return(d);
}

/*****************************************************************************/
/* decdir_to_dec() - convert a decimal/direction value into pure decimal.    */
/* usage: lat = decdir_to_dec("W90.1234");                                   */
/*        lat = decdir_to_dec("30.1234N");                                  */
/*****************************************************************************/
double
decdir_to_dec(const char* decdir)
{
  char* p;
  int sign = 0;

  const char* cp = &decdir[0];

  if ((*cp == 'W') || (*cp == 'S')) {
    sign = -1;
  } else if ((*cp == 'N') || (*cp == 'E')) {
    sign = 1;
  }

  double rval = sign ? strtod(&decdir[1], &p) : strtod(&decdir[0], &p);

  if (sign == 0) {
    if ((*p == 'W') || (*p == 'S')) {
      sign = -1;
    } else if ((*p == 'N') || (*p == 'E')) {
      sign = 1;
    }
  }

  return(rval * sign);
}

/*****************************************************************************/
/* ddmmdir_to_degrees() - convert ddmm/direction value into degrees          */
/* usage: lat = ddmmdir_to_degrees("W90.1234");                              */
/*        lat = ddmmdir_to_degrees("30.1234N");                              */
/*****************************************************************************/
double
ddmmdir_to_degrees(const char* ddmmdir)
{
  // if not N or E, prepend a '-' to ddmm2degrees input
  // see XT_LAT_NMEA which handles ddmm directly
  if (strchr(ddmmdir, 'W') || strchr(ddmmdir, 'S')) {
    return ddmm2degrees(- strtod(ddmmdir, nullptr));
  }
  return ddmm2degrees(strtod(ddmmdir, nullptr));

}

/*****************************************************************************
 * human_to_dec() - convert a "human-readable" lat and/or lon to decimal
 * usage: human_to_dec( "N 41° 09.12′ W 085° 09.36′", &lat, &lon );
 *        human_to_dec( "41 9 5.652 N", &lat, &lon );
 *
 *        which: 0-no preference    1-prefer lat    2-prefer lon
 *****************************************************************************/

void
human_to_dec(const gb::string& instr, double* outlat, double* outlon, int which, int line_no)
{
  double unk[3] = {999,999,999};
  double lat[3] = {999,999,999};
  double lon[3] = {999,999,999};
  int    latsign = 0;
  int    lonsign = 0;
  int    unksign = 1;

  double* numres = unk;
  int numind = 0;

  // Allow comma as decimal separator.
  gb::string inbytes = instr;
  for(char& c : inbytes) if(c==',') c='.';
  const char* cur = inbytes.c_str();

  while (cur && *cur) {
    switch (*cur) {
    case 'n':
    case 's':
    case 'N':
    case 'S':
      if (unk[0] != 999) {
        numind = 0;
        numres = unk;
        lat[0] = unk[0];
        lat[1] = unk[1];
        lat[2] = unk[2];
        unk[0] = unk[1] = unk[2] = 999;
      } else {
        numres = lat;
        numind = 0;
        lat[0] = lat[1] = lat[2] = 999;
      }

      if (*cur == 'n' || *cur == 'N') {
        latsign = 1;
      } else {
        latsign = -1;
      }
      cur++;
      break;
    case 'w':
    case 'e':
    case 'W':
    case 'E':
      if (unk[0] != 999) {
        numind = 0;
        numres = unk;
        lon[0] = unk[0];
        lon[1] = unk[1];
        lon[2] = unk[2];
        unk[0] = unk[1] = unk[2] = 999;
      } else {
        numres = lon;
        numind = 0;
        lon[0] = lon[1] = lon[2] = 999;
      }

      if (*cur == 'e' || *cur == 'E') {
        lonsign = 1;
      } else {
        lonsign = -1;
      }
      cur++;
      break;
    case '1':
    case '2':
    case '3':
    case '4':
    case '5':
    case '6':
    case '7':
    case '8':
    case '9':
    case '0':
    case '.':
      char* end;
      numres[numind] = strtod(cur, &end);
      if (cur == end) {
        // subject sequence empty or does not have the expected form, .e.g ".a"
        // no conversion was performed, zero was returned.
        // prevent an infinite loop, use the zero result.
        Warning() << "Treating malformed input as zero when attempting to parse human readable latitude/longitude on line" << line_no << instr;
        end++;
      }
      cur = end;
      break;
    case '-':
      unksign = -1;
      cur++;
      break;
    default:
      if (numres[numind] != 999) {
        numind++;
        if (numind > 2) {
          numres = unk;
          numind = 0;
        }
      }
      cur++;
      break;
    }
  }

  if (lat[0] == 999 && lon[0] == 999) {
    if (which == 1) {
      lat[0] = unk[0];
      lat[1] = unk[1];
      lat[2] = unk[2];
      latsign = unksign;
    } else if (which == 2) {
      lon[0] = unk[0];
      lon[1] = unk[1];
      lon[2] = unk[2];
      lonsign = unksign;
    }
  }

  if (outlat) {
    if (lat[0] != 999) {
      *outlat = lat[0];
    }
    if (lat[1] != 999) {
      *outlat += lat[1]/60.0;
    }
    if (lat[2] != 999) {
      *outlat += lat[2]/3600.0;
    }
    if (*outlat > 360) {
      *outlat = ddmm2degrees(*outlat);  /* NMEA style */
    }
    if (latsign) {
      *outlat *= latsign;
    }
  }
  if (outlon) {
    if (lon[0] != 999) {
      *outlon = lon[0];
    }
    if (lon[1] != 999) {
      *outlon += lon[1]/60.0;
    }
    if (lon[2] != 999) {
      *outlon += lon[2]/3600.0;
    }
    if (*outlon > 360) {
      *outlon = ddmm2degrees(*outlon);  /* NMEA style */
    }
    if (lonsign) {
      *outlon *= lonsign;
    }
  }
}

/*
 * dec_to_human - convert decimal degrees to human readable
 *
 * The format string is a template in the ddmm dialect: a printf format
 * string whose conversions name the parts of a coordinate instead of
 * arguments.  A '%c' prints the direction character, the integer
 * conversions print the degrees and the minutes, and the floating point
 * conversions print the seconds.  "%%" prints a percent sign.
 *
 * The dialect has no string to print, so it has no '%s'.  It has no
 * argument list to take a width from, so it has no '*'.  A length
 * modifier that asks for a type wider than the value we print would read
 * past the argument, so it is refused.  See the T3.9 entry in
 * BALANCE_SHEET.md.
 *
 * ddmm_format_is_valid() is the one place these rules live, so that a
 * style file is rejected while it is being read rather than part way
 * through writing a file.
 */

// The conversions the ddmm dialect knows about.  It is printf without the
// string conversion, because there is no string to print.
static bool ddmm_conversion_is_sane(char c)
{
  return c != 's' && gb::string::printf_conversion_is_sane(c);
}

// Does the length modifier agree with the type of the value we print?
//
// The integer conversions print an int, the floating point conversions
// print a double, and '%c' prints a char.
static bool ddmm_length_is_sane(char conversion, std::string_view length)
{
  switch (conversion) {
  case 'd': case 'i': case 'o': case 'u': case 'x': case 'X':
    // 'h' and 'hh' ask for a short, which an int satisfies.
    return length.empty() || length == "h" || length == "hh";
  case 'f': case 'F': case 'e': case 'E': case 'g': case 'G':
  case 'a': case 'A':
    // 'l' has no effect on a floating point conversion.  'L' would ask
    // for a long double.
    return length.empty() || length == "l";
  case 'c':
    return length.empty();
  default:
    return false;
  }
}

bool
ddmm_format_is_valid(std::string_view format, std::string* reason)
{
  size_t pos = 0;
  int numeric_conversions = 0;
  while (pos < format.size()) {
    const size_t percent = format.find('%', pos);
    if (percent == std::string_view::npos) {
      break;
    }
    gb::string::printf_spec spec;
    if (!gb::string::parse_printf_spec(format, percent, &spec)) {
      pos = percent + 1;  // a '%' that introduces nothing at all
      continue;
    }
    pos = spec.end;

    if (spec.literal_percent) {
      continue;
    }
    if (!ddmm_conversion_is_sane(spec.conversion)) {
      if (reason != nullptr) {
        *reason = std::string("uses the conversion '") + spec.conversion +
                  "', which cannot mean anything here";
      }
      return false;
    }
    if (spec.stars != 0) {
      if (reason != nullptr) {
        *reason = "takes a width or a precision from an argument list";
      }
      return false;
    }
    if (!ddmm_length_is_sane(spec.conversion, spec.length)) {
      if (reason != nullptr) {
        *reason = "has a length modifier that does not match the value it prints";
      }
      return false;
    }
    if (spec.conversion != 'c' && ++numeric_conversions > 3) {
      if (reason != nullptr) {
        *reason = "asks for more values than a coordinate has parts";
      }
      return false;
    }
  }
  return true;
}

gb::string
dec_to_human(std::string_view format, std::string_view dirs, double val)
{
  std::string reason;
  if (!ddmm_format_is_valid(format, &reason)) {
    gbFatal(FatalMsg() << "A human readable coordinate format" <<
          (reason + ":") << format);
  }

  int  index = 0;
  int  intvals[3] = {0,0,0};
  double  dblvals[3] = {0,0,0};

  int sign = (val < 0) ? 0 : 1;

  dblvals[0] = fabs(val);
  intvals[0] = (int)dblvals[0];
  dblvals[1] = 60*(dblvals[0]-intvals[0]);
  intvals[1] = (int)dblvals[1];
  dblvals[2] = 60*(dblvals[1]-intvals[1]);
  intvals[2] = (int)dblvals[2];

  char dir_char = (sign < static_cast<int>(dirs.size())) ? dirs[sign] : '\0';

  gb::string buff;
  size_t pos = 0;
  while (pos < format.size()) {
    const size_t percent = format.find('%', pos);
    if (percent == std::string_view::npos) {
      buff += format.substr(pos);
      break;
    }
    buff += format.substr(pos, percent - pos);

    gb::string::printf_spec spec;
    if (!gb::string::parse_printf_spec(format, percent, &spec)) {
      // A '%' that introduces nothing at all.  printf ignores it, and so
      // do we.
      buff += '%';
      pos = percent + 1;
      continue;
    }
    pos = spec.end;

    if (spec.literal_percent) {
      buff += '%';
      continue;
    }

    const std::string subformat(format.substr(percent, spec.end - percent));
    switch (spec.conversion) {
    case 'c':
      buff += gb_string_asprintf(subformat.c_str(), dir_char);
      break;
    case 'd':
    case 'i':
    case 'o':
    case 'u':
    case 'x':
    case 'X':
      if (index > 2) {
        gbFatal("too many format specifiers\n");
      }
      buff += gb_string_asprintf(subformat.c_str(), intvals[index]);
      index++;
      break;
    case 'e':
    case 'E':
    case 'f':
    case 'F':
    case 'g':
    case 'G':
    case 'a':
    case 'A':
      if (index > 2) {
        gbFatal("too many format specifiers\n");
      }
      buff += gb_string_asprintf(subformat.c_str(), dblvals[index]);
      index++;
      break;
    default:
      gbFatal("invalid format specifier\n");
      break;
    }
  }

  return buff;
}

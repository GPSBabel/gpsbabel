/*
    XCSV - X Character Separated Values (.???)

    A hopefully not too feeble attempt at parsing whatever separated values
    files into the waypoint structure and back out again.  This is a config-
    file wrapper around csv_util.c.

    Copyright (C) 2002 Alex Mottram (geo_alexm at cox-internet.com)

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

#include "xcsv.h"

#include <charconv>
#include <cmath>                   // for fabs, pow, lround
#include <cstdint>                 // for uint32_t
#include <cstdio>                  // for snprintf, sscanf
#include <cstdlib>                 // for strtod
#include <cstring>                 // for strlen, strncmp, strcmp
#include <ctime>                   // for gmtime, localtime, time_t, mktime, strftime
#include <optional>                // for optional
#include <utility>                 // for as_const



#include "defs.h"
#include "csv_util.h"              // for csv_stringtrim, dec_to_human, csv_stringclean, human_to_dec, ddmmdir_to_degrees, dec_to_intdeg, decdir_to_dec, intdeg_to_dec, csv_linesplit
#include "formspec.h"              // for FormatSpecificDataList
#include "garmin_fs.h"             // for garmin_fs_t
#include "geocache.h"              // for Geocache, Geocache::status_t, Geoc...
#include "grtcirc.h"               // for RAD, gcdist, radtometers
#include "jeeps/gpsmath.h"         // for GPS_Math_WGS84_To_UTM_EN, GPS_Lookup_Datum_Index, GPS_Math_Known_Datum_To_WGS84_M, GPS_Math_UTM_EN_To_Known_Datum, GPS_Math_WGS84_To_Known_Datum_M, GPS_Math_WGS84_To_UKOSMap_H
#include "jeeps/gpsport.h"         // for int32
#include "session.h"               // for session_t
#include "src/core/logging.h"      // for FatalMsg
#include "src/core/textstream.h"   // for TextStream
#include "strptime.h"              // for strptime


const std::unordered_map<gb::string, XcsvStyle::xcsv_token_info> XcsvStyle::xcsv_tokens {
  { "ALT_FEET", { XT_ALT_FEET, 1 } },
  { "ALT_METERS", { XT_ALT_METERS, 1 } },
  { "ANYNAME", { XT_ANYNAME, 1 } },
  { "CADENCE", { XT_CADENCE, 1 } },
  { "CITY", { XT_CITY, 1 } },
  { "CONSTANT", { XT_CONSTANT, 1 } },
  { "COUNTRY", { XT_COUNTRY, 1 } },
  { "DESCRIPTION", { XT_DESCRIPTION, 1 } },
  { "EMAIL", { XT_EMAIL, 1 } },
  { "EXCEL_TIME", { XT_EXCEL_TIME, 1 } },
  { "FACILITY", { XT_FACILITY, 1 } },
  { "FILENAME", { XT_FILENAME, 1 } },
  { "FORMAT", { XT_FORMAT, 1 } },
  { "GEOCACHE_CONTAINER", { XT_GEOCACHE_CONTAINER, 1 } },
  { "GEOCACHE_DIFF", { XT_GEOCACHE_DIFF, 1 } },
  { "GEOCACHE_HINT", { XT_GEOCACHE_HINT, 1 } },
  { "GEOCACHE_ISARCHIVED", { XT_GEOCACHE_ISARCHIVED, 1 } },
  { "GEOCACHE_ISAVAILABLE", { XT_GEOCACHE_ISAVAILABLE, 1 } },
  { "GEOCACHE_LAST_FOUND", { XT_GEOCACHE_LAST_FOUND, 1 } },
  { "GEOCACHE_PLACER", { XT_GEOCACHE_PLACER, 1 } },
  { "GEOCACHE_TERR", { XT_GEOCACHE_TERR, 1 } },
  { "GEOCACHE_TYPE", { XT_GEOCACHE_TYPE, 1 } },
  { "GMT_TIME", { XT_GMT_TIME, -1 } },
  { "GPS_FIX", { XT_GPS_FIX, 1 } },
  { "GPS_HDOP", { XT_GPS_HDOP, 1 } },
  { "GPS_PDOP", { XT_GPS_PDOP, 1 } },
  { "GPS_SAT", { XT_GPS_SAT, 1 } },
  { "GPS_VDOP", { XT_GPS_VDOP, 1 } },
  { "HEART_RATE", { XT_HEART_RATE, 1 } },
  { "ICON_DESCR", { XT_ICON_DESCR, 1 } },
  { "IGNORE", { XT_IGNORE, 1 } },
  { "INDEX", { XT_INDEX, 1 } },
  { "ISO_TIME", { XT_ISO_TIME, -1 } },
  { "ISO_TIME_MS", { XT_ISO_TIME_MS, -1 } },
  { "LATLON_HUMAN_READABLE", { XT_LATLON_HUMAN_READABLE, -1 } },
  { "LAT_DDMMDIR", { XT_LAT_DDMMDIR, -1 } },
  { "LAT_DECIMAL", { XT_LAT_DECIMAL, 1 } },
  { "LAT_DECIMALDIR", { XT_LAT_DECIMALDIR, 2 } },
  { "LAT_DIR", { XT_LAT_DIR, 1 } },
  { "LAT_DIRDECIMAL", { XT_LAT_DIRDECIMAL, 2 } },
  { "LAT_HUMAN_READABLE", { XT_LAT_HUMAN_READABLE, -1 } },
  { "LAT_INT32DEG", { XT_LAT_INT32DEG, 1 } },
  { "LAT_NMEA", { XT_LAT_NMEA, 1 } },
  { "LOCAL_TIME", { XT_LOCAL_TIME, -1 } },
  { "LON_DDMMDIR", { XT_LON_DDMMDIR, -1 } },
  { "LON_DECIMAL", { XT_LON_DECIMAL, 1 } },
  { "LON_DECIMALDIR", { XT_LON_DECIMALDIR, 2 } },
  { "LON_DIR", { XT_LON_DIR, 1 } },
  { "LON_DIRDECIMAL", { XT_LON_DIRDECIMAL, 2 } },
  { "LON_HUMAN_READABLE", { XT_LON_HUMAN_READABLE, -1 } },
  { "LON_INT32DEG", { XT_LON_INT32DEG, 1 } },
  { "LON_NMEA", { XT_LON_NMEA, 1 } },
  { "MAP_EN_BNG", { XT_MAP_EN_BNG, 3 } },
  { "NET_TIME", { XT_NET_TIME, -1 } },
  { "NOTES", { XT_NOTES, 1 } },
  { "PATH_COURSE", { XT_PATH_COURSE, 1 } },
  { "PATH_DISTANCE_KM", { XT_PATH_DISTANCE_KM, 1 } },
  { "PATH_DISTANCE_METERS", { XT_PATH_DISTANCE_METERS, 1 } },
  { "PATH_DISTANCE_MILES", { XT_PATH_DISTANCE_MILES, 1 } },
  { "PATH_DISTANCE_NAUTICAL_MILES", { XT_PATH_DISTANCE_NAUTICAL_MILES, 1 } },
  { "PATH_SPEED", { XT_PATH_SPEED, 1 } },
  { "PATH_SPEED_KNOTS", { XT_PATH_SPEED_KNOTS, 1 } },
  { "PATH_SPEED_KPH", { XT_PATH_SPEED_KPH, 1 } },
  { "PATH_SPEED_MPH", { XT_PATH_SPEED_MPH, 1 } },
  { "PHONE_NR", { XT_PHONE_NR, 1 } },
  { "POSTAL_CODE", { XT_POSTAL_CODE, 1 } },
  { "POWER", { XT_POWER, 1 } },
  { "ROUTE_NAME", { XT_ROUTE_NAME, 1 } },
  { "SHORTNAME", { XT_SHORTNAME, 1 } },
  { "STATE", { XT_STATE, 1 } },
  { "STREET_ADDR", { XT_STREET_ADDR, 1 } },
  { "TEMPERATURE", { XT_TEMPERATURE, 1 } },
  { "TEMPERATURE_F", { XT_TEMPERATURE_F, 1 } },
  { "TIMET_TIME", { XT_TIMET_TIME, 1 } },
  { "TIMET_TIME_MS", { XT_TIMET_TIME_MS, 1 } },
  { "TRACK_NAME", { XT_TRACK_NAME, 1 } },
  { "TRACK_NEW", { XT_TRACK_NEW, 1 } },
  { "URL", { XT_URL, 1 } },
  { "URL_LINK_TEXT", { XT_URL_LINK_TEXT, 1 } },
  { "UTM", { XT_UTM, 1 } },
  { "UTM_EASTING", { XT_UTM_EASTING, 1 } },
  { "UTM_NORTHING", { XT_UTM_NORTHING, 1 } },
  { "UTM_ZONE", { XT_UTM_ZONE, 1 } },
  { "UTM_ZONEC", { XT_UTM_ZONEC, 1 } },
  { "UTM_ZONEF", { XT_UTM_ZONEF, 1 } },
  { "YYYYMMDD_TIME", { XT_YYYYMMDD_TIME, 1 } }
};

/* a table of config file constants mapped to chars */
const std::unordered_map<gb::string, gb::string> XcsvStyle::xcsv_char_table {
  { "COMMA",		"," 	},
  { "COMMASPACE",		", " 	},
  { "SINGLEQUOTE",	"'"	},
  { "DOUBLEQUOTE",	"\""	},
  { "COLON",		":"	},
  { "SEMICOLON",		";"	},
  { "NEWLINE",		"\n"	},
  { "CR",			"\r"	},
  { "CRNEWLINE",  	"\r\n"	},
  { "TAB",  		"\t"	},
  { "SPACE",  		" "	},
  { "HASH",  		"#"	},
  { "WHITESPACE",		"\\w"	},
  { "PIPE",		"|"	}
};

// Given a keyword of "COMMASPACE", return ", ".
gb::string
XcsvStyle::xcsv_get_char_from_constant_table(std::string_view key)
{
  // No substitution found? Just return original.
  auto it = xcsv_char_table.find(gb::string(key));
  return (it != xcsv_char_table.end()) ? it->second : gb::string(key);
}

// Remove outer quotes.
// Should probably be in csv_util.
gb::string XcsvStyle::dequote(std::string_view in)
{
  gb::string r = gb::string(in).simplified();
  if (r.starts_with("\"")) {
    r = r.mid(1);
  }
  if (r.ends_with("\"")) {
    r.pop_back();
  }
  return r;
}

// The number of arguments xcsv_write() passes to the printf-style format
// string of each field type used to live in a switch of its own, which
// had to be kept in agreement with xcsv_write() by hand.  It now travels
// with the keyword in xcsv_tokens, so there is only one place to get it
// right.

void XcsvStyle::validate_fieldmap(const field_map& fmp, bool is_output)
{
  if (fmp.key.empty()) {
    gbFatal(FatalMsg() << "xcsv style is missing" <<
          (is_output ? "output" : "input") << "field type.");
  }
  if (!is_output) {
    // An input field's format string is a strftime format string, used only
    // by sscanftime().  It is never used as a printf format string.
    return;
  }
  const int available = fmp.printf_arg_count;
  if (available < 0) {
    // This field's format string is not a printf format string.  Some of
    // them are strftime format strings, some of them are templates for
    // dec_to_human(), and some of them are not used at all.  Each of those
    // has its own parser, and each of those parsers checks what it is
    // given.
    switch (fmp.hashed_key) {
    case XT_LAT_DDMMDIR:
    case XT_LON_DDMMDIR:
    case XT_LAT_HUMAN_READABLE:
    case XT_LON_HUMAN_READABLE:
    case XT_LATLON_HUMAN_READABLE: {
      std::string reason;
      if (!ddmm_format_is_valid(fmp.printfc, &reason)) {
        gbFatal(FatalMsg() << "xcsv style field" << fmp.key <<
              "is a human readable coordinate whose format string" <<
              (reason + ":") << fmp.printfc);
      }
      break;
    }
    default:
      break;
    }
    return;
  }
  // An output field's format string is used as a printf format string.  It
  // comes from a style file, which is untrusted input, so validate it here,
  // where we can say what is wrong, instead of letting it read or write out
  // of bounds later on.
  const gb::string::printf_format info =
      gb::string::scan_printf_format(fmp.printfc);
  if (info.writes_through_pointer) {
    gbFatal(FatalMsg() << "xcsv style field" << fmp.key <<
          "has a format string that writes through a pointer:" <<
          fmp.printfc);
  }
  if (info.bad_conversion != '\0') {
    gbFatal(FatalMsg() << "xcsv style field" << fmp.key <<
          "has a format string with the conversion" <<
          std::string("'") + info.bad_conversion + "'" <<
          "which cannot mean anything here:" << fmp.printfc);
  }
  const int required = info.conversions + info.stars;
  if (required > available) {
    gbFatal(FatalMsg() << "xcsv style field" << fmp.key <<
          "has a format string that consumes" << required <<
          "argument(s) but only" << available << "is available:" <<
          fmp.printfc);
  }
}

/*****************************************************************************/
/* xcsv_ifield_add() - add input field to ifield queue.                      */
/* usage: xcsv_ifield_add("DESCRIPTION", "", "%s")                           */
/*****************************************************************************/
void
XcsvStyle::xcsv_ifield_add(XcsvStyle* style, std::string_view key, std::string_view val, std::string_view pfc)
{
  auto tok_it = xcsv_tokens.find(gb::string(key));
  const xcsv_token_info info =
      (tok_it != xcsv_tokens.end()) ? tok_it->second : xcsv_token_info{XT_unused, -1};
  field_map fmp(gb::string(key), gb::string(val), gb::string(pfc), info.token, info.printf_arg_count);
  validate_fieldmap(fmp, false);

  style->ifields.push_back(std::move(fmp));
}

/*****************************************************************************/
/* xcsv_ofield_add() - add output field to ofield queue.                     */
/* usage: xcsv_ofield_add("LAT_DECIMAL", "", "%08.5lf")                      */
/*****************************************************************************/
void
XcsvStyle::xcsv_ofield_add(XcsvStyle* style, std::string_view key, std::string_view val, std::string_view pfc, unsigned options)
{
  auto tok_it = xcsv_tokens.find(gb::string(key));
  const xcsv_token_info info =
      (tok_it != xcsv_tokens.end()) ? tok_it->second : xcsv_token_info{XT_unused, -1};
  field_map fmp(gb::string(key), gb::string(val), gb::string(pfc), info.token,
                info.printf_arg_count, options);
  validate_fieldmap(fmp, true);

  style->ofields.push_back(std::move(fmp));
}

gb::Date
XcsvFormat::yyyymmdd_to_time(const gb::string& s)
{
  return gb::Date::fromString(s, "%Y%m%d");
}

gb::DateTime
XcsvFormat::xcsv_adjust_time(const gb::Date date, const gb::Time time, bool is_localtime) const
{
  return gb::DateTime::make_datetime(date, time, is_localtime, opt_utc, utc_offset);
}

/*
 * sscanftime - Parse a date buffer using strftime format
 */
void
XcsvFormat::sscanftime(const char* s, const char* format, gb::Date& date, gb::Time& time)
{
  std::tm stm{};
  stm.tm_sec = -1;
  stm.tm_min = -1;
  stm.tm_hour = -1;
  stm.tm_mday = -1;
  stm.tm_mon = -1;
  stm.tm_year = -1;
  stm.tm_wday = -1;
  stm.tm_yday = -1;
  stm.tm_isdst = -1;

  if (strptime(s, format, &stm)) {

    std::optional<gb::Time> time_result;
    bool bad_time_parse = false;
    if (stm.tm_hour >= 0 && stm.tm_min >= 0 && stm.tm_sec >= 0) {
      time_result = gb::Time(stm.tm_hour, stm.tm_min, stm.tm_sec);
    } else if (stm.tm_hour >= 0 && stm.tm_min >= 0) {
      time_result = gb::Time(stm.tm_hour, stm.tm_min, 0);
    } else if (stm.tm_hour >= 0) {
      time_result = gb::Time(stm.tm_hour, 0, 0);
    } else if (!(stm.tm_hour == -1 && stm.tm_min == -1 && stm.tm_sec == -1)) {
      bad_time_parse = true;
    }
    if ((time_result.has_value() && !time_result->isValid()) || bad_time_parse) {
      gbFatal("couldn't parse time from string '%s' with format '%s'.\n",
            s, format);
    }
    if (time_result.has_value()) {
      time = *time_result;
    }

    std::optional<gb::Date> date_result;
    bool bad_date_parse = false;
    // strptime() already applies the POSIX sliding window to a two digit year
    // (%y: 69-99 -> 1969-1999, 00-68 -> 2000-2068).  A four digit year (%Y)
    // must not be slid, or 1969 would become 2069.
    int year_result = stm.tm_year + 1900;
    if (stm.tm_year >= 0 && stm.tm_mon >= 0 && stm.tm_mday >= 0) {
      date_result = gb::Date(year_result, stm.tm_mon + 1, stm.tm_mday);
    } else if (stm.tm_year >= 0 && stm.tm_mon >= 0) {
      date_result = gb::Date(year_result, stm.tm_mon + 1, 1);
    } else if (stm.tm_year >= 0) {
      date_result = gb::Date(year_result, 1, 1);
    } else if (!(stm.tm_year == -1 && stm.tm_mon == -1 && stm.tm_mday == -1)) {
      bad_date_parse = true;
    }
    if ((date_result.has_value() && !date_result->isValid()) || bad_date_parse) {
      gbFatal("couldn't parse date from string '%s' with format '%s'.\n",
            s, format);
    }
    if (date_result.has_value()) {
      date = *date_result;
    }
  } else {
    // Don't fuss for empty strings.
    if (*s) {
      gbWarning("date parse of string '%s' with format '%s' failed.\n",
              s, format);
    }
  }
}

gb::string
XcsvFormat::writetime(std::string_view format, time_t t, bool gmt)
{
  static const std::tm* stmp;

  if (gmt) {
    stmp = gmtime(&t);
  } else {
    stmp = localtime(&t);
  }

  // It's unfortunate that we publish the definition of "strftime specifiers"
  // in the style definitions.  For this reason, we have to bust everything
  // down to a time_t and then let strftime handle them.

  std::string fmt_str(format);
  return gb::detail::strftime_safe(fmt_str.c_str(), *stmp);
}

gb::string
XcsvFormat::writetime(std::string_view format, const gb::DateTime& t, bool gmt)
{
  if (!t.isValid()) {
    return "";
  }
  return gmt ? t.toUTC().toString(format) : t.toLocalTime().toString(format);
}

/*
 * Does this strftime format ask for anything but a time of day?
 *
 * A waypoint can have a time of day and no date.  A format that asks
 * only for a time can be filled from it; one that asks for a date
 * cannot, and we leave the field empty rather than write a date we do
 * not have.  We are conservative: a conversion we do not recognize is
 * treated as a date.
 */
static bool
format_is_time_only(std::string_view format)
{
  // The strftime conversions that produce a time of day and nothing
  // else.  %f is our extension for the fractional seconds, %n and %t
  // are white space, and %% is an escaped percent.
  static constexpr std::string_view kTimeOnlyConversions = "HIMSRprRTXfnt%";
  for (size_t i = 0; i < format.size(); ++i) {
    if (format[i] != '%') {
      continue;
    }
    if (++i >= format.size()) {
      // A trailing percent is not a conversion we understand.
      return false;
    }
    if (kTimeOnlyConversions.find(format[i]) == std::string_view::npos) {
      return false;
    }
  }
  return true;
}

/*
 * Write a time of day with a strftime format.
 *
 * The date in the broken down time is the epoch.  The format has no
 * date in it, so the date does not show.  We do not move the time: we
 * do not know the zone it is in.
 */
static gb::string
writetime_of_day(std::string_view format, const gb::Time& t)
{
  if (!t.isValid()) {
    return "";
  }
  std::tm stm{};
  stm.tm_hour = t.hour();
  stm.tm_min = t.minute();
  stm.tm_sec = t.second();
  stm.tm_mday = 1;
  stm.tm_mon = 0;
  stm.tm_year = 70;
  gb::string fmt_str(format);
  if (fmt_str.find(".zzz") != std::string::npos || fmt_str.find("%f") != std::string::npos) {
    char ms_buf[16];
    snprintf(ms_buf, sizeof(ms_buf), "%03d", t.msec());
    fmt_str = fmt_str.replace(".zzz", std::string(".") + ms_buf);
    fmt_str = fmt_str.replace("%f", std::string(ms_buf));
  }
  return gb::detail::strftime_safe(fmt_str.c_str(), stm);
}

gb::string
XcsvFormat::writetime(std::string_view format, const Waypoint* wpt, bool gmt)
{
  const gb::DateTime t = wpt->GetCreationTime();
  if (t.isValid()) {
    return gmt ? t.toUTC().toString(format) : t.toLocalTime().toString(format);
  }
  // A time of day with no date.  We do not know the zone it is in, so
  // we do not move it, and a format that asks for a date cannot be
  // filled from it at all.  See the ledger, T2.4.
  if (format_is_time_only(format)) {
    return writetime_of_day(format, wpt->GetCreationTimeOfDay());
  }
  return "";
}

long
XcsvFormat::time_to_yyyymmdd(const gb::DateTime& t)
{
  gb::Date d = t.toUTC().date();
  return d.year() * 10000 + d.month() * 100 + d.day();
}

garmin_fs_t*
XcsvFormat::gmsd_init(Waypoint* wpt)
{
  garmin_fs_t* gmsd = garmin_fs_t::find(wpt);
  if (gmsd == nullptr) {
    gmsd = new garmin_fs_t(-1);
    wpt->fs.FsChainAdd(gmsd);
  }
  return gmsd;
}

/*****************************************************************************/
/* xcsv_parse_val() - parse incoming data into the waypt structure.          */
/* usage: xcsv_parse_val("-123.34", *waypt, *field_map)                      */
/*****************************************************************************/
void
XcsvFormat::xcsv_parse_val(const gb::string& value, Waypoint* wpt, const XcsvStyle::field_map& fmp,
                           xcsv_parse_data* parse_data, const int line_no)
{
  gb::string enclosure = "";
  Geocache* gc_data = nullptr;

  if (fmp.printfc == "\"%s\"") {
    enclosure = "\"";
  }

  const char* s = value.c_str();

  switch (fmp.hashed_key) {
  case XcsvStyle::XT_IGNORE:
    /* IGNORE -- Categorically ignore this... */
    break;
  case XcsvStyle::XT_CONSTANT:
    /* CONSTANT -- Ignore on Input... */
    break;
  case XcsvStyle::XT_ANYNAME:
    /* ANYNAME -- Ignore -- this is output magic. */
    break;
  case XcsvStyle::XT_INDEX:
    /* IGNORE -- Calculated Sequence # For Output*/
    break;
  case XcsvStyle::XT_SHORTNAME:
    wpt->shortname = csv_stringtrim(value, enclosure, 0);
    break;
  case XcsvStyle::XT_DESCRIPTION:
    wpt->description = csv_stringtrim(value, enclosure, 0);
    break;
  case XcsvStyle::XT_NOTES:
    wpt->notes = value.trimmed();
    break;
  case XcsvStyle::XT_URL:
    if (!parse_data->link_) {
      parse_data->link_ = new UrlLink;
    }
    parse_data->link_->url_ = value.trimmed();
    break;
  case XcsvStyle::XT_URL_LINK_TEXT:
    if (!parse_data->link_) {
      parse_data->link_ = new UrlLink;
    }
    parse_data->link_->url_link_text_ = value.trimmed();
    break;
  case XcsvStyle::XT_ICON_DESCR:
    wpt->icon_descr = value.trimmed();
    break;

  /* LATITUDE CONVERSIONS**************************************************/
  case XcsvStyle::XT_LAT_DECIMAL:
    /* latitude as a pure decimal value */
    wpt->latitude = strtod(s, nullptr);
    break;
  case XcsvStyle::XT_LAT_DECIMALDIR:
  case XcsvStyle::XT_LAT_DIRDECIMAL:
    /* latitude as a decimal with N/S in it. */
    wpt->latitude = decdir_to_dec(s);
    break;
  case XcsvStyle::XT_LAT_INT32DEG:
    /* latitude as a 32 bit integer offset */
    wpt->latitude = intdeg_to_dec((int) strtod(s, nullptr));
    break;
  case XcsvStyle::XT_LAT_HUMAN_READABLE:
    human_to_dec(value, &wpt->latitude, &wpt->longitude, 1);
    break;
  case XcsvStyle::XT_LAT_DDMMDIR:
    wpt->latitude = ddmmdir_to_degrees(s);
    break;
  case XcsvStyle::XT_LAT_NMEA:
    wpt->latitude = ddmm2degrees(strtod(s, nullptr));
    break;
  // XT_LAT_10E is handled outside the switch.
  /* LONGITUDE CONVERSIONS ***********************************************/
  case XcsvStyle::XT_LON_DECIMAL:
    /* longitude as a pure decimal value */
    wpt->longitude = strtod(s, nullptr);
    break;
  case XcsvStyle::XT_LON_DECIMALDIR:
  case XcsvStyle::XT_LON_DIRDECIMAL:
    /* longitude as a decimal with N/S in it. */
    wpt->longitude = decdir_to_dec(s);
    break;
  case XcsvStyle::XT_LON_INT32DEG:
    /* longitude as a 32 bit integer offset  */
    wpt->longitude = intdeg_to_dec((int) strtod(s, nullptr));
    break;
  case XcsvStyle::XT_LON_HUMAN_READABLE:
    human_to_dec(value, &wpt->latitude, &wpt->longitude, 2);
    break;
  case XcsvStyle::XT_LON_DDMMDIR:
    wpt->longitude = ddmmdir_to_degrees(s);
    break;
  case XcsvStyle::XT_LON_NMEA:
    wpt->longitude = ddmm2degrees(strtod(s, nullptr));
    break;
  // case XcsvStyle::XT_LON_10E is handled outside the switch.
  /* LAT AND LON CONVERSIONS ********************************************/
  case XcsvStyle::XT_LATLON_HUMAN_READABLE:
    human_to_dec(value, &wpt->latitude, &wpt->longitude, 0);
    break;
  /* DIRECTIONS **********************************************************/
  case XcsvStyle::XT_LAT_DIR:
    /* latitude N/S. */
    if (*s == 'n' || *s == 'N') {
      parse_data->lat_dir_positive = true;
    } else if (*s == 's' || *s == 'S') {
      parse_data->lat_dir_positive = false;
    } else {
      gbWarning("parse of string '%s' on line number %d as LAT_DIR failed.  Expected 'n', 'N', 's' or 'S'.\n", s, line_no);
    }
    break;
  case XcsvStyle::XT_LON_DIR:
    /* longitude E/W. */
    if (*s == 'e' || *s == 'E') {
      parse_data->lon_dir_positive = true;
    } else if (*s == 'w' || *s == 'W') {
      parse_data->lon_dir_positive = false;
    } else {
      gbWarning("parse of string '%s' on line number %d as LON_DIR failed.  Expected 'e', 'E', 'w' or 'W'.\n", s, line_no);
    }
    break;
  /* SPECIAL COORDINATES/GRID */
  case XcsvStyle::XT_MAP_EN_BNG:
    parse_coordinates(s, kDatumOSGB36, grid_bng,
                      &wpt->latitude, &wpt->longitude);
    break;
  case XcsvStyle::XT_UTM_ZONE:
    parse_data->utm_zone = xstrtoi(s, nullptr, 10);
    break;
  case XcsvStyle::XT_UTM_ZONEC:
    parse_data->utm_zonec = s[0];
    break;
  case XcsvStyle::XT_UTM_ZONEF:
    parse_data->utm_zone = xstrtoi(s, nullptr, 10);
    parse_data->utm_zonec = s[strlen(s) - 1];
    break;
  case XcsvStyle::XT_UTM_EASTING:
    parse_data->utm_easting = strtod(s, nullptr);
    break;
  case XcsvStyle::XT_UTM_NORTHING:
    parse_data->utm_northing = strtod(s, nullptr);
    break;
  case XcsvStyle::XT_UTM: {
    char* ss;
    int i = 0;

    parse_data->utm_zone = strtod(s, &ss);
    parse_data->utm_zonec = ss[i];
    ss++;
    parse_data->utm_easting = strtod(ss, &ss);
    while (*ss && !isdigit(*ss)) {
      ss++;
    }
    parse_data->utm_northing = strtod(ss, nullptr);
  }
  break;
  /* ALTITUDE CONVERSIONS ************************************************/
  case XcsvStyle::XT_ALT_FEET: {
    char* endptr;
    double val = strtod(s, &endptr);
    if ((val == 0 && s==endptr)) {
      wpt->altitude = unknown_alt;
    } else {
      wpt->altitude = FEET_TO_METERS(val);
      if (wpt->altitude < unknown_alt + 1) {
        wpt->altitude = unknown_alt;
      }
    }
  }
  break;
  case XcsvStyle::XT_ALT_METERS: {
    char* endptr;
    double val = strtod(s, &endptr);
    if ((val == 0 && s==endptr)) {
      wpt->altitude = unknown_alt;
    } else {
      wpt->altitude = val;
      if (wpt->altitude < unknown_alt + 1) {
        wpt->altitude = unknown_alt;
      }
    }
  }
  break;

  /* PATH CONVERSIONS ************************************************/
  case XcsvStyle::XT_PATH_SPEED:
    wpt->set_speed(strtod(s, nullptr));
    break;
  case XcsvStyle::XT_PATH_SPEED_KPH:
    wpt->set_speed(KPH_TO_MPS(strtod(s, nullptr)));
    break;
  case XcsvStyle::XT_PATH_SPEED_MPH:
    wpt->set_speed(MPH_TO_MPS(strtod(s, nullptr)));
    break;
  case XcsvStyle::XT_PATH_SPEED_KNOTS:
    wpt->set_speed(KNOTS_TO_MPS(strtod(s, nullptr)));
    break;
  case XcsvStyle::XT_PATH_COURSE:
    wpt->set_course(strtod(s, nullptr));
    break;

  /* TIME CONVERSIONS ***************************************************/
  case XcsvStyle::XT_EXCEL_TIME: {
    /* Time as Excel Time  */
    bool ok;
    double et = value.toDouble(&ok);
    if (ok) {
      wpt->SetCreationTime(0, excel_to_timetms(et));
      parse_data->need_datetime = false;
    } else if (!value.empty()) {
      gbWarning("parse of string '%s' on line number %d as EXCEL_TIME failed.\n", s, line_no);
    }
  }
  break;
  case XcsvStyle::XT_TIMET_TIME: {
    /* Time as time_t */
    bool ok;
    long long tt = value.toLongLong(&ok);
    if (ok) {
      wpt->SetCreationTime(tt);
      parse_data->need_datetime = false;
    } else if (!value.empty()) {
      gbWarning("parse of string '%s' on line number %d as TIMET_TIME failed.\n", s, line_no);
    }
  }
  break;
  case XcsvStyle::XT_TIMET_TIME_MS: {
    /* Time as time_t in milliseconds */
    bool ok;
    long long tt = value.toLongLong(&ok);
    if (ok) {
      wpt->SetCreationTime(0, tt);
      parse_data->need_datetime = false;
    } else if (!value.empty()) {
      gbWarning("parse of string '%s' on line number %d as TIMET_TIME_MS failed.\n", s, line_no);
    }
  }
  break;
  case XcsvStyle::XT_YYYYMMDD_TIME: {
    const gb::Date date = yyyymmdd_to_time(value);
    if (!date.isValid()) {
      // An empty field means the waypoint has no date, which is not a
      // mistake.  A field with something in it that is not a date is.
      if (!value.empty()) {
        gbFatal("couldn't parse date from string '%s' with format 'yyyymmdd'.\n", s);
      }
      break;
    }
    parse_data->utc_date = date;
    break;
  }
  case XcsvStyle::XT_GMT_TIME:
    sscanftime(s, fmp.printfc.c_str(), parse_data->utc_date, parse_data->utc_time);
    break;
  case XcsvStyle::XT_LOCAL_TIME:
    sscanftime(s, fmp.printfc.c_str(), parse_data->local_date, parse_data->local_time);
    break;
  case XcsvStyle::XT_ISO_TIME:
  case XcsvStyle::XT_ISO_TIME_MS:
    wpt->SetCreationTime(gb::DateTime::fromISOString(value));
    parse_data->need_datetime = false;
    break;
  case XcsvStyle::XT_NET_TIME: {
    bool ok;
    long long dnt = value.toLongLong(&ok);
    if (ok) {
      wpt->SetCreationTime(dotnet_time_to_datetime(dnt));
      parse_data->need_datetime = false;
    } else if (!value.empty()) {
      gbWarning("parse of string '%s' on line number %d as NET_TIME failed.\n", s, line_no);
    }
  }
  break;
  case XcsvStyle::XT_GEOCACHE_LAST_FOUND: {
    gb::Date date = yyyymmdd_to_time(value);
    if (!date.isValid()) {
      if (!value.empty()) {
        gbWarning("couldn't parse date from string '%s' with format 'yyyymmdd'.\n", s);
      }
      break;
    }
    wpt->AllocGCData()->last_found = gb::DateTime(date, gb::Time(0, 0, 0));
    break;
  }

  /* GEOCACHING STUFF ***************************************************/
  case XcsvStyle::XT_GEOCACHE_DIFF:
    /* Geocache Difficulty as an int */
    wpt->AllocGCData()->diff = strtod(s, nullptr) * 10;
    break;
  case XcsvStyle::XT_GEOCACHE_TERR:
    /* Geocache Terrain as an int */
    wpt->AllocGCData()->terr = strtod(s, nullptr) * 10;
    break;
  case XcsvStyle::XT_GEOCACHE_TYPE:
    /* Geocache Type */
    wpt->AllocGCData()->set_type(value);
    break;
  case XcsvStyle::XT_GEOCACHE_CONTAINER:
    wpt->AllocGCData()->set_container(value);
    break;
  case XcsvStyle::XT_GEOCACHE_HINT:
    wpt->AllocGCData()->hint = value.trimmed();
    break;
  case XcsvStyle::XT_GEOCACHE_PLACER:
    wpt->AllocGCData()->placer = value.trimmed();
    break;
  case XcsvStyle::XT_GEOCACHE_ISAVAILABLE:
    gc_data = wpt->AllocGCData();
    if (case_ignore_strcmp(value.trimmed(), "False") == 0) {
      gc_data->is_available = Geocache::status_t::gs_false;
    } else if (case_ignore_strcmp(value.trimmed(), "True") == 0) {
      gc_data->is_available = Geocache::status_t::gs_true;
    } else {
      gc_data->is_available = Geocache::status_t::gs_unknown;
    }
    break;
  case XcsvStyle::XT_GEOCACHE_ISARCHIVED:
    gc_data = wpt->AllocGCData();
    if (case_ignore_strcmp(value.trimmed(), "False") == 0) {
      gc_data->is_archived = Geocache::status_t::gs_false;
    } else if (case_ignore_strcmp(value.trimmed(), "True") == 0) {
      gc_data->is_archived = Geocache::status_t::gs_true;
    } else {
      gc_data->is_archived = Geocache::status_t::gs_unknown;
    }
    break;

  /* GPS STUFF *******************************************************/
  case XcsvStyle::XT_GPS_HDOP:
    wpt->hdop = strtod(s, nullptr);
    break;
  case XcsvStyle::XT_GPS_VDOP:
    wpt->vdop = strtod(s, nullptr);
    break;
  case XcsvStyle::XT_GPS_PDOP:
    wpt->pdop = strtod(s, nullptr);
    break;
  case XcsvStyle::XT_GPS_SAT:
    wpt->sat = xstrtoi(s, nullptr, 10);
    break;
  case XcsvStyle::XT_GPS_FIX:
    wpt->fix = (fix_type)(xstrtoi(s, nullptr, 10)-(fix_type)1);
    if (wpt->fix < fix_2d) {
      if (case_ignore_strcmp(value, "none") == 0) {
        wpt->fix = fix_none;
      } else if (case_ignore_strcmp(value, "dgps") == 0) {
        wpt->fix = fix_dgps;
      } else if (case_ignore_strcmp(value, "pps") == 0) {
        wpt->fix = fix_pps;
      } else {
        wpt->fix = fix_unknown;
      }
    }
    break;
  /* Tracks and routes *********************************************/
  case XcsvStyle::XT_ROUTE_NAME:
    parse_data->rte_name = csv_stringtrim(value, enclosure, 0);
    break;
  case XcsvStyle::XT_TRACK_NEW:
    parse_data->new_track = xstrtoi(s, nullptr, 10);
    break;
  case XcsvStyle::XT_TRACK_NAME:
    parse_data->trk_name = csv_stringtrim(value, enclosure, 0);
    break;

  /* OTHER STUFF ***************************************************/
  case XcsvStyle::XT_PATH_DISTANCE_METERS:
    wpt->odometer_distance = strtod(s, nullptr);
    break;
  case XcsvStyle::XT_PATH_DISTANCE_KM:
    wpt->odometer_distance = strtod(s, nullptr) * 1000.0;
    break;
  case XcsvStyle::XT_PATH_DISTANCE_MILES:
    wpt->odometer_distance = MILES_TO_METERS(strtod(s, nullptr));
    break;
  case XcsvStyle::XT_PATH_DISTANCE_NAUTICAL_MILES:
    wpt->odometer_distance = NMILES_TO_METERS(strtod(s, nullptr));
    break;
  case XcsvStyle::XT_HEART_RATE:
    wpt->heartrate = xstrtoi(s, nullptr, 10);
    break;
  case XcsvStyle::XT_CADENCE:
    wpt->cadence = xstrtoi(s, nullptr, 10);
    break;
  case XcsvStyle::XT_POWER:
    wpt->power = strtod(s, nullptr);
    break;
  case XcsvStyle::XT_TEMPERATURE:
    wpt->set_temperature(strtod(s, nullptr));
    break;
  case XcsvStyle::XT_TEMPERATURE_F:
    wpt->set_temperature(FAHRENHEIT_TO_CELSIUS(strtod(s, nullptr)));
    break;
  /* GMSD ****************************************************************/
  case XcsvStyle::XT_COUNTRY: {
    garmin_fs_t* gmsd = gmsd_init(wpt);
    gmsd->country = csv_stringtrim(value, enclosure, 0);
  }
  break;
  case XcsvStyle::XT_STATE: {
    garmin_fs_t* gmsd = gmsd_init(wpt);
    gmsd->state = csv_stringtrim(value, enclosure, 0);
  }
  break;
  case XcsvStyle::XT_CITY: {
    garmin_fs_t* gmsd = gmsd_init(wpt);
    gmsd->city = csv_stringtrim(value, enclosure, 0);
  }
  break;
  case XcsvStyle::XT_STREET_ADDR: {
    garmin_fs_t* gmsd = gmsd_init(wpt);
    gmsd->addr = csv_stringtrim(value, enclosure, 0);
  }
  break;
  case XcsvStyle::XT_POSTAL_CODE: {
    garmin_fs_t* gmsd = gmsd_init(wpt);
    gmsd->postal_code = csv_stringtrim(value, enclosure, 0);
  }
  break;
  case XcsvStyle::XT_PHONE_NR: {
    garmin_fs_t* gmsd = gmsd_init(wpt);
    gmsd->phone_nr = csv_stringtrim(value, enclosure, 0);
  }
  break;
  case XcsvStyle::XT_FACILITY: {
    garmin_fs_t* gmsd = gmsd_init(wpt);
    gmsd->facility = csv_stringtrim(value, enclosure, 0);
  }
  break;
  case XcsvStyle::XT_EMAIL: {
    garmin_fs_t* gmsd = gmsd_init(wpt);
    gmsd->email = csv_stringtrim(value, enclosure, 0);
  }
  break;
  case XcsvStyle::XT_unused:
    if (fmp.key.starts_with("LON_10E")) {
      wpt->longitude = strtod(s, nullptr) / pow(10.0, std::stod(fmp.key.substr(7)));
    } else if (fmp.key.starts_with("LAT_10E")) {
      wpt->latitude = strtod(s, nullptr) / pow(10.0, std::stod(fmp.key.substr(7)));
    } else {
      Warning() << "Unknown style directive:" << fmp.key;
    }
    break;

  default:
    gbFatal(FatalMsg() << "Unknown style directive:" << fmp.key << "-" << fmp.hashed_key << "\n");
    break;
  }
}

/*****************************************************************************/
/* read() - read input file, parsing lines, fields and handling              */
/*                   any data conversion (the input meat)                    */
/*****************************************************************************/
void
XcsvFormat::read()
{
  int linecount = 0;
  route_head* rte = nullptr;
  route_head* trk = nullptr;

  while (auto line = xcsv_file->stream.readLine()) {
    gb::string& buff = *line;
    linecount++;
    /* Whack trailing space; leading space may matter if our field sep
     * is whitespace and we have leading whitespace.
     */
    while (!buff.empty() && gb::string::is_ascii_space(static_cast<unsigned char>(buff.back()))) {
      buff.pop_back();
    }

    /* skip over x many lines on the top for the prologue... */
    if (static_cast<size_t>(linecount - 1) < xcsv_style->prologue.size()) {
      continue;
    }

    /* We should skip over epilogue lines also.  Since we don't want to
     * pre-read the file to know how many data lines we should be seeing,
     * we take this cheap shot at the data and cross our fingers.
     */
    for (const auto& ogp : std::as_const(xcsv_style->epilogue)) {
      if (ogp.starts_with(buff)) {
        buff.clear();
        break;
      }
    }
    if (!buff.empty()) {
      auto* wpt_tmp = new Waypoint;
      // initialize parse data for accumulation of line results from all fields in this line.
      xcsv_parse_data parse_data;
      const auto values = csv_linesplit(buff, xcsv_style->field_delimiter,
                                        xcsv_style->field_encloser, linecount);

      if (xcsv_style->ifields.empty()) {
        gbFatal(FatalMsg() << "attempt to read, but style '" << (!xcsv_style->description.empty() ? xcsv_style->description : "unknown") << "' has no IFIELDs in it.\n");
      }

      size_t ifield_idx = 0;

      /* now rip the line apart */
      for (const auto& value : values) {
        const XcsvStyle::field_map& fmp = xcsv_style->ifields.at(ifield_idx++);
        xcsv_parse_val(value, wpt_tmp, fmp, &parse_data, linecount);

        if (ifield_idx >= xcsv_style->ifields.size()) {
          /* no more fields, stop parsing! */
          break;
        }
      }


      if (parse_data.need_datetime) {
        if (parse_data.utc_date.isValid() && parse_data.utc_time.isValid()) {
          wpt_tmp->SetCreationTime(xcsv_adjust_time(parse_data.utc_date, parse_data.utc_time, false));
        } else if (parse_data.local_date.isValid() && parse_data.local_time.isValid()) {
          wpt_tmp->SetCreationTime(xcsv_adjust_time(parse_data.local_date, parse_data.local_time, true));
        } else if (parse_data.utc_date.isValid()) {
          wpt_tmp->SetCreationTime(xcsv_adjust_time(parse_data.utc_date, parse_data.utc_time, false));
        } else if (parse_data.local_date.isValid()) {
          wpt_tmp->SetCreationTime(xcsv_adjust_time(parse_data.local_date, parse_data.local_time, true));
        } else if (parse_data.utc_time.isValid()) {
          // A time of day with no date.  It is not an instant and we do
          // not make one up; see the ledger, T2.4.
          wpt_tmp->SetCreationTimeOfDay(parse_data.utc_time);
        } else if (parse_data.local_time.isValid()) {
          // A time of day with no date.  We cannot turn a local time into
          // UTC without a date, so we keep the time of day as it was read.
          wpt_tmp->SetCreationTimeOfDay(parse_data.local_time);
        }
      }

      // If XT_LAT_DIR(XT_LON_DIR) was an input field, and the latitude(longitude) is positive,
      // assume the latitude(longitude) was the absolute value and take the sign from XT_LAT_DIR(XT_LON_DIR).
      if (parse_data.lat_dir_positive.has_value() && !(*parse_data.lat_dir_positive) && (wpt_tmp->latitude > 0.0)) {
        wpt_tmp->latitude = -wpt_tmp->latitude;
      }
      if (parse_data.lon_dir_positive.has_value() && !(*parse_data.lon_dir_positive) && (wpt_tmp->longitude > 0.0)) {
        wpt_tmp->longitude = -wpt_tmp->longitude;
      }

      if ((xcsv_file->gps_datum_idx > -1) && (xcsv_file->gps_datum_idx != kDatumWGS84)) {
        double alt;
        GPS_Math_Known_Datum_To_WGS84_M(wpt_tmp->latitude, wpt_tmp->longitude, 0.0,
                                        &wpt_tmp->latitude, &wpt_tmp->longitude, &alt, xcsv_file->gps_datum_idx);
      }

      if (parse_data.utm_easting || parse_data.utm_northing) {
        GPS_Math_UTM_EN_To_Known_Datum(&wpt_tmp->latitude,
                                       &wpt_tmp->longitude,
                                       parse_data.utm_easting, parse_data.utm_northing,
                                       parse_data.utm_zone, parse_data.utm_zonec,
                                       kDatumWGS84);
      }

      if (parse_data.link_) {
        wpt_tmp->AddUrlLink(*parse_data.link_);
        delete parse_data.link_;
        parse_data.link_ = nullptr;
      }

      switch (xcsv_style->datatype) {
      case unknown_gpsdata:
      case wptdata:
        waypt_add(wpt_tmp);
        break;
      case trkdata:
        if ((trk == nullptr) || parse_data.new_track) {
          trk = new route_head;
          track_add_head(trk);
        }
        if (!parse_data.trk_name.empty()) {
          trk->rte_name = parse_data.trk_name;
        }
        track_add_wpt(trk, wpt_tmp);
        break;
      case rtedata:
        if (rte == nullptr) {
          rte = new route_head;
          route_add_head(rte);
        }
        if (!parse_data.rte_name.empty()) {
          rte->rte_name = parse_data.rte_name;
        }
        route_add_wpt(rte, wpt_tmp);
        break;
      default:
        ;
      }
    }
  }
}

void
XcsvFormat::xcsv_resetpathlen(const route_head* head)
{
  pathdist = 0;
  old_position.reset();
  csv_route = csv_track = nullptr;
  switch (xcsv_style->datatype) {
  case trkdata:
    csv_track = head;
    break;
  case rtedata:
    csv_route = head;
    break;
  default:
    break;
  }
}

/*****************************************************************************/
/* xcsv_waypt_pr() - write output file, handling output conversions          */
/*                  (the output meat)                                        */
/*****************************************************************************/
void
XcsvFormat::xcsv_waypt_pr(const Waypoint* wpt)
{
  gb::string buff;
  double latitude;
  double longitude;
  int32_t utmz;
  double utme;
  double utmn;
  char utmzc;

  if (old_position) {
    pathdist += radtometers(gcdist(old_position.value(),
                                   wpt->position()));
  }
  old_position = wpt->position();
  latitude = wpt->latitude;
  longitude = wpt->longitude;

  gb::string write_delimiter = (xcsv_style->field_delimiter == "\\w") ? " " : xcsv_style->field_delimiter;

  gb::string description;
  gb::string shortname;
  if (wpt->shortname.empty() || global_opts.synthesize_shortnames) {
    if (!wpt->description.empty()) {
      if (global_opts.synthesize_shortnames) {
        shortname = xcsv_file->mkshort_handle.mkshort_from_wpt(wpt);
      } else {
        shortname = csv_stringclean(wpt->description, xcsv_style->badchars);
      }
    } else {
      /* no shortname available -- let shortname default on output */
    }
  } else {
    shortname = csv_stringclean(wpt->shortname, xcsv_style->badchars);
  }
  if (wpt->description.empty()) {
    if (!shortname.empty()) {
      description = csv_stringclean(shortname, xcsv_style->badchars);
    } else {
      /* no description -- let description default on output */
    }
  } else {
    description = csv_stringclean(wpt->description, xcsv_style->badchars);
  }

  if (prefer_shortnames) {
    description = shortname;
  }

  if ((xcsv_file->gps_datum_idx > -1) && (xcsv_file->gps_datum_idx != kDatumWGS84)) {
    double alt;
    GPS_Math_WGS84_To_Known_Datum_M(latitude, longitude, 0.0,
                                    &latitude, &longitude, &alt, xcsv_file->gps_datum_idx);
  }

  int i = 0;
  for (const auto& fmp : std::as_const(xcsv_style->ofields)) {
    double lat = latitude;
    double lon = longitude;
    /*
     * A klunky concept.   This should evaluate to true for any
     * field if we think we don't have realistic value for it.
     * This is used by the 'optional' attribute for suppressing
     * fields on output.
     */
    int field_is_unknown = 0;

    if ((i != 0) && !(fmp.options & XcsvStyle::options_nodelim)) {
      xcsv_file->stream << write_delimiter;
    }

    if (fmp.options & XcsvStyle::options_absolute) {
      lat = fabs(lat);
      lon = fabs(lon);
    }

    i++;

    switch (fmp.hashed_key) {
    case XcsvStyle::XT_IGNORE:
      /* IGNORE -- Write the char printf conversion */
      buff = gb::string::asprintf(fmp.printfc, "");
      break;
    case XcsvStyle::XT_INDEX: {
      int offset = 0;
      std::from_chars(fmp.val.data(), fmp.val.data() + fmp.val.size(), offset);
      buff = gb::string::asprintf(fmp.printfc, waypt_out_count + offset);
      break;
    }
    case XcsvStyle::XT_CONSTANT: {
      auto cp = XcsvStyle::xcsv_get_char_from_constant_table(fmp.val);
      if (!cp.empty()) {
        buff = gb::string::asprintf(fmp.printfc, cp);
      } else {
        buff = gb::string::asprintf(fmp.printfc, fmp.val);
      }
    }
    break;
    case XcsvStyle::XT_SHORTNAME:
      buff = gb::string::asprintf(fmp.printfc,
                               shortname.empty() ? fmp.val : shortname);

      break;
    case XcsvStyle::XT_ANYNAME: {
      gb::string anyname = wpt->shortname;
      if (anyname.empty()) {
        anyname = xcsv_file->mkshort_handle.mkshort(wpt->description);
      }
      if (anyname.empty()) {
        anyname = wpt->notes;
      }
      if (anyname.empty()) {
        anyname = fmp.val;
      }
      buff = gb::string::asprintf(fmp.printfc, anyname);
    }

    break;
    case XcsvStyle::XT_DESCRIPTION:
      buff = gb::string::asprintf(fmp.printfc, description.empty() ? fmp.val : description);
      break;
    case XcsvStyle::XT_NOTES:
      buff = gb::string::asprintf(fmp.printfc,
                               wpt->notes.empty() ? fmp.val : wpt->notes);
      break;
    case XcsvStyle::XT_URL: {
      if (xcsv_urlbase) {
        buff = xcsv_urlbase;
      }
      if (wpt->HasUrlLink()) {
        const UrlLink& l = wpt->GetUrlLink();
        buff += gb::string::asprintf(fmp.printfc, l.url_);
      } else {
        buff += gb::string::asprintf(fmp.printfc, fmp.val.empty() ?  "\"\"" : fmp.val);
      }
    }
    break;
    case XcsvStyle::XT_URL_LINK_TEXT:
      if (wpt->HasUrlLink()) {
        const UrlLink& l = wpt->GetUrlLink();
        buff = gb::string::asprintf(fmp.printfc,
                                 !l.url_link_text_.empty() ? l.url_link_text_ : fmp.val);
      }
      break;
    case XcsvStyle::XT_ICON_DESCR:
      buff = gb::string::asprintf(fmp.printfc,
                               (!wpt->icon_descr.empty()) ?
                               wpt->icon_descr : fmp.val);
      break;

    /* LATITUDE CONVERSION***********************************************/
    case XcsvStyle::XT_LAT_DECIMAL:
      /* latitude as a pure decimal value */
      buff = gb::string::asprintf(fmp.printfc, lat);
      break;
    case XcsvStyle::XT_LAT_DECIMALDIR:
      /* latitude as a decimal value with N/S after it */
      buff = gb::string::asprintf(fmp.printfc, fabs(lat),
                               lat_dir(lat));
      break;
    case XcsvStyle::XT_LAT_DIRDECIMAL:
      /* latitude as a decimal value with N/S before it */
      buff = gb::string::asprintf(fmp.printfc,
                               lat_dir(lat),
                               fabs(lat));
      break;
    case XcsvStyle::XT_LAT_INT32DEG:
      /* latitude as an integer offset from 0 degrees */
      buff = gb::string::asprintf(fmp.printfc,
                               dec_to_intdeg(lat));
      break;
    case XcsvStyle::XT_LAT_DDMMDIR:
      /*latitude as (degrees * 100) + decimal minutes, with N/S after it */
      buff = dec_to_human(fmp.printfc, "SN", degrees2ddmm(lat));
      break;
    case XcsvStyle::XT_LAT_HUMAN_READABLE:
      buff = dec_to_human(fmp.printfc, "SN", lat);
      break;
    case XcsvStyle::XT_LAT_NMEA:
      buff = gb::string::asprintf(fmp.printfc, degrees2ddmm(lat));
      break;
    // case XcsvStyle::XT_LAT_10E is handled outside the switch.
    /* LONGITUDE CONVERSIONS*********************************************/
    case XcsvStyle::XT_LON_DECIMAL:
      /* longitude as a pure decimal value */
      buff = gb::string::asprintf(fmp.printfc, lon);
      break;
    case XcsvStyle::XT_LON_DECIMALDIR:
      /* latitude as a decimal value with N/S after it */
      buff = gb::string::asprintf(fmp.printfc,
                               fabs(lon),
                               lon_dir(lon));
      break;
    case XcsvStyle::XT_LON_DIRDECIMAL:
      /* latitude as a decimal value with N/S before it */
      buff = gb::string::asprintf(fmp.printfc,
                               lon_dir(lon),
                               fabs(lon));
      break;
    case XcsvStyle::XT_LON_INT32DEG:
      /* longitude as an integer offset from 0 degrees */
      buff = gb::string::asprintf(fmp.printfc,
                               dec_to_intdeg(lon));
      break;
    case XcsvStyle::XT_LON_DDMMDIR:
      /* longitude as (degrees * 100) + decimal minutes, with W/E after it*/
      buff = dec_to_human(fmp.printfc, "WE", degrees2ddmm(lon));
      break;
    case XcsvStyle::XT_LON_HUMAN_READABLE:
      buff = dec_to_human(fmp.printfc, "WE", lon);
      break;
    case XcsvStyle::XT_LATLON_HUMAN_READABLE:
      buff = dec_to_human(fmp.printfc, "SN", lat);
      buff += " ";
      buff += dec_to_human(fmp.printfc, "WE", lon);
      // Tidy up leading, trailing, middle whitespace.
      buff = buff.simplified();
      break;
    case XcsvStyle::XT_LON_NMEA:
      buff = gb::string::asprintf(fmp.printfc, degrees2ddmm(lon));
      break;
    // case XcsvStyle::XT_LON_10E is handled outside the switch.
    /* DIRECTIONS *******************************************************/
    case XcsvStyle::XT_LAT_DIR:
      /* latitude N/S as a char */
      buff = gb::string::asprintf(fmp.printfc,
                               lat_dir(lat));
      break;
    case XcsvStyle::XT_LON_DIR:
      /* longitude E/W as a char */
      buff = gb::string::asprintf(fmp.printfc,
                               lon_dir(lon));
      break;

    /* SPECIAL COORDINATES */
    case XcsvStyle::XT_MAP_EN_BNG: {
      char map[3];
      double north;
      double east;
      if (! GPS_Math_WGS84_To_UKOSMap_H(wpt->latitude, wpt->longitude, &east, &north, map))
        gbFatal("Position (%.5f/%.5f) outside of BNG.\n",
              wpt->latitude, wpt->longitude);
      buff = gb::string::asprintf(fmp.printfc, map, std::lround(east), std::lround(north));
    }
    break;
    case XcsvStyle::XT_UTM: {
      char tbuf[100];
      GPS_Math_WGS84_To_UTM_EN(wpt->latitude, wpt->longitude,
                               &utme, &utmn, &utmz, &utmzc);
      snprintf(tbuf, sizeof(tbuf), "%d%c %6.0f %7.0f",
               utmz, utmzc, utme, utmn);
      buff = gb::string::asprintf(fmp.printfc, tbuf);
    }
    break;
    case XcsvStyle::XT_UTM_ZONE:
      GPS_Math_WGS84_To_UTM_EN(wpt->latitude, wpt->longitude,
                               &utme, &utmn, &utmz, &utmzc);
      buff = gb::string::asprintf(fmp.printfc, utmz);
      break;
    case XcsvStyle::XT_UTM_ZONEC:
      GPS_Math_WGS84_To_UTM_EN(wpt->latitude, wpt->longitude,
                               &utme, &utmn, &utmz, &utmzc);
      buff = gb::string::asprintf(fmp.printfc, utmzc);
      break;
    case XcsvStyle::XT_UTM_ZONEF: {
      char tbuf[10];
      GPS_Math_WGS84_To_UTM_EN(wpt->latitude, wpt->longitude,
                               &utme, &utmn, &utmz, &utmzc);
      tbuf[0] = 0;
      snprintf(tbuf, sizeof(tbuf), "%d%c", utmz, utmzc);
      buff = gb::string::asprintf(fmp.printfc, tbuf);
    }
    break;
    case XcsvStyle::XT_UTM_NORTHING:
      GPS_Math_WGS84_To_UTM_EN(wpt->latitude, wpt->longitude,
                               &utme, &utmn, &utmz, &utmzc);
      buff = gb::string::asprintf(fmp.printfc, utmn);
      break;
    case XcsvStyle::XT_UTM_EASTING:
      GPS_Math_WGS84_To_UTM_EN(wpt->latitude, wpt->longitude,
                               &utme, &utmn, &utmz, &utmzc);
      buff = gb::string::asprintf(fmp.printfc, utme);
      break;

    /* ALTITUDE CONVERSIONS**********************************************/
    case XcsvStyle::XT_ALT_FEET:
      /* altitude in feet as a decimal value */
      if (wpt->altitude != unknown_alt) {
        buff = gb::string::asprintf(fmp.printfc,
                                 METERS_TO_FEET(wpt->altitude));
      }
      break;
    case XcsvStyle::XT_ALT_METERS:
      /* altitude in meters as a decimal value */
      if (wpt->altitude != unknown_alt) {
        buff = gb::string::asprintf(fmp.printfc,
                                 wpt->altitude);
      }
      break;

    /* DISTANCE CONVERSIONS**********************************************/
    /* prefer odometer distance. */
    /* if not available, use calculated distance from positions */
    case XcsvStyle::XT_PATH_DISTANCE_MILES:
      /* path (route/track) distance in miles */
      if (wpt->odometer_distance) {
        buff = gb::string::asprintf(fmp.printfc, METERS_TO_MILES(wpt->odometer_distance));
      } else {
        buff = gb::string::asprintf(fmp.printfc, METERS_TO_MILES(pathdist));
      }
      break;
    case XcsvStyle::XT_PATH_DISTANCE_NAUTICAL_MILES:
      /* path (route/track) distance in miles */
      if (wpt->odometer_distance) {
        buff = gb::string::asprintf(fmp.printfc, METERS_TO_NMILES(wpt->odometer_distance));
      } else {
        buff = gb::string::asprintf(fmp.printfc, METERS_TO_NMILES(pathdist));
      }
      break;
    case XcsvStyle::XT_PATH_DISTANCE_METERS:
      /* path (route/track) distance in meters */
      if (wpt->odometer_distance) {
        buff = gb::string::asprintf(fmp.printfc, wpt->odometer_distance);
      } else {
        buff = gb::string::asprintf(fmp.printfc, pathdist);
      }
      break;
    case XcsvStyle::XT_PATH_DISTANCE_KM:
      /* path (route/track) distance in kilometers */
      if (wpt->odometer_distance) {
        buff = gb::string::asprintf(fmp.printfc, wpt->odometer_distance / 1000.0);
      } else {
        buff = gb::string::asprintf(fmp.printfc, pathdist / 1000.0);
      }
      break;
    case XcsvStyle::XT_PATH_SPEED:
      if (wpt->speed_has_value()) {
        buff = gb::string::asprintf(fmp.printfc, wpt->speed_value());
      }
      break;
    case XcsvStyle::XT_PATH_SPEED_KPH:
      if (wpt->speed_has_value()) {
        buff = gb::string::asprintf(fmp.printfc, MPS_TO_KPH(wpt->speed_value()));
      }
      break;
    case XcsvStyle::XT_PATH_SPEED_MPH:
      if (wpt->speed_has_value()) {
        buff = gb::string::asprintf(fmp.printfc, MPS_TO_MPH(wpt->speed_value()));
      }
      break;
    case XcsvStyle::XT_PATH_SPEED_KNOTS:
      if (wpt->speed_has_value()) {
        buff = gb::string::asprintf(fmp.printfc, MPS_TO_KNOTS(wpt->speed_value()));
      }
      break;
    case XcsvStyle::XT_PATH_COURSE:
      if (wpt->course_has_value()) {
        buff = gb::string::asprintf(fmp.printfc, wpt->course_value());
      }
      break;

    /* HEART RATE CONVERSION***********************************************/
    case XcsvStyle::XT_HEART_RATE:
      if (wpt->heartrate) {
        buff = gb::string::asprintf(fmp.printfc, wpt->heartrate);
      }
      break;
    /* CADENCE CONVERSION***********************************************/
    case XcsvStyle::XT_CADENCE:
      if (wpt->cadence) {
        buff = gb::string::asprintf(fmp.printfc, wpt->cadence);
      }
      break;
    /* POWER CONVERSION***********************************************/
    case XcsvStyle::XT_POWER:
      if (wpt->power) {
        buff = gb::string::asprintf(fmp.printfc, wpt->power);
      }
      break;
    case XcsvStyle::XT_TEMPERATURE:
      if (wpt->temperature_has_value()) {
        buff = gb::string::asprintf(fmp.printfc, wpt->temperature_value());
      }
      break;
    case XcsvStyle::XT_TEMPERATURE_F:
      if (wpt->temperature_has_value()) {
        buff = gb::string::asprintf(fmp.printfc, CELSIUS_TO_FAHRENHEIT(wpt->temperature_value()));
      }
      break;
    /* TIME CONVERSIONS**************************************************/
    case XcsvStyle::XT_EXCEL_TIME:
      /* creation time as an excel (double) time */
      if (wpt->GetCreationTime().isValid()) {
        buff = gb::string::asprintf(fmp.printfc, timetms_to_excel(wpt->GetCreationTime().toMSecsSinceEpoch()));
      }
      break;
    case XcsvStyle::XT_TIMET_TIME:
      /* time as a time_t variable in seconds */
      if (wpt->GetCreationTime().isValid()) {
        buff = gb::string::asprintf(fmp.printfc, wpt->GetCreationTime().toSecsSinceEpoch());
      }
      break;
    case XcsvStyle::XT_TIMET_TIME_MS:
      /* time as a time_t variable in milliseconds */
      if (wpt->GetCreationTime().isValid()) {
        buff = gb::string::asprintf(fmp.printfc, wpt->GetCreationTime().toMSecsSinceEpoch());
      }
      break;
    case XcsvStyle::XT_YYYYMMDD_TIME:
      if (wpt->GetCreationTime().isValid()) {
        buff = gb::string::asprintf(fmp.printfc, time_to_yyyymmdd(wpt->GetCreationTime()));
      }
      break;
    case XcsvStyle::XT_GMT_TIME:
      buff = writetime(fmp.printfc, wpt, true);
      break;
    case XcsvStyle::XT_LOCAL_TIME:
      buff = writetime(fmp.printfc, wpt, false);
      break;
    case XcsvStyle::XT_ISO_TIME:
      if (wpt->GetCreationTime().isValid()) {
        buff = wpt->GetCreationTime().toUTC().toString();
      }
      break;
    case XcsvStyle::XT_ISO_TIME_MS:
      if (wpt->GetCreationTime().isValid() &&
          !(gpsbabel_testmode() && wpt->GetCreationTime().toMSecsSinceEpoch() == 0)) {
        buff = wpt->GetCreationTime().toPrettyString();
      }
      break;
    case XcsvStyle::XT_NET_TIME:
      if (wpt->GetCreationTime().isValid()) {
        buff = std::to_string(datetime_to_dotnet_time(wpt->GetCreationTime()));
      }
      break;
    case XcsvStyle::XT_GEOCACHE_LAST_FOUND:
      buff = gb::string::asprintf(fmp.printfc, time_to_yyyymmdd(wpt->gc_data->last_found));
      break;
    /* GEOCACHE STUFF **************************************************/
    case XcsvStyle::XT_GEOCACHE_DIFF:
      /* Geocache Difficulty as a double */
      buff = gb::string::asprintf(fmp.printfc, wpt->gc_data->diff / 10.0);
      field_is_unknown = !wpt->gc_data->diff;
      break;
    case XcsvStyle::XT_GEOCACHE_TERR:
      /* Geocache Terrain as a double */
      buff = gb::string::asprintf(fmp.printfc, wpt->gc_data->terr / 10.0);
      field_is_unknown = !wpt->gc_data->terr;
      break;
    case XcsvStyle::XT_GEOCACHE_CONTAINER:
      /* Geocache Container */
      buff = gb::string::asprintf(fmp.printfc, wpt->gc_data->get_container());
      field_is_unknown = wpt->gc_data->container == Geocache::container_t::gc_unknown;
      break;
    case XcsvStyle::XT_GEOCACHE_TYPE:
      /* Geocache Type */
      buff = gb::string::asprintf(fmp.printfc, wpt->gc_data->get_type());
      field_is_unknown = wpt->gc_data->type == Geocache::type_t::gt_unknown;
      break;
    case XcsvStyle::XT_GEOCACHE_HINT:
      buff = gb::string::asprintf(fmp.printfc, wpt->gc_data->hint);
      field_is_unknown = wpt->gc_data->hint.empty();
      break;
    case XcsvStyle::XT_GEOCACHE_PLACER:
      buff = gb::string::asprintf(fmp.printfc, wpt->gc_data->placer);
      field_is_unknown = wpt->gc_data->placer.empty();
      break;
    case XcsvStyle::XT_GEOCACHE_ISAVAILABLE:
      if (wpt->gc_data->is_available == Geocache::status_t::gs_false) {
        buff = gb::string::asprintf(fmp.printfc, "False");
      } else if (wpt->gc_data->is_available == Geocache::status_t::gs_true) {
        buff = gb::string::asprintf(fmp.printfc, "True");
      } else {
        buff = gb::string::asprintf(fmp.printfc, "Unknown");
      }
      break;
    case XcsvStyle::XT_GEOCACHE_ISARCHIVED:
      if (wpt->gc_data->is_archived == Geocache::status_t::gs_false) {
        buff = gb::string::asprintf(fmp.printfc, "False");
      } else if (wpt->gc_data->is_archived == Geocache::status_t::gs_true) {
        buff = gb::string::asprintf(fmp.printfc, "True");
      } else {
        buff = gb::string::asprintf(fmp.printfc, "Unknown");
      }
      break;
    /* Tracks and Routes ***********************************************/
    case XcsvStyle::XT_TRACK_NEW:
      if (csv_track) {
        if (wpt->wpt_flags.new_trkseg) {
          buff = gb::string::asprintf(fmp.printfc, 1);
        } else {
          buff = gb::string::asprintf(fmp.printfc, 0);
        }
      }
      break;
    case XcsvStyle::XT_TRACK_NAME:
      if (csv_track) {
        buff = gb::string::asprintf(fmp.printfc, csv_track->rte_name);
      }
      break;
    case XcsvStyle::XT_ROUTE_NAME:
      if (csv_route) {
        buff = gb::string::asprintf(fmp.printfc, csv_route->rte_name);
      }
      break;

    /* GPS STUFF *******************************************************/
    case XcsvStyle::XT_GPS_HDOP:
      buff = gb::string::asprintf(fmp.printfc, wpt->hdop);
      field_is_unknown = !wpt->hdop;
      break;
    case XcsvStyle::XT_GPS_VDOP:
      buff = gb::string::asprintf(fmp.printfc, wpt->vdop);
      field_is_unknown = !wpt->vdop;
      break;
    case XcsvStyle::XT_GPS_PDOP:
      buff = gb::string::asprintf(fmp.printfc, wpt->pdop);
      field_is_unknown = !wpt->pdop;
      break;
    case XcsvStyle::XT_GPS_SAT:
      buff = gb::string::asprintf(fmp.printfc, wpt->sat);
      field_is_unknown = !wpt->sat;
      break;
    case XcsvStyle::XT_GPS_FIX: {
      const char* fix = nullptr;
      switch (wpt->fix) {
      case fix_unknown:
        field_is_unknown = 1;
        fix = "Unknown";
        break;
      case fix_none:
        fix = "None";
        break;
      case fix_2d:
        fix = "2d";
        break;
      case fix_3d:
        fix = "3d";
        break;
      case fix_dgps:
        fix = "dgps";
        break;
      case fix_pps:
        fix = "pps";
        break;
      }
      buff = gb::string::asprintf(fmp.printfc, fix);
    }
    break;
    /* GMSD ************************************************************/
    case XcsvStyle::XT_COUNTRY: {
      const garmin_fs_t* gmsd = garmin_fs_t::find(wpt);
      buff = gb::string::asprintf(fmp.printfc, (gmsd && gmsd->country) ? *gmsd->country : "");
    }
    break;
    case XcsvStyle::XT_STATE: {
      const garmin_fs_t* gmsd = garmin_fs_t::find(wpt);
      buff = gb::string::asprintf(fmp.printfc, (gmsd && gmsd->state) ? *gmsd->state : "");
    }
    break;
    case XcsvStyle::XT_CITY: {
      const garmin_fs_t* gmsd = garmin_fs_t::find(wpt);
      buff = gb::string::asprintf(fmp.printfc, (gmsd && gmsd->city) ? *gmsd->city : "");
    }
    break;
    case XcsvStyle::XT_POSTAL_CODE: {
      const garmin_fs_t* gmsd = garmin_fs_t::find(wpt);
      buff = gb::string::asprintf(fmp.printfc, (gmsd && gmsd->postal_code) ? *gmsd->postal_code : "");
    }
    break;
    case XcsvStyle::XT_STREET_ADDR: {
      const garmin_fs_t* gmsd = garmin_fs_t::find(wpt);
      buff = gb::string::asprintf(fmp.printfc, (gmsd && gmsd->addr) ? *gmsd->addr : "");
    }
    break;
    case XcsvStyle::XT_PHONE_NR: {
      const garmin_fs_t* gmsd = garmin_fs_t::find(wpt);
      buff = gb::string::asprintf(fmp.printfc, (gmsd && gmsd->phone_nr) ? *gmsd->phone_nr : "");
    }
    break;
    case XcsvStyle::XT_FACILITY: {
      const garmin_fs_t* gmsd = garmin_fs_t::find(wpt);
      buff = gb::string::asprintf(fmp.printfc, (gmsd && gmsd->facility) ? *gmsd->facility : "");
    }
    break;
    case XcsvStyle::XT_EMAIL: {
      const garmin_fs_t* gmsd = garmin_fs_t::find(wpt);
      buff = gb::string::asprintf(fmp.printfc, (gmsd && gmsd->email) ? *gmsd->email : "");
    }
    break;
    /* specials */
    case XcsvStyle::XT_FILENAME:
      buff = gb::string::asprintf(fmp.printfc, wpt->session->filename);
      break;
    case XcsvStyle::XT_FORMAT:
      buff = gb::string::asprintf(fmp.printfc, wpt->session->name);
      break;
    case XcsvStyle::XT_unused:
      if (fmp.key.starts_with("LON_10E")) {
        buff = gb::string::asprintf(fmp.printfc, lon * pow(10.0, std::stod(fmp.key.substr(7))));
      } else if (fmp.key.starts_with("LAT_10E")) {
        buff = gb::string::asprintf(fmp.printfc, lat * pow(10.0, std::stod(fmp.key.substr(7))));
      }
      break;
    default:
      break;
    }

    if (fmp.options & XcsvStyle::options_optional) {
      if (field_is_unknown) {
        buff.clear();
      }
    }

    //
    // Remove "badchars" from the output string.
    //
    gb::string obuff;
    for (char c : buff) {
      if (!xcsv_style->badchars.contains(c)) {
        obuff += c;
      }
    }

    if (!xcsv_style->field_encloser.empty()) {
      /* print the enclosing character(s) */
      xcsv_file->stream << xcsv_style->field_encloser;
    }

    /* As a special case (pronounced "horrible hack") we allow
     * ""%s"" to smuggle bad characters through.
     */
    if (fmp.printfc == "\"%s\"") {
      obuff = "\"" + obuff + "\"";
    }
    xcsv_file->stream << obuff;

    if (!xcsv_style->field_encloser.empty()) {
      /* print the enclosing character(s) */
      xcsv_file->stream << xcsv_style->field_encloser;
    }
    buff.clear();
  }

  xcsv_file->stream << xcsv_style->record_delimiter;

  /* increment the index counter */
  waypt_out_count++;
}

// return |original| after performing token replacement.
gb::string
XcsvFormat::xcsv_replace_tokens(const gb::string& original) const
{
  gb::string replacement = original;
  // Don't do potentially expensive replacements if token prefix
  // isn't present;
  if (original.contains("__")) {
    replacement = replacement.replace("__FILE__", xcsv_file->fname);
    replacement = replacement.replace("__VERSION__", gpsbabel_testmode() ? "" : gpsbabel_version);

    gb::DateTime dt = current_time().toUTC();

    gb::string dts = dt.toString("%a %b %d %H:%M:%S %Y");
    replacement = replacement.replace("__DATE_AND_TIME__", dts);

    gb::string d = dt.toString("%m/%d/%Y");
    replacement = replacement.replace("__DATE__", d);

    gb::string t = dt.toString("%H:%M:%S");
    replacement = replacement.replace("__TIME__", t);
  }
  return replacement;
}

/*****************************************************************************/
/* write(void) - write prologues, spawn the output loop, and write           */
/*                         epilogues.                                        */
/*****************************************************************************/
void
XcsvFormat::write()
{
  /* reset the index counter */
  waypt_out_count = 0;

  /* output prologue lines, if any. */
  for (const auto& line : std::as_const(xcsv_style->prologue)) {
    gb::string line_to_write = xcsv_replace_tokens(line);
    xcsv_file->stream << line_to_write << xcsv_style->record_delimiter;
  }

  auto xcsv_waypt_pr_lambda = [this](const Waypoint* wpt)->void {
    xcsv_waypt_pr(wpt);
  };
  auto xcsv_resetpathlen_lambda = [this](const route_head* rte)->void {
    xcsv_resetpathlen(rte);
  };

  if ((xcsv_style->datatype == 0) || (xcsv_style->datatype == wptdata)) {
    waypt_disp_all(xcsv_waypt_pr_lambda);
  }
  if ((xcsv_style->datatype == 0) || (xcsv_style->datatype == rtedata)) {
    route_disp_all(xcsv_resetpathlen_lambda, nullptr, xcsv_waypt_pr_lambda);
  }
  if ((xcsv_style->datatype == 0) || (xcsv_style->datatype == trkdata)) {
    track_disp_all(xcsv_resetpathlen_lambda, nullptr, xcsv_waypt_pr_lambda);
  }

  /* output epilogue lines, if any. */
  for (const auto& line : std::as_const(xcsv_style->epilogue)) {
    gb::string line_to_write = xcsv_replace_tokens(line);
    xcsv_file->stream << line_to_write << xcsv_style->record_delimiter;
  }
}

void
XcsvStyle::xcsv_parse_style_line(XcsvStyle* style, std::string_view line_in)
{
  // The lines to be parsed have a leading operation |op| that is
  // separated by whitespace from the rest. Each op may have zero or
  // more comma separated tokens  |token[]|.

  gb::string line(line_in);
  if (line.empty() || line[0] == '#') {
    return;
  }

  // Handle comments, with an escape. Probably not optimal.
  auto escape_idx = line.find('\\');
  auto comment_idx = line.find('#');
  if (comment_idx != gb::string::npos && comment_idx > 0 && escape_idx + 1 != comment_idx) {
    line = line.mid(0, comment_idx).trimmed();
  } else {
    size_t pos = 0;
    while ((pos = line.find("\\#", pos)) != gb::string::npos) {
      line = line.replace(pos, 2, "#");
      pos += 1;
    }
  }

  // Separate op and tokens.
  auto sep_idx = line.find_first_of(" \t\r\n");
  int sep = (sep_idx == gb::string::npos) ? -1 : static_cast<int>(sep_idx);

  // the first token is the operation, e.g. "IFIELD"
  gb::string op = line.mid(0, sep).trimmed().toUpper();
  gb::string tokenstr = line.mid(sep).trimmed();
  std::vector<gb::string> tokens;
  {
    size_t start = 0;
    size_t comma;
    while ((comma = tokenstr.find(',', start)) != gb::string::npos) {
      tokens.emplace_back(tokenstr.substr(start, comma - start));
      start = comma + 1;
    }
    tokens.emplace_back(tokenstr.substr(start));
  }

  if (op == "FIELD_DELIMITER") {
    auto sp = csv_stringtrim(tokenstr, "\"", 1);
    auto cp = xcsv_get_char_from_constant_table(sp);
    style->field_delimiter = cp;

    /* field delimiters are always bad characters */
    if (cp == "\\w") {
      style->badchars += " \n\r";
    } else {
      style->badchars += cp;
    }

  } else if (op == "FIELD_ENCLOSER") {
    auto sp = csv_stringtrim(tokenstr, "\"", 1);
    auto cp = xcsv_get_char_from_constant_table(sp);
    style->field_encloser = cp;

    style->badchars += cp;

  } else if (op == "RECORD_DELIMITER") {
    auto sp = csv_stringtrim(tokenstr, "\"", 1);
    auto cp = xcsv_get_char_from_constant_table(sp);
    style->record_delimiter = cp;

    // Record delimiters are always bad characters.
    style->badchars += cp;

  } else if (op == "FORMAT_TYPE") {
    if (tokens[0] == "INTERNAL") {
      style->type = ff_type_internal;
    }
    // this is almost inconceivable...
    if (tokens[0] == "SERIAL") {
      style->type = ff_type_serial;
    }

  } else if (op == "DESCRIPTION") {
    style->description = tokens[0];

  } else if (op == "EXTENSION") {
    style->extension = tokens[0];

  } else if (op == "SHORTLEN") {
    style->shortlen = std::stoi(tokens[0]);

  } else if (op == "SHORTWHITE") {
    style->whitespace_ok = (std::stoi(tokens[0]) != 0);

  } else if (op == "BADCHARS") {
    auto sp = csv_stringtrim(tokenstr, "\"", 1);
    auto cp = xcsv_get_char_from_constant_table(sp);
    style->badchars += cp;

  } else if (op == "PROLOGUE") {
    style->prologue.push_back(tokenstr);

  } else if (op == "EPILOGUE") {
    style->epilogue.push_back(tokenstr);

  } else if (op == "ENCODING") {
    style->codecname = tokens[0];

  } else if (op == "DATUM") {
    style->gps_datum_name = tokens[0];

  } else if (op == "DATATYPE") {
    gb::string p = tokens[0].toUpper();
    if (p == "TRACK") {
      style->datatype = trkdata;
    } else if (p == "ROUTE") {
      style->datatype = rtedata;
    } else if (p == "WAYPOINT") {
      style->datatype = wptdata;
    } else {
      gbFatal(FatalMsg() << "Unknown data type" << p);
    }

  } else if (op == "IFIELD") {
    if (tokens.size() < 3) {
      gbFatal(FatalMsg() << "Invalid IFIELD line: " << tokenstr);
    }

    // The key ("LAT_DIR") should never contain quotes.
    const gb::string key = tokens[0].simplified();
    const gb::string val = dequote(tokens[1]);
    const gb::string pfc = dequote(tokens[2]);
    xcsv_ifield_add(style, key, val, pfc);

  } else if (op == "OFIELD") {
    //
    //  as OFIELDs are implemented as an after-thought, I'll
    //  leave this as it's own parsing for now.  We could
    //  change the world on ifield vs ofield format later..
    //
    unsigned options = 0;
    // Note: simplified() has to run after split().
    if (tokens.size() < 3) {
      gbFatal(FatalMsg() << "Invalid OFIELD line: " << tokenstr);
    }

    // The key ("LAT_DIR") should never contain quotes.
    const gb::string key = tokens[0].simplified();
    const gb::string val = dequote(tokens[1]);
    const gb::string pfc = dequote(tokens[2]);

    // This is pretty lazy way to parse write options.
    // They've very rarely used, so we'll go for simple.
    // We may have split the optional fourth and final field which can contain
    // option[s], so look at all the remaining tokens.
    for (size_t token_idx = 3; token_idx < tokens.size(); ++token_idx) {
      gb::string options_string = tokens[token_idx].simplified();
      if (options_string.contains("no_delim_before")) {
        options |= options_nodelim;
      }
      if (options_string.contains("absolute")) {
        options |= options_absolute;
      }
      if (options_string.contains("optional")) {
        options |= options_optional;
      }
    }
    xcsv_ofield_add(style, key, val, pfc, options);
  }
}

XcsvStyle
XcsvStyle::xcsv_read_style(const gb::string& fname)
{
  XcsvStyle style;

  gpsbabel::TextStream stream;
  stream.open_for_read(fname);
  while (const auto sbuff = stream.readLine()) {
    xcsv_parse_style_line(&style, sbuff->trimmed());
  }
  stream.close();

  /* if we have no output fields, use input fields as output fields */
  if (style.ofields.empty()) {
    style.ofields = style.ifields;
  }

  return style;
}

void
XcsvFormat::xcsv_setup_internal_style(const gb::string& style_filename)
{
  intstylefile = style_filename;
}

void
XcsvFormat::rd_init(std::string_view fname)
{
  /*
   * if we don't have an internal style defined, we need to
   * read it from a user-supplied style file, or die trying.
   */
  if (!intstylefile.empty()) {
    xcsv_style = new XcsvStyle(XcsvStyle::xcsv_read_style(intstylefile));
  } else {
    if (!styleopt) {
      gbFatal("XCSV input style not declared.  Use ... -i xcsv,style=path/to/file.style\n");
    }

    xcsv_style = new XcsvStyle(XcsvStyle::xcsv_read_style(styleopt));
  }

  if ((xcsv_style->datatype == 0) || (xcsv_style->datatype == wptdata)) {
    if (global_opts.masked_objective & (TRKDATAMASK|RTEDATAMASK)) {
      Warning() << "attempt to read" << fname
                << "as a track or route, but this format only supports waypoints on read.  Reading as waypoints instead.";
    }
  }

  xcsv_file = new XcsvFile;
  xcsv_file->stream.open_for_read(fname, xcsv_style->codecname.empty() ? "UTF-8" : xcsv_style->codecname);
  xcsv_file->fname = fname;

  gb::string datum_name;
  if (opt_datum && !opt_datum.get_view().empty()) {
    datum_name = opt_datum.get_view();
  } else if (!xcsv_style->gps_datum_name.empty()) {
    datum_name = xcsv_style->gps_datum_name;
  } else {
    datum_name = "WGS 84";
  }
  xcsv_file->gps_datum_idx = GPS_Lookup_Datum_Index(datum_name);
  if (xcsv_file->gps_datum_idx < 0) {
    gbFatal(FatalMsg() << "datum \"" << datum_name << "\" is not supported.");
  }

  utc_offset = opt_utc? opt_utc.get_result() * SECONDS_PER_HOUR : 0;
}

void
XcsvFormat::rd_deinit()
{
  xcsv_file->stream.close();
  delete xcsv_file;
  xcsv_file = nullptr;

  delete xcsv_style;
  xcsv_style = nullptr;
}

void
XcsvFormat::wr_init(std::string_view fname)
{
  /*
   * if we don't have an internal style defined, we need to
   * read it from a user-supplied style file, or die trying.
   */
  if (!intstylefile.empty()) {
    xcsv_style = new XcsvStyle(XcsvStyle::xcsv_read_style(intstylefile));
  } else {
    if (!styleopt) {
      gbFatal("XCSV output style not declared.  Use ... -o xcsv,style=path/to/file.style\n");
    }

    xcsv_style = new XcsvStyle(XcsvStyle::xcsv_read_style(styleopt));
  }

  xcsv_file = new XcsvFile;
  xcsv_file->stream.open_for_write(fname, xcsv_style->codecname.empty() ? "UTF-8" : xcsv_style->codecname);
  xcsv_file->fname = fname;

  if (xcsv_style->shortlen) {
    xcsv_file->mkshort_handle.set_length(*xcsv_style->shortlen);
  }
  if (xcsv_style->whitespace_ok) {
    xcsv_file->mkshort_handle.set_whitespace_ok(*xcsv_style->whitespace_ok);
  }

  /* set mkshort options from the command line */
  if (global_opts.synthesize_shortnames) {

    if (snlenopt) {
      xcsv_file->mkshort_handle.set_length(snlenopt.get_result());
    }

    if (snwhiteopt.has_value()) {
      xcsv_file->mkshort_handle.set_whitespace_ok(snwhiteopt);
    }

    if (snupperopt.has_value()) {
      xcsv_file->mkshort_handle.set_mustupper(snupperopt);
    }

    if (snuniqueopt.has_value()) {
      xcsv_file->mkshort_handle.set_mustuniq(snuniqueopt);
    }

    xcsv_file->mkshort_handle.set_badchars(xcsv_style->badchars);

  }

  gb::string datum_name;
  if (opt_datum) {
    datum_name = opt_datum;
  } else if (!xcsv_style->gps_datum_name.empty()) {
    datum_name = xcsv_style->gps_datum_name;
  } else {
    datum_name = "WGS 84";
  }
  xcsv_file->gps_datum_idx = GPS_Lookup_Datum_Index(datum_name);
  if (xcsv_file->gps_datum_idx < 0) {
    gbFatal(FatalMsg() << "datum \"" << datum_name << "\" is not supported.");
  }
}

void
XcsvFormat::wr_position_init(std::string_view fname)
{
  wr_init(fname);
}

void
XcsvFormat::wr_deinit()
{
  xcsv_file->stream.close();
  delete xcsv_file;
  xcsv_file = nullptr;

  delete xcsv_style;
  xcsv_style = nullptr;
}

void
XcsvFormat::wr_position_deinit()
{
  wr_deinit();
}

void
XcsvFormat::wr_position(Waypoint* wpt)
{
  /* Tweak incoming name if we don't have a fix */
  switch (wpt->fix) {
  case fix_none:
    wpt->shortname = "ESTIMATED Position";
    break;
  default:
    break;
  }

  waypt_add(wpt);
  write();
  waypt_del(wpt);

  xcsv_file->stream.flush();
}

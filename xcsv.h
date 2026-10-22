/*
    Copyright (C) 2002 Alex Mottram (geo_alexm at cox-internet.com)
    Copyright (C) 2002-2014 Robert Lipe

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

#ifndef XCSV_H_INCLUDED_
#define XCSV_H_INCLUDED_

#include <cstdint>
#include <ctime>
#include <optional>
#include <string_view>
#include <unordered_map>
#include <utility>
#include <vector>

#include "defs.h"
#include "format.h"
#include "garmin_fs.h"
#include "mkshort.h"
#include "option.h"
#include "src/core/gbtypes.h"
#include "src/core/textstream.h"

/*
 * Class describing an xcsv format.
 */

class XcsvStyle
{
public:
  /* Types */

  /*
   * Internal numeric value to associate with each keyword in a style file.
   * To add new keywords, just add an entry here, add it to xcsv_tokens, and
   * handle it in the switch statements in xcsv.cc.
   */
  enum xcsv_token {
    XT_unused = 0,
    XT_ALT_FEET,
    XT_ALT_METERS,
    XT_ANYNAME,
    XT_CADENCE,
    XT_CITY,
    XT_CONSTANT,
    XT_COUNTRY,
    XT_DESCRIPTION,
    XT_EMAIL,
    XT_EXCEL_TIME,
    XT_FACILITY,
    XT_FILENAME,
    XT_FORMAT,
    XT_GEOCACHE_CONTAINER,
    XT_GEOCACHE_DIFF,
    XT_GEOCACHE_HINT,
    XT_GEOCACHE_LAST_FOUND,
    XT_GEOCACHE_PLACER,
    XT_GEOCACHE_TERR,
    XT_GEOCACHE_TYPE,
    XT_GEOCACHE_ISAVAILABLE,
    XT_GEOCACHE_ISARCHIVED,
    XT_GMT_TIME,
    XT_GPS_FIX,
    XT_GPS_HDOP,
    XT_GPS_PDOP,
    XT_GPS_SAT,
    XT_GPS_VDOP,
    XT_HEART_RATE,
    XT_ICON_DESCR,
    XT_IGNORE,
    XT_INDEX,
    XT_ISO_TIME,
    XT_ISO_TIME_MS,
    XT_LATLON_HUMAN_READABLE,
    XT_LAT_DECIMAL,
    XT_LAT_DECIMALDIR,
    XT_LAT_DIR,
    XT_LAT_DIRDECIMAL,
    XT_LAT_HUMAN_READABLE,
    XT_LAT_INT32DEG,
    XT_LAT_DDMMDIR,
    XT_LAT_NMEA,
    XT_LOCAL_TIME,
    XT_LON_DECIMAL,
    XT_LON_DECIMALDIR,
    XT_LON_DIR,
    XT_LON_DIRDECIMAL,
    XT_LON_HUMAN_READABLE,
    XT_LON_INT32DEG,
    XT_LON_DDMMDIR,
    XT_LON_NMEA,
    XT_MAP_EN_BNG,
    XT_NOTES,
    XT_NET_TIME,
    XT_PATH_COURSE,
    XT_PATH_DISTANCE_KM,
    XT_PATH_DISTANCE_METERS,
    XT_PATH_DISTANCE_MILES,
    XT_PATH_DISTANCE_NAUTICAL_MILES,
    XT_PATH_SPEED,
    XT_PATH_SPEED_KNOTS,
    XT_PATH_SPEED_KPH,
    XT_PATH_SPEED_MPH,
    XT_PHONE_NR,
    XT_POSTAL_CODE,
    XT_POWER,
    XT_ROUTE_NAME,
    XT_SHORTNAME,
    XT_STATE,
    XT_STREET_ADDR,
    XT_TEMPERATURE,
    XT_TEMPERATURE_F,
    XT_TIMET_TIME,
    XT_TIMET_TIME_MS,
    XT_TRACK_NAME,
    XT_TRACK_NEW,
    XT_URL,
    XT_UTM,
    XT_UTM_ZONE,
    XT_UTM_ZONEC,
    XT_UTM_ZONEF,
    XT_UTM_EASTING,
    XT_UTM_NORTHING,
    XT_URL_LINK_TEXT,
    XT_YYYYMMDD_TIME
  };

  /*
   * A style file keyword, the token it maps to, and how many arguments
   * the field's format string is allowed to consume.
   *
   * The count is -1 when the format string is not a printf format
   * string: it is a template for dec_to_human(), it is a strftime format
   * string, or it is not used at all.  Those are not checked.
   */
  struct xcsv_token_info {
    xcsv_token token;
    int printf_arg_count;
  };

  /* something to map fields to waypts */
  struct field_map {
    gb::string key;
    gb::string val;
    gb::string printfc;
    xcsv_token hashed_key{XT_unused};
    int printf_arg_count{-1};
    unsigned options{0};

    field_map() = default;
    field_map(gb::string k, gb::string v, gb::string p, xcsv_token hk, int ac) :
      key{std::move(k)}, val{std::move(v)}, printfc{std::move(p)}, hashed_key{hk},
      printf_arg_count{ac} {}
    field_map(gb::string k, gb::string v, gb::string p, xcsv_token hk, int ac, unsigned o) :
      key{std::move(k)}, val{std::move(v)}, printfc{std::move(p)}, hashed_key{hk},
      printf_arg_count{ac}, options{o} {}
  };

  /* Constants */

  static constexpr unsigned options_nodelim = 1;
  static constexpr unsigned options_absolute = 2;
  static constexpr unsigned options_optional = 4;

  /* Member Functions */

  static gb::string xcsv_get_char_from_constant_table(std::string_view key);
  static XcsvStyle xcsv_read_style(const gb::string& fname);

  /* Data Members */

  /* PROLOGUE from style file */
  /* header lines for writing at the top of the file. */
  std::vector<gb::string> prologue;

  /* EPILOGUE from style file */
  /* footer lines for writing at the bottom of the file. */
  std::vector<gb::string> epilogue;

  /* FIELD_DELIMITER from style file */
  /* comma, quote, etc... */
  gb::string field_delimiter;

  /* FIELD_ENCLOSER from style file */
  /* doublequote, etc... */
  gb::string field_encloser;

  /* RECORD_DELIMITER from style file */
  /* newline, c/r, etc... */
  gb::string record_delimiter;

  /* BADCHARS from style file */
  /* characters we never write to output */
  gb::string badchars;

  /* IFIELDS from style file */
  /* input field mapping */
  std::vector<field_map> ifields;

  /* OFIELDS from style file */
  /* output field mapping */
  std::vector<field_map> ofields;

  /* ENCODING from style file */
  gb::string codecname;

  /* DESCRIPTION from style file */
  /* for help text */
  gb::string description;

  /* EXTENSION from style file */
  /* preferred filename extension (for wrappers)*/
  gb::string extension;

  /* FORMAT_TYPE from style file */
  /* format type for GUI wrappers. */
  ff_type type{ff_type_file};

  /* DATUM from style file */
  gb::string gps_datum_name;

  /* DATATYPE from style file */
  /* can be wptdata, rtedata or trkdata */
  /* ... or ZERO to keep the old behaviour */
  gpsdata_type datatype{unknown_gpsdata};

  /* SHORTLEN from style file */
  std::optional<int> shortlen;

  /* SHORTWHITE from style file */
  std::optional<bool> whitespace_ok;

private:
  /* Types */

  /* Member Functions */

  static gb::string dequote(std::string_view in);
  static void validate_fieldmap(const field_map& fmp, bool is_output);
  static void xcsv_ifield_add(XcsvStyle* style, std::string_view qkey, std::string_view qval, std::string_view qpfc);
  static void xcsv_ofield_add(XcsvStyle* style, std::string_view qkey, std::string_view qval, std::string_view qpfc, unsigned int options);
  static void xcsv_parse_style_line(XcsvStyle* style, std::string_view line);

  /* Data Members */

  static const std::unordered_map<gb::string, xcsv_token_info> xcsv_tokens;

  /* a table of config file constants mapped to chars */
  static const std::unordered_map<gb::string, gb::string> xcsv_char_table;
};

class XcsvFormat : public Format
{
public:
  using Format::Format;
  /* Member Functions */
  std::vector<arglist_t>* get_args() override
  {
    return &xcsv_args;
  }

  ff_type get_type() const override
  {
    return ff_type_internal;
  }

  std::vector<ff_cap> get_cap() const override
  {
    return FF_CAP_RW_WPT; /* This is a bit of a lie for now... */
  }

  void rd_init(std::string_view fname) override;
  void read() override;
  void rd_deinit() override;
  void wr_init(std::string_view fname) override;
  void write() override;
  void wr_deinit() override;
  void wr_position_init(std::string_view fname) override;
  void wr_position(Waypoint* wpt) override;
  void wr_position_deinit() override;

  void xcsv_setup_internal_style(const gb::string& style_filename);

private:
  /* Types */

  class XcsvFile
  {
  public:

    /* Data Members */

    gpsbabel::TextStream stream;
    gb::string fname;
    int gps_datum_idx{-1};		/* result of GPS_Lookup_Datum_Index */
    MakeShort mkshort_handle;
  };

  struct xcsv_parse_data {
    gb::string rte_name;
    gb::string trk_name;
    bool new_track{false};
    double utm_northing{0};
    double utm_easting{0};
    double utm_zone{0};
    char utm_zonec{'N'};
    UrlLink* link_{nullptr};
    std::optional<bool> lat_dir_positive;
    std::optional<bool> lon_dir_positive;
    gb::Date local_date;
    gb::Time local_time;
    gb::Date utc_date;
    gb::Time utc_time;
    bool need_datetime{true};
  };

  /* Constants */

  static constexpr char lat_dir(double a)
  {
    return a < 0.0 ? 'S' : 'N';
  }
  static constexpr char lon_dir(double a)
  {
    return a < 0.0 ? 'W' : 'E';
  }

  /* convert excel time (days since 1900) to time_t and back again */
  static constexpr int64_t excel_to_timetms(double a)
  {
    return static_cast<int64_t>(std::round((a - 25569.0) * 86400000.0));
  }
  static constexpr double timetms_to_excel(int64_t a)
  {
    return (a / 86400000.0) + 25569.0;
  }

  /* Member Functions */

  static gb::Date yyyymmdd_to_time(const gb::string& s);
  gb::DateTime xcsv_adjust_time(gb::Date date, gb::Time time, bool is_localtime) const;
  static void sscanftime(const char* s, const char* format, gb::Date& date, gb::Time& time);
  static gb::string writetime(std::string_view format, time_t t, bool gmt);
  static gb::string writetime(std::string_view format, const gb::DateTime& t, bool gmt);
  static gb::string writetime(std::string_view format, const Waypoint* wpt, bool gmt);
  static long int time_to_yyyymmdd(const gb::DateTime& t);
  static garmin_fs_t* gmsd_init(Waypoint* wpt);
  static void xcsv_parse_val(const gb::string& value, Waypoint* wpt, const XcsvStyle::field_map& fmp, xcsv_parse_data* parse_data, int line_no);
  void xcsv_resetpathlen(const route_head* head);
  void xcsv_waypt_pr(const Waypoint* wpt);
  gb::string xcsv_replace_tokens(const gb::string& original) const;

  /* Data Members */

  XcsvFile* xcsv_file{nullptr};
  const XcsvStyle* xcsv_style{nullptr};
  double pathdist = 0;
  std::optional<PositionDeg> old_position;

  int waypt_out_count = 0;
  const route_head* csv_track = nullptr;
  const route_head* csv_route = nullptr;

  OptionString styleopt;
  OptionInt snlenopt;
  OptionBool snwhiteopt;
  OptionBool snupperopt;
  OptionBool snuniqueopt;
  OptionBool prefer_shortnames;
  OptionString xcsv_urlbase;
  OptionString opt_datum;
  OptionInt opt_utc;
  int utc_offset{};

  gb::string intstylefile;

  std::vector<arglist_t> xcsv_args = {
    { .argstring = "style", .argval = &styleopt, .helpstring = "Full path to XCSV style file", .defaultvalue = nullptr, .argtype = ARGTYPE_FILE | ARGTYPE_REQUIRED },
    { .argstring = "snlen", .argval = &snlenopt, .helpstring = "Max synthesized shortname length", .defaultvalue = nullptr, .argtype = ARGTYPE_INT, .minvalue = "1", .maxvalue = nullptr },
    { .argstring = "snwhite", .argval = &snwhiteopt, .helpstring = "Allow whitespace synth. shortnames", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "snupper", .argval = &snupperopt, .helpstring = "UPPERCASE synth. shortnames", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "snunique", .argval = &snuniqueopt, .helpstring = "Make synth. shortnames unique", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "urlbase", .argval = &xcsv_urlbase, .helpstring = "Basename prepended to URL on output", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "prefer_shortnames", .argval = &prefer_shortnames, .helpstring = "Use shortname instead of description", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "datum", .argval = &opt_datum, .helpstring = "GPS datum (def. WGS 84)", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "utc", .argval = &opt_utc, .helpstring = "Write timestamps with offset x to UTC time", .defaultvalue = nullptr, .argtype = ARGTYPE_INT, .minvalue = "-14", .maxvalue = "+14" },
  };

};

#endif // XCSV_H_INCLUDED_

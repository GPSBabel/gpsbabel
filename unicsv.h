/*
    Universal CSV - support for csv files, divining field order from the header.

    Copyright (C) 2006-2013 Robert Lipe, robertlipe+source@gpsbabel.org
    copyright (C) 2007,2008 Olaf Klein, o.b.klein@gpsbabel.org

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
#ifndef UNICSV_H_INCLUDED_
#define UNICSV_H_INCLUDED_

#include <bitset>                      // for bitset
#include <cstdint>                     // for uint32_t
#include <string_view>                 // for string_view
#include <vector>                      // for vector

#include "defs.h"
#include "format.h"                    // for Format
#include "geocache.h"                  // for Geocache, Geocache::status_t
#include "option.h"                    // for OptionString, OptionBool
#include "src/core/gbtypes.h"          // for gb::string, gb::Date, gb::Time, gb::DateTime
#include "src/core/textstream.h"       // for TextStream


class UnicsvFormat : public Format
{
public:
  std::vector<arglist_t>* get_args() override
  {
    return &unicsv_args;
  }

  ff_type get_type() const override
  {
    return ff_type_file;
  }

  std::vector<ff_cap> get_cap() const override
  {
    return FF_CAP_RW_ALL;
  }

  void rd_init(std::string_view fname) override;
  void read() override;
  void rd_deinit() override;
  void wr_init(std::string_view fname) override;
  void write() override;
  void wr_deinit() override;

private:
  /* Types */

  /* GPSBabel internal and calculated fields */

  enum field_e {
    fld_shortname = 0,
    fld_latitude,
    fld_longitude,
    fld_description,
    fld_notes,
    fld_url,
    fld_altitude,
    fld_utm_zone,
    fld_utm_zone_char,
    fld_utm_northing,
    fld_utm_easting,
    fld_utm,
    fld_bng,
    fld_bng_zone,
    fld_bng_northing,
    fld_bng_easting,
    fld_swiss,
    fld_swiss_northing,
    fld_swiss_easting,
    fld_hdop,
    fld_pdop,
    fld_vdop,
    fld_sat,
    fld_fix,
    fld_utc_date,
    fld_utc_time,
    fld_course,
    fld_speed,
    fld_temperature,
    fld_temperature_f,
    fld_heartrate,
    fld_cadence,
    fld_power,
    fld_proximity,
    fld_depth,
    fld_symbol,
    fld_date,
    fld_time,
    fld_datetime,
    fld_iso_time,
    fld_year,
    fld_month,
    fld_day,
    fld_hour,
    fld_min,
    fld_sec,
    fld_ns,
    fld_ew,

    fld_garmin_city,
    fld_garmin_postal_code,
    fld_garmin_state,
    fld_garmin_country,
    fld_garmin_addr,
    fld_garmin_phone_nr,
    fld_garmin_phone_nr2,
    fld_garmin_fax_nr,
    fld_garmin_email,
    fld_garmin_facility,
    fld_gc_id,
    fld_gc_type,
    fld_gc_container,
    fld_gc_terr,
    fld_gc_diff,
    fld_gc_is_archived,
    fld_gc_is_available,
    fld_gc_last_found,
    fld_gc_placer,
    fld_gc_placer_id,
    fld_gc_hint,
    fld_terminator
  };

  struct field_t {
    const gb::string name;
    field_e type;
    uint32_t options;
  };

  /* Constants */

  /* "kUnicsvFieldSep" and "kUnicsvLineSep" are only used by the writer */

  static constexpr const char* kUnicsvFieldSep = ",";
  static constexpr const char* kUnicsvLineSep = "\r\n";
  static constexpr const char* kUnicsvQuoteChar = "\"";
  // The date a record with no date is anchored to.  See unicsv_out_date.
  static constexpr const char* kUnicsvNoDate = "1970/01/01";

  static constexpr uint32_t kStrLeft = 1;
  static constexpr uint32_t kStrRight = 2;
  static constexpr uint32_t kStrAny = 4;
  static constexpr uint32_t kStrEqual = 8;
  static constexpr uint32_t kStrCase = 16;

  static constexpr double kUnicsvUnknown = 1e25;

  /* Member Functions */

  static long long int unicsv_parse_gc_code(const gb::string& str);
  static gb::Date unicsv_parse_date(std::string_view str, int* consumed = nullptr);
  static gb::Time unicsv_parse_time(std::string_view str, gb::Date& date);
  static Geocache::status_t unicsv_parse_status(const gb::string& str);
  gb::DateTime unicsv_adjust_time(gb::Date date, gb::Time time, bool is_localtime) const;
  static bool unicsv_compare_fields(const gb::string& s, const field_t& f);
  void unicsv_fondle_header(gb::string header);
  void unicsv_parse_one_line(const gb::string& ibuf);
  [[noreturn]] void unicsv_fatal_outside(const Waypoint* wpt) const;
  void unicsv_print_str(const gb::string& s) const;
  void unicsv_print_date_time(const gb::DateTime& idt) const;
  gb::string unicsv_out_date(const Waypoint* wpt) const;
  void unicsv_waypt_enum_cb(const Waypoint* wpt);
  void unicsv_waypt_disp_cb(const Waypoint* wpt);
  static void unicsv_check_modes(bool test);

  /* Data Members */

  static const std::vector<field_t> fields_def;

  std::vector<field_e> unicsv_fields_tab;
  double unicsv_altscale{};
  double unicsv_depthscale{};
  double unicsv_proximityscale{};
  const char* unicsv_fieldsep{nullptr};
  int unicsv_lineno{0};
  gpsbabel::TextStream* fin{nullptr};
  gpsbabel::TextStream* fout{nullptr};
  gpsdata_type unicsv_data_type{unknown_gpsdata};
  route_head* unicsv_track{nullptr};
  route_head* unicsv_route{nullptr};
  std::bitset<fld_terminator> unicsv_outp_flags;
  grid_type unicsv_grid_idx{grid_unknown};
  int unicsv_datum_idx{};
  OptionString opt_datum;
  OptionString opt_grid;
  OptionInt opt_utc;
  OptionBool opt_filename;
  OptionBool opt_format;
  OptionInt opt_prec;
  OptionString opt_fields;
  OptionString opt_codec;
  int unicsv_waypt_ct{};
  char unicsv_detect{};
  int llprec{};
  int utc_offset{};

  std::vector<arglist_t> unicsv_args = {
    { .argstring = "datum", .argval = &opt_datum, .helpstring = "GPS datum (def. WGS 84)", .defaultvalue = "WGS 84", .argtype = ARGTYPE_STRING },
    { .argstring = "grid", .argval = &opt_grid, .helpstring = "Write position using this grid.", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "utc", .argval = &opt_utc, .helpstring = "Write timestamps with offset x to UTC time", .defaultvalue = nullptr, .argtype = ARGTYPE_INT, .minvalue = "-14", .maxvalue = "+14" },
    { .argstring = "format", .argval = &opt_format, .helpstring = "Write name(s) of format(s) from input session(s)", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "filename", .argval = &opt_filename, .helpstring = "Write filename(s) from input session(s)", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "prec", .argval = &opt_prec, .helpstring = "Precision of numerical coordinates (no grid set)", .defaultvalue = "6", .argtype = ARGTYPE_INT | ARGTYPE_HIDDEN, .minvalue = "0", .maxvalue = "15" },
    { .argstring = "fields", .argval = &opt_fields, .helpstring = "Name and order of input fields, separated by '+'", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "codec", .argval = &opt_codec, .helpstring = "codec to use for reading and writing strings (default UTF-8)", .defaultvalue = "UTF-8", .argtype = ARGTYPE_STRING },
  };

};
#endif // UNICSV_H_INCLUDED_

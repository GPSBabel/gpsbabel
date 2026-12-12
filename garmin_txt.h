/*

    Support for MapSource Text Export (Tab delimited) files.

    Copyright (C) 2006 Olaf Klein, o.b.klein@gpsbabel.org
    Copyright (C) 2004-2022 Robert Lipe, robertlipe+source@gpsbabel.org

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
#ifndef GARMIN_TXT_H_INCLUDED_
#define GARMIN_TXT_H_INCLUDED_

#include <array>                  // for array
#include <cstdint>                // for uint16_t
#include <ctime>                  // for time_t
#include <string>                 // for string
#include <utility>                // for pair
#include <vector>                 // for vector

#include "defs.h"
#include "format.h"               // for Format
#include "option.h"               // for OptionString, OptionInt
#include "src/core/gbtypes.h"     // for gb::string, gb::DateTime
#include "src/core/textstream.h"  // for TextStream


class GarminTxtFormat : public Format
{
public:
  std::vector<arglist_t>* get_args() override
  {
    return &garmin_txt_args;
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
  /* Constants */

  static constexpr double kGarminUnknownAlt = 1.0e25;

  static const std::vector<gb::string> headers;

  /* Types */

  struct gtxt_flags_t {
    unsigned int metric:1;
    unsigned int celsius:1;
    unsigned int utc:1;
    unsigned int enum_waypoints:1;
    unsigned int route_header_written:1;
    unsigned int track_header_written:1;
  };

  enum header_type {
    waypt_header = 0,
    rtept_header,
    trkpt_header,
    route_header,
    track_header,
    unknown_header
  };

  class PathInfo
  {
  public:
    double length {0};
    time_t start {0};
    time_t time {0};
    double speed {0};
    double total {0};
    int count {0};
    const Waypoint* prev_wpt {nullptr};
    const Waypoint* first_wpt {nullptr};
    const Waypoint* last_wpt {nullptr};
  };

  /* Member Functions */

  static bool is_valid_alt(double alt);
  void init_date_and_time_format();
  void convert_datum(const Waypoint* wpt, double* dest_lat, double* dest_lon) const;
  void enum_waypt_cb(const Waypoint* wpt);
  void prework_hdr_cb(const route_head* unused);
  void prework_tlr_cb(const route_head* unused);
  void prework_wpt_cb(const Waypoint* wpt);
  void print_position(const Waypoint* wpt);
  void print_date_and_time(time_t time, bool time_only);
  void print_course(const Waypoint* A, const Waypoint* B);
  void print_distance(double distance, bool no_scale, bool with_tab, int decis);
  void print_speed(double distance, time_t time);
  void print_temperature(float temperature);
  void print_string(const char* fmt, const gb::string& string);
  void write_waypt(const Waypoint* wpt);
  void route_disp_hdr_cb(const route_head* rte);
  void route_disp_tlr_cb(const route_head* unused);
  void route_disp_wpt_cb(const Waypoint* wpt);
  void track_disp_hdr_cb(const route_head* track);
  void track_disp_tlr_cb(const route_head* unused);
  void track_disp_wpt_cb(const Waypoint* wpt);
  void garmin_txt_utc_option();
  void garmin_txt_adjust_time(gb::DateTime& dt) const;
  void free_headers();
  gb::DateTime parse_date_and_time(const gb::string& str);
  uint16_t parse_categories(const gb::string& str) const;
  bool parse_temperature(const gb::string& str, double* temperature) const;
  void parse_header(const std::vector<gb::string>& lineparts);
  bool parse_display(const gb::string& str, int* val) const;
  void bind_fields(header_type ht);
  void parse_grid(const std::vector<gb::string>& lineparts);
  void parse_datum(const std::vector<gb::string>& lineparts);
  void parse_waypoint(const std::vector<gb::string>& lineparts);
  void parse_route_header(const std::vector<gb::string>& lineparts);
  void parse_track_header(const std::vector<gb::string>& lineparts);
  void parse_route_waypoint(const std::vector<gb::string>& lineparts);
  void parse_track_waypoint(const std::vector<gb::string>& lineparts);

  /* Data Members */

  gpsbabel::TextStream* fin = nullptr;
  gpsbabel::TextStream* fout = nullptr;
  route_head* current_trk{};
  route_head* current_rte{};
  int waypoints{};
  int routepoints{};
  const Waypoint** wpt_a{};
  int wpt_a_ct{};
  grid_type grid_index{};
  int datum_index{};
  int current_line{};
  gb::string date_time_format;
  int precision = 3;
  time_t utc_offs = 0;
  gtxt_flags_t gtxt_flags{};

  std::array<std::vector<std::pair<gb::string, int>>, unknown_header> header_mapping_info;
  std::vector<gb::string> header_column_names;

  OptionString opt_datum;
  OptionString opt_dist;
  OptionString opt_temp;
  OptionString opt_date_format;
  OptionString opt_time_format;
  OptionInt opt_precision;
  OptionInt opt_utc;
  OptionString opt_grid;

  std::vector<arglist_t> garmin_txt_args = {
    { .argstring = "date", .argval = &opt_date_format, .helpstring = "Read/Write date format (i.e. yyyy/mm/dd)", .defaultvalue = "dd/mm/yyyy", .argtype = ARGTYPE_STRING },
    { .argstring = "datum", .argval = &opt_datum, .helpstring = "GPS datum (def. WGS 84)", .defaultvalue = "WGS 84", .argtype = ARGTYPE_STRING },
    { .argstring = "dist", .argval = &opt_dist, .helpstring = "Distance unit [m=metric, s=statute]", .defaultvalue = "m", .argtype = ARGTYPE_STRING },
    { .argstring = "grid", .argval = &opt_grid, .helpstring = "Write position using this grid.", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "prec", .argval = &opt_precision, .helpstring = "Precision of coordinates", .defaultvalue = "3", .argtype = ARGTYPE_INT },
    { .argstring = "temp", .argval = &opt_temp, .helpstring = "Temperature unit [c=Celsius, f=Fahrenheit]", .defaultvalue = "c", .argtype = ARGTYPE_STRING },
    { .argstring = "time", .argval = &opt_time_format, .helpstring = "Read/Write time format (i.e. HH:mm:ss xx)", .defaultvalue = "HH:mm:ss", .argtype = ARGTYPE_STRING },
    { .argstring = "utc", .argval = &opt_utc, .helpstring = "Write timestamps with offset x to UTC time", .defaultvalue = nullptr, .argtype = ARGTYPE_INT, .minvalue = "-23", .maxvalue = "+23" },
  };

  PathInfo* route_info{};
  int route_idx{};
  PathInfo* cur_info{};
};

#endif // GARMIN_TXT_H_INCLUDED_

/*
	Read files containing selected NMEA 0183 sentences.
	Based on information by Eino Uikkanenj

	Copyright (C) 2004-2015 Robert Lipe, robertlipe+source@gpsbabel.org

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
#ifndef NMEA_H_INCLUDED_
#define NMEA_H_INCLUDED_

#include <string_view>                 // for std::string_view
#include <vector>                      // for std::vector

#include "defs.h"
#include "format.h"                    // for Format
#include "gbfile.h"                    // for gbfile
#include "mkshort.h"                   // for MakeShort
#include "option.h"                    // for OptionBool, OptionString, OptionInt
#include "src/core/gbtypes.h"          // for gb::string, gb::Date, gb::Time, gb::DateTime


class NmeaFormat : public Format
{
public:
  /* Member Functions */

  std::vector<arglist_t>* get_args() override
  {
    return &nmea_args;
  }

  ff_type get_type() const override
  {
    return ff_type_file;
  }

  std::vector<ff_cap> get_cap() const override
  {
    return {
      (ff_cap)(ff_cap_read | ff_cap_write),
      (ff_cap)(ff_cap_read | ff_cap_write),
      ff_cap_none
    };
  }

  void rd_init(std::string_view fname) override;
  void read() override;
  void rd_deinit() override;
  void wr_init(std::string_view fname) override;
  void write() override;
  void wr_deinit() override;
  void rd_position_init(std::string_view fname) override;
  Waypoint* rd_position(posn_status* status) override;
  void rd_position_deinit() override;
  void wr_position_init(std::string_view fname) override;
  void wr_position(Waypoint* wpt) override;
  void wr_position_deinit() override;

  static int nmea_cksum(std::string_view buf);

private:
  /* Types */

  enum preferred_posn_type {
    gp_unknown = 0,
    gpgga,
    gplgll,
    gprmc
  };

  enum read_mode_type {
    rm_unknown = 0,
    rm_serial,
    rm_file
  };

  /* Member Functions */

  Waypoint* nmea_new_wpt();
  void nmea_add_wpt(Waypoint* wpt, route_head* trk) const;
  static void nmea_release_wpt(Waypoint* wpt);
  void nmea_set_waypoint_time(Waypoint* wpt, gb::DateTime* prev, const gb::Date& date, const gb::Time& time);
  static gb::Time nmea_parse_hms(const gb::string& str);
  void gpgll_parse(const gb::string& ibuf);
  void gpgga_parse(const gb::string& ibuf);
  void gprmc_parse(const gb::string& ibuf);
  void gpwpl_parse(const gb::string& ibuf);
  void gpzda_parse(const gb::string& ibuf);
  void gpgsa_parse(const gb::string& ibuf) const;
  void gpvtg_parse(const gb::string& ibuf) const;
  static double pcmpt_deg(int d);
  void pcmpt_parse(const gb::string& ibuf);
  void nmea_fix_timestamps(route_head* track);
  static bool notalkerid_strmatch(const gb::string& s1, const char* sentenceFormatterMnemonicCode);
  void nmea_parse_one_line(const gb::string& ibuf);
  static void safe_print(const gb::string& b);
  int hunt_sirf();
  void nmea_wayptpr(const Waypoint* wpt) const;
  void nmea_track_init(const route_head* unused);
  void nmea_trackpt_pr(const Waypoint* wpt);
  void sirf_write(unsigned char* buf) const;
  void reset_sirf_to_nmea(int br);

  /* Data Members */

  gbfile* file_in{}, *file_out{};
  route_head* trk_head{};
  MakeShort* mkshort_handle{};
  preferred_posn_type posn_type{};
  read_mode_type read_mode{};
  gb::DateTime prev_datetime;
  Waypoint* curr_waypt{};
  Waypoint* last_waypt{};
  void* gbser_handle{};
  gb::string posn_fname;
  std::vector<Waypoint*> pcmpt_head;

  int without_date{};	/* number of created trackpoints without a valid date */
  gb::Date opt_tm;	/* converted "date" parameter */

  OptionBool opt_gprmc;
  OptionBool opt_gpgga;
  OptionBool opt_gpvtg;
  OptionBool opt_gpgsa;
  OptionInt snlenopt;
  OptionInt optdate;
  OptionBool getposnarg;
  OptionInt opt_sleep;
  OptionInt opt_baud;
  OptionBool opt_append;
  OptionBool opt_gisteq;
  OptionBool opt_ignorefix;

  int sleepms{};
  int getposn{};
  bool amod_waypoint{};

  gb::DateTime last_write_time;
  bool first_trkpt{};
  gb::Time last_read_time;   /* Last timestamp of GGL, GGA or RMC */
  int datum{};
  bool had_checksum{};

  int wpt_not_added_yet{};

  std::vector<arglist_t> nmea_args = {
    { .argstring = "snlen", .argval = &snlenopt, .helpstring = "Max length of waypoint name to write", .defaultvalue = "6", .argtype = ARGTYPE_INT, .minvalue = "1", .maxvalue = "64" },
    { .argstring = "gprmc", .argval = &opt_gprmc, .helpstring = "Read/write GPRMC sentences", .defaultvalue = "1", .argtype = ARGTYPE_BOOL },
    { .argstring = "gpgga", .argval = &opt_gpgga, .helpstring = "Read/write GPGGA sentences", .defaultvalue = "1", .argtype = ARGTYPE_BOOL },
    { .argstring = "gpvtg", .argval = &opt_gpvtg, .helpstring = "Read/write GPVTG sentences", .defaultvalue = "1", .argtype = ARGTYPE_BOOL },
    { .argstring = "gpgsa", .argval = &opt_gpgsa, .helpstring = "Read/write GPGSA sentences", .defaultvalue = "1", .argtype = ARGTYPE_BOOL },
    { .argstring = "date", .argval = &optdate, .helpstring = "Complete date-free tracks with given date (YYYYMMDD).", .defaultvalue = nullptr, .argtype = ARGTYPE_INT },
    { .argstring = "get_posn", .argval = &getposnarg, .helpstring = "Return current position as a waypoint", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "pause", .argval = &opt_sleep, .helpstring = "Decimal seconds to pause between groups of strings", .defaultvalue = nullptr, .argtype = ARGTYPE_INT },
    { .argstring = "append_positioning", .argval = &opt_append, .helpstring = "Append realtime positioning data to the output file instead of truncating", .defaultvalue = "0", .argtype = ARGTYPE_BOOL },
    { .argstring = "baud", .argval = &opt_baud, .helpstring = "Speed in bits per second of serial port (baud=4800)", .defaultvalue = nullptr, .argtype = ARGTYPE_INT },
    { .argstring = "gisteq", .argval = &opt_gisteq, .helpstring = "Write tracks for Gisteq Phototracker", .defaultvalue = "0", .argtype = ARGTYPE_BOOL },
    { .argstring = "ignore_fix", .argval = &opt_ignorefix, .helpstring = "Accept position fixes in gpgga marked invalid", .defaultvalue = "0", .argtype = ARGTYPE_BOOL },
  };

};
#endif // NMEA_H_INCLUDED_

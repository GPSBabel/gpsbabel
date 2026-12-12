/*
    Write points to SubRip subtitle file (for video geotagging)

    Copyright (C) 2010 Michael von Glasow, michael @t vonglasow d.t com
    Copyright (C) 2014 Gleb Smirnoff, glebius @t FreeBSD d.t org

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
#ifndef SUBRIP_H_INCLUDED_
#define SUBRIP_H_INCLUDED_

#include <optional>   // for optional
#include <vector>     // for std::vector

#include "defs.h"
#include "format.h"   // for Format
#include "option.h"   // for OptionString
#include "src/core/gbtypes.h"     // for gb::DateTime, gb::Time
#include "src/core/textstream.h"  // for TextStream


class SubripFormat : public Format
{
public:
  std::vector<arglist_t>* get_args() override
  {
    return &subrip_args;
  }

  ff_type get_type() const override
  {
    return ff_type_file;
  }

  std::vector<ff_cap> get_cap() const override
  {
    return { ff_cap_none, ff_cap_write, ff_cap_none }; // waypoints, track, route; for now, we just do tracks
  }

  void wr_init(std::string_view fname) override;
  void write() override;
  void wr_deinit() override;

private:
  /* Member Functions */

  gb::Time video_time(const gb::DateTime& dt) const;
  void subrip_prevwp_pr(const Waypoint* waypointp);
  void subrip_trkpt_pr(const Waypoint* waypointp);

  /* Data Members */

  OptionString opt_videotime;
  OptionString opt_gpstime;
  OptionString opt_gpsdate;
  OptionString opt_format;
  gb::DateTime gps_datetime;    // Date time corresponding to video video_offset_ms
  gb::DateTime video_datetime;  // Date time corresponding to video time 00:00:00,000.
  int video_offset_ms{0};
  int stnum{1};
  gpsbabel::TextStream* fout{nullptr};
  const Waypoint* prevwpp{nullptr};
  std::optional<double> vspeed;
  std::optional<double> gradient;

  std::vector<arglist_t> subrip_args = {
    { .argstring = "video_time", .argval = &opt_videotime, .helpstring = "Video position for which exact GPS time is known (hhmmss[.sss], default is 00:00:00,000)", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "gps_time", .argval = &opt_gpstime, .helpstring = "GPS time at position video_time (hhmmss[.sss], default is first timestamp of track)", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "gps_date", .argval = &opt_gpsdate, .helpstring = "GPS date at position video_time (yyyymmdd, default is first timestamp of track)", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "format", .argval = &opt_format, .helpstring = "Format for subtitles", .defaultvalue = "%s km/h %e m\\n%t %l", .argtype = ARGTYPE_STRING },
  };
};
#endif // SUBRIP_H_INCLUDED_

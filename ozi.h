/*
    OziExplorer Waypoints/Tracks/Routes
    Comma Delimited

    As described in OziExplorer Help File

    Copyright (C) 2002-2005 Robert Lipe, robertlipe+source@gpsbabel.org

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

    Reference:
    https://www.oziexplorer4.com/eng/help/fileformats.html

    According to the OZI Explorer developer:
    "There is no specified character set, it defaults to whatever 8 bit
     character set "Windows" defaults to - normally CP-1252 but can vary
     depending on Windows regional settings."

    According to the reference, for some text fields:
    "comma's not allowed in text fields, character 209 can be used instead
     and a comma will be substituted."
    This could work for windows-1252, but not for utf-8.
    We don't support any special handling for character 209.

 */
#ifndef OZI_H_INCLUDED_
#define OZI_H_INCLUDED_

#include <vector>                 // for std::vector

#include "defs.h"
#include "format.h"               // for Format
#include "formspec.h"             // for FormatSpecificData, kFsOzi
#include "mkshort.h"              // for MakeShort
#include "option.h"               // for OptionString, OptionBool
#include "src/core/gbtypes.h"     // for gb::string
#include "src/core/textstream.h"  // for TextStream


class OziFormat : public Format
{
public:
  std::vector<arglist_t>* get_args() override
  {
    return &ozi_args;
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

  struct ozi_fsdata : FormatSpecificData {
    ozi_fsdata() : FormatSpecificData(kFsOzi) {}

    ozi_fsdata* clone() const override
    {
      return new ozi_fsdata(*this);
    }

    int fgcolor{0};
    int bgcolor{65535};
  };

  /* Member Functions */

  void ozi_open_io(std::string_view fname, bool for_write);
  void ozi_close_io();
  ozi_fsdata* ozi_alloc_fsdata();
  static gb::string ozi_get_time_str(const Waypoint* waypointp);
  static void ozi_set_time_str(const gb::string& str, Waypoint* waypointp);
  void ozi_convert_datum(Waypoint* wpt) const;
  void ozi_openfile(std::string_view fname);
  void ozi_track_hdr(const route_head* rte);
  void ozi_track_disp(const Waypoint* waypointp);
  void ozi_track_pr();
  void ozi_route_hdr(const route_head* rte);
  void ozi_route_disp(const Waypoint* waypointp);
  void ozi_route_pr();
  void ozi_init_units(int direction);
  void ozi_parse_waypt(int field, const gb::string& str, Waypoint* wpt_tmp, ozi_fsdata* fsdata) const;
  void ozi_parse_track(int field, const gb::string& str, Waypoint* wpt_tmp, char* trk_name);
  static void ozi_parse_routepoint(int field, const gb::string& str, Waypoint* wpt_tmp);
  void ozi_parse_routeheader(int field, const gb::string& str);
  void ozi_waypt_pr(const Waypoint* wpt, int index);

  /* Data Members */

  gpsbabel::TextStream* stream = nullptr;

  MakeShort* mkshort_handle{};
  route_head* trk_head{};
  route_head* rte_head{};

  int track_out_count{};
  int route_out_count{};
  int route_wpt_count{};
  int new_track{};

  OptionInt snlenopt;
  OptionBool snwhiteopt;
  OptionBool snupperopt;
  OptionBool snuniqueopt;
  OptionString wptfgcolor;
  OptionString wptbgcolor;
  OptionBool pack_opt;
  int datum{};
  OptionDouble proximityarg{true};
  double proximity{};
  OptionString altunit_opt;
  OptionString proxunit_opt;
  char altunit{};
  char proxunit{};
  double alt_scale{};
  double prox_scale{};
  OptionString opt_codec;

  std::vector<arglist_t> ozi_args = {
    { .argstring = "pack", .argval = &pack_opt, .helpstring = "Write all tracks into one file", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "snlen", .argval = &snlenopt, .helpstring = "Max synthesized shortname length", .defaultvalue = "32", .argtype = ARGTYPE_INT, .minvalue = "1", .maxvalue = nullptr },
    { .argstring = "snwhite", .argval = &snwhiteopt, .helpstring = "Allow whitespace synth. shortnames", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "snupper", .argval = &snupperopt, .helpstring = "UPPERCASE synth. shortnames", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "snunique", .argval = &snuniqueopt, .helpstring = "Make synth. shortnames unique", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "wptfgcolor", .argval = &wptfgcolor, .helpstring = "Waypoint foreground color", .defaultvalue = "black", .argtype = ARGTYPE_STRING },
    { .argstring = "wptbgcolor", .argval = &wptbgcolor, .helpstring = "Waypoint background color", .defaultvalue = "yellow", .argtype = ARGTYPE_STRING },
    { .argstring = "proximity", .argval = &proximityarg, .helpstring = "Proximity distance", .defaultvalue = "0", .argtype = ARGTYPE_STRING },
    { .argstring = "altunit", .argval = &altunit_opt, .helpstring = "Unit used in altitude values", .defaultvalue = "feet", .argtype = ARGTYPE_STRING },
    { .argstring = "proxunit", .argval = &proxunit_opt, .helpstring = "Unit used in proximity values", .defaultvalue = "miles", .argtype = ARGTYPE_STRING },
    { .argstring = "codec", .argval = &opt_codec, .helpstring = "codec to use for reading and writing strings (default windows-1252)", .defaultvalue = "windows-1252", .argtype = ARGTYPE_STRING },
  };

  gpsdata_type ozi_objective{unknown_gpsdata};

  gb::string ozi_ofname;
};
#endif // OZI_H_INCLUDED_

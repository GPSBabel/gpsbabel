/*
    Output only format for Human Readable formats.

    Copyright (C) 2004 Scott Brynen, scott (at) brynen.com
    Copyright (C) 2002 Robert Lipe, robertlipe+source@gpsbabel.org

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
#ifndef HTML_H_INCLUDED_
#define HTML_H_INCLUDED_

#include <vector>                // for std::vector

#include "defs.h"
#include "format.h"               // for Format
#include "mkshort.h"              // for MakeShort
#include "option.h"               // for OptionString, OptionBool
#include "src/core/textstream.h"  // for TextStream


class HtmlFormat : public Format
{
public:
  std::vector<arglist_t>* get_args() override
  {
    return &html_args;
  }

  ff_type get_type() const override
  {
    return ff_type_file;
  }

  std::vector<ff_cap> get_cap() const override
  {
    /*          waypoints,      tracks,      routes */
    return { ff_cap_write, ff_cap_none, ff_cap_none };
  }

  void wr_init(std::string_view fname) override;
  void write() override;
  void wr_deinit() override;

private:
  /* Member Functions */

  static gb::string create_id(int sequence_number);
  void html_disp(const Waypoint* wpt) const;
  void html_index(const Waypoint* wpt) const;

  /* Data Members */

  gpsbabel::TextStream* file_out{nullptr};
  MakeShort* mkshort_handle{};

  int waypoint_number{};

  OptionString opt_stylesheet;
  OptionBool html_encrypt;
  OptionBool includelogs;
  OptionString opt_degformat;
  OptionString opt_altunits;
  char degformat{};
  char altunits {};

  std::vector<arglist_t> html_args = {
    { .argstring = "stylesheet", .argval = &opt_stylesheet, .helpstring = "Path to HTML style sheet", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "encrypt", .argval = &html_encrypt, .helpstring = "Encrypt hints using ROT13", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "logs", .argval = &includelogs, .helpstring = "Include groundspeak logs if present", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "degformat", .argval = &opt_degformat, .helpstring = "Degrees output as 'ddd', 'dmm'(default) or 'dms'", .defaultvalue = "dmm", .argtype = ARGTYPE_STRING },
    { .argstring = "altunits", .argval = &opt_altunits, .helpstring = "Units for altitude (f)eet or (m)etres", .defaultvalue = "m", .argtype = ARGTYPE_STRING },
  };

};
#endif // HTML_H_INCLUDED_

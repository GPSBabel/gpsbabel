/*
    Output only format for Human Readable formats.

    Copyright (C) 2004 Scott Brynen, scott (at) brynen.com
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
#ifndef TEXT_H_INCLUDED_
#define TEXT_H_INCLUDED_

#include <vector>                // for std::vector

#include "defs.h"
#include "format.h"               // for Format
#include "mkshort.h"              // for MakeShort
#include "option.h"               // for OptionBool, OptionString
#include "src/core/textstream.h"  // for TextStream


class TextFormat : public Format
{
public:
  std::vector<arglist_t>* get_args() override
  {
    return &text_args;
  }

  ff_type get_type() const override
  {
    return ff_type_file;
  }

  std::vector<ff_cap> get_cap() const override
  {
    /*          waypoints,      tracks,      routes */
    return { ff_cap_write, ff_cap_none, ff_cap_none};
  }

  void wr_init(std::string_view fname) override;
  void write() override;
  void wr_deinit() override;

private:
  /* Member Functions */

  void text_disp(const Waypoint* wpt);

  /* Data Members */

  gpsbabel::TextStream* file_out{nullptr};
  MakeShort* mkshort_handle{};

  OptionBool suppresssep;
  OptionBool txt_encrypt;
  OptionBool includelogs;
  OptionString opt_degformat;
  OptionString opt_altunits;
  OptionBool split_output;
  char degformat{};
  char altunits{};
  int waypoint_count{};
  std::string output_name;

  std::vector<arglist_t> text_args = {
    { .argstring = "nosep", .argval = &suppresssep, .helpstring = "Suppress separator lines between waypoints", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "encrypt", .argval = &txt_encrypt, .helpstring = "Encrypt hints using ROT13", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "logs", .argval = &includelogs, .helpstring = "Include groundspeak logs if present", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "degformat", .argval = &opt_degformat, .helpstring = "Degrees output as 'ddd', 'dmm'(default) or 'dms'", .defaultvalue = "dmm", .argtype = ARGTYPE_STRING },
    { .argstring = "altunits", .argval = &opt_altunits, .helpstring = "Units for altitude (f)eet or (m)etres", .defaultvalue = "m", .argtype = ARGTYPE_STRING },
    { .argstring = "splitoutput", .argval = &split_output, .helpstring = "Write each waypoint in a separate file", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL }

  };
};
#endif // TEXT_H_INCLUDED_

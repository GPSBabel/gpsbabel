/*
    Discard points based on high Degree of Precision (DOP) values.

    Copyright (C) 2005-2014 Robert Lipe, robertlipe+source@gpsbabel.org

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

#ifndef DISCARD_H_INCLUDED_
#define DISCARD_H_INCLUDED_

#include <regex>
#include <vector>             // for std::vector

#include "defs.h"              // for arglist_t, ARGTYPE_BEGIN_REQ, ARGTYPE_STRING, ARGTYPE_BOOL, ARGTYPE_INT, ARGTYPE_FLOAT, route_head, ARGTYPE_END_REQ, Waypoint, gpsdata_type
#include "filter.h"            // for Filter
#include "option.h"            // for OptionString, OptionBool

#if FILTERS_ENABLED
class DiscardFilter:public Filter
{
public:
  std::vector<arglist_t>* get_args() override
  {
    return &args;
  }
  void init() override;
  void process() override;

private:
  /* Member Functions */

  void fix_process_wpt(const Waypoint* wpt);
  static std::regex generateRegExp(std::string_view glob_pattern);

  /* Data Members */

  OptionDouble hdopopt;
  OptionDouble vdopopt;
  OptionBool andopt;
  OptionInt satopt;
  OptionBool fixnoneopt;
  OptionBool fixunknownopt;
  OptionInt eleminopt;
  OptionInt elemaxopt;
  OptionString nameopt;
  std::regex name_regex;
  OptionString descopt;
  std::regex desc_regex;
  OptionString cmtopt;
  std::regex cmt_regex;
  OptionString iconopt;
  std::regex icon_regex;

  double hdopf{};
  double vdopf{};
  int satpf{};
  int eleminpf{};
  int elemaxpf{};

  std::vector<arglist_t> args = {
    { .argstring = "hdop", .argval = &hdopopt, .helpstring = "Suppress points with higher hdop", .defaultvalue = "-1.0", .argtype = ARGTYPE_BEGIN_REQ | ARGTYPE_FLOAT },
    { .argstring = "vdop", .argval = &vdopopt, .helpstring = "Suppress points with higher vdop", .defaultvalue = "-1.0", .argtype = ARGTYPE_END_REQ | ARGTYPE_FLOAT },
    { .argstring = "hdopandvdop", .argval = &andopt, .helpstring = "Link hdop and vdop suppression with AND", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "sat", .argval = &satopt, .helpstring = "Minimum sats to keep points", .defaultvalue = "-1", .argtype = ARGTYPE_BEGIN_REQ | ARGTYPE_INT },
    { .argstring = "fixnone", .argval = &fixnoneopt, .helpstring = "Suppress points without fix", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "fixunknown", .argval = &fixunknownopt, .helpstring = "Suppress points with unknown fix", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "elemin", .argval = &eleminopt, .helpstring = "Suppress points below given elevation in meters", .defaultvalue = nullptr, .argtype = ARGTYPE_BEGIN_REQ | ARGTYPE_INT },
    { .argstring = "elemax", .argval = &elemaxopt, .helpstring = "Suppress points above given elevation in meters", .defaultvalue = nullptr, .argtype = ARGTYPE_BEGIN_REQ | ARGTYPE_INT },
    { .argstring = "matchname", .argval = &nameopt, .helpstring = "Suppress points where name matches given name", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "matchdesc", .argval = &descopt, .helpstring = "Suppress points where description matches given name", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "matchcmt", .argval = &cmtopt, .helpstring = "Suppress points where comment matches given name", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "matchicon", .argval = &iconopt, .helpstring = "Suppress points where type matches given name", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
  };

};

#endif
#endif // DISCARD_H_INCLUDED_

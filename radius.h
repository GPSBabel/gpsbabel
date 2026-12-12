/*
    Radius Filter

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

#ifndef RADIUS_H_INCLUDED_
#define RADIUS_H_INCLUDED_

#include <vector>    // for std::vector

#include "defs.h"     // for arglist_t, ARGTYPE_FLOAT, ARGTYPE_REQUIRED, ARGTYPE_BOOL, ARGTYPE_INT, ARGTYPE_STRING, Waypoint
#include "filter.h"   // for Filter
#include "option.h"  // for OptionString, OptionBool

#if FILTERS_ENABLED

class RadiusFilter:public Filter
{
public:
  std::vector<arglist_t>* get_args() override
  {
    return &args;
  }
  void init() override;
  void process() override;
  void deinit() override;

private:
  /* Types */

  struct extra_data {
    double distance;
  };

  /* Member Functions */

  /* Data Members */

  double pos_dist{};
  OptionDouble distopt{true};
  OptionDouble latopt;
  OptionDouble lonopt;
  OptionBool exclopt;
  OptionBool nosort;
  OptionInt maxctarg;
  OptionString routename;
  int maxct{};

  Waypoint* home_pos{};

  std::vector<arglist_t> args = {
    { .argstring = "lat", .argval = &latopt, .helpstring = "Latitude for center point (D.DDDDD)", .defaultvalue = nullptr, .argtype = ARGTYPE_FLOAT | ARGTYPE_REQUIRED },
    { .argstring = "lon", .argval = &lonopt, .helpstring = "Longitude for center point (D.DDDDD)", .defaultvalue = nullptr, .argtype = ARGTYPE_FLOAT | ARGTYPE_REQUIRED },
    { .argstring = "distance", .argval = &distopt, .helpstring = "Maximum distance from center", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING | ARGTYPE_REQUIRED },
    { .argstring = "exclude", .argval = &exclopt, .helpstring = "Exclude points close to center", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "nosort", .argval = &nosort, .helpstring = "Inhibit sort by distance to center", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "maxcount", .argval = &maxctarg, .helpstring = "Output no more than this number of points", .defaultvalue = nullptr, .argtype = ARGTYPE_INT, .minvalue = "1", .maxvalue = nullptr },
    { .argstring = "asroute", .argval = &routename, .helpstring = "Put resulting waypoints in route of this name", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING, .minvalue = nullptr, .maxvalue = nullptr },
  };

};
#endif // FILTERS_ENABLED
#endif // RADIUS_H_INCLUDED_

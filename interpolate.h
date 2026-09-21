/*
    Interpolate filter

    Copyright (C) 2002,2023 Robert Lipe, robertlipe+source@gpsbabel.org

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

#ifndef INTERPOLATE_H_INCLUDED_
#define INTERPOLATE_H_INCLUDED_

#include <vector>   // for std::vector

#include "defs.h"    // for arglist_t, ARGTYPE_BEGIN_EXCL, ARG...
#include "filter.h"  // for Filter
#include "option.h"  // for OptionString, OptionBool

#if FILTERS_ENABLED

class InterpolateFilter:public Filter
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

  void process_rte(route_head* rte);

  /* Data Members */

  OptionDouble opt_time;
  double max_time_step{0};
  OptionDouble opt_dist{true};
  double max_dist_step{0};
  OptionBool opt_route;

  std::vector<arglist_t> args = {
    { .argstring = "time", .argval = &opt_time, .helpstring = "Time interval in seconds", .defaultvalue = nullptr, .argtype = ARGTYPE_BEGIN_EXCL | ARGTYPE_BEGIN_REQ | ARGTYPE_FLOAT, .minvalue = "0", .maxvalue = nullptr },
    { .argstring = "distance", .argval = &opt_dist, .helpstring = "Distance interval", .defaultvalue = nullptr, .argtype = ARGTYPE_END_EXCL | ARGTYPE_END_REQ | ARGTYPE_STRING },
    { .argstring = "route", .argval = &opt_route, .helpstring = "Interpolate routes instead", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
  };

};
#endif // FILTERS_ENABLED
#endif // INTERPOLATE_H_INCLUDED_

/*
    Add route points before and after a bend.

    Copyright (C) 2011 Fernando Arbeiza, fernando.arbeiza@gmail.com
    Copyright (C) 2011 Robert Lipe, robertlipe+source@gpsbabel.org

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

#ifndef BEND_H_INCLUDED_
#define BEND_H_INCLUDED_

#include <vector>   // for std::vector

#include "defs.h"    // for route_head (ptr only), ARGTYPE_FLOAT
#include "filter.h"  // for Filter
#include "option.h"  // for OptionString

#if FILTERS_ENABLED

class BendFilter:public Filter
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
  OptionDouble distopt;
  OptionDouble minangleopt;

  double maxDist{};
  double minAngle{};

  RouteList* routes_orig = nullptr;

  std::vector<arglist_t> args = {
    { .argstring = "distance", .argval = &distopt, .helpstring = "Distance to the bend in meters where the new points will be added", .defaultvalue = "25", .argtype = ARGTYPE_FLOAT },
    { .argstring = "minangle", .argval = &minangleopt, .helpstring = "Minimum bend angle in degrees", .defaultvalue = "5", .argtype = ARGTYPE_FLOAT },
  };

  Waypoint* create_wpt_dest(const Waypoint* wpt_orig, const Waypoint* wpt_orig_adj) const;
  int is_small_angle(const Waypoint* wpt_orig,
                     const Waypoint* wpt_orig_prev,
                     const Waypoint* wpt_orig_next) const;
  void process_route(const route_head* route_orig, route_head* route_dest);
  void process_route_orig(const route_head* route_orig);

};

#endif // FILTERS_ENABLED
#endif // BEND_H_INCLUDED_

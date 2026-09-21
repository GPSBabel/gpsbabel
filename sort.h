/*
    Arbitrary Sorting Filter(s)

    Copyright (C) 2004 Robert Lipe, robertlipe+source@gpsbabel.org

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

#ifndef SORT_H_INCLUDED_
#define SORT_H_INCLUDED_

#include <vector>   // for std::vector

#include "defs.h"    // for arglist_t, ARGTYPE_BOOL, Waypoint
#include "filter.h"  // for Filter
#include "option.h"  // for OptionBool


#if FILTERS_ENABLED

class SortFilter:public Filter
{
public:

  /* Member Functions */

  std::vector<arglist_t>* get_args() override
  {
    return &args;
  }
  void init() override;
  void process() override;

private:

  /* Types */

  enum class SortModeWpt {
    none,
    description,
    gcid,
    shortname,
    time
  };

  enum class SortModeRteHd {
    none,
    description,
    name,
    number
  };

  /* Member Functions */

  static bool sort_comp_wpt_by_description(const Waypoint* a, const Waypoint* b);
  static bool sort_comp_wpt_by_gcid(const Waypoint* a, const Waypoint* b);
  static bool sort_comp_wpt_by_shortname(const Waypoint* a, const Waypoint* b);
  static bool sort_comp_wpt_by_time(const Waypoint* a, const Waypoint* b);
  static bool sort_comp_rh_by_description(const route_head* a, const route_head* b);
  static bool sort_comp_rh_by_name(const route_head* a, const route_head* b);
  static bool sort_comp_rh_by_number(const route_head* a, const route_head* b);

  /* Data Members */

  SortModeWpt wpt_sort_mode{SortModeWpt::none};	/* How are we sorting these? */
  SortModeRteHd rte_sort_mode{SortModeRteHd::none};	/* How are we sorting these? */
  SortModeRteHd trk_sort_mode{SortModeRteHd::none};	/* How are we sorting these? */

  OptionBool opt_sm_gcid;
  OptionBool opt_sm_shortname;
  OptionBool opt_sm_description;
  OptionBool opt_sm_time;
  OptionBool opt_sm_rtenum;
  OptionBool opt_sm_rtename;
  OptionBool opt_sm_rtedesc;
  OptionBool opt_sm_trknum;
  OptionBool opt_sm_trkname;
  OptionBool opt_sm_trkdesc;

  std::vector<arglist_t> args = {
    { .argstring = "description", .argval = &opt_sm_description, .helpstring = "Sort waypoints by description", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "gcid", .argval = &opt_sm_gcid, .helpstring = "Sort waypoints by numeric geocache ID", .defaultvalue = nullptr, .argtype = ARGTYPE_BEGIN_EXCL | ARGTYPE_BOOL },
    { .argstring = "shortname", .argval = &opt_sm_shortname, .helpstring = "Sort waypoints by short name", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "time", .argval = &opt_sm_time, .helpstring = "Sort waypoints by time", .defaultvalue = nullptr, .argtype = ARGTYPE_END_EXCL | ARGTYPE_BOOL },
    { .argstring = "rtedesc", .argval = &opt_sm_rtedesc, .helpstring = "Sort routes by description", .defaultvalue = nullptr, .argtype = ARGTYPE_END_EXCL | ARGTYPE_BOOL },
    { .argstring = "rtename", .argval = &opt_sm_rtename, .helpstring = "Sort routes by name", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "rtenum", .argval = &opt_sm_rtenum, .helpstring = "Sort routes by number", .defaultvalue = nullptr, .argtype = ARGTYPE_BEGIN_EXCL | ARGTYPE_BOOL },
    { .argstring = "trkdesc", .argval = &opt_sm_trkdesc, .helpstring = "Sort tracks by description", .defaultvalue = nullptr, .argtype = ARGTYPE_END_EXCL | ARGTYPE_BOOL },
    { .argstring = "trkname", .argval = &opt_sm_trkname, .helpstring = "Sort tracks by name", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "trknum", .argval = &opt_sm_trknum, .helpstring = "Sort tracks by number", .defaultvalue = nullptr, .argtype = ARGTYPE_BEGIN_EXCL | ARGTYPE_BOOL },
  };

};
#endif // FILTERS_ENABLED
#endif // SORT_H_INCLUDED_

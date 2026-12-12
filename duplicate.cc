/*
    exact duplicate point filter utility.

    Copyright (C) 2002-2023 Robert Lipe, robertlipe+source@gpsbabel.org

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

#include "duplicate.h"

#include <unordered_map>
#include <utility>               // for as_const
#include <vector>

#include "defs.h"


#if FILTERS_ENABLED

void DuplicateFilter::init()
{
  if (!lcopt && !snopt) {
    gbFatal("one or both of the shortname and location options are required.\n");
  }
}

void DuplicateFilter::process()
{
  std::unordered_map<gb::string, std::vector<Waypoint*>> wpthash;
  for (Waypoint* waypointp : std::as_const(*global_waypoint_list)) {

    gb::string key;
    if (lcopt) {
      /* The degrees2ddmm stuff is a feeble attempt to
       * get everything rounded the same way in a precision
       * that's "close enough" for determining duplicates.
       */
      char buf[64];
      snprintf(buf, sizeof(buf), "%11.3f%11.3f",
               degrees2ddmm(waypointp->latitude),
               degrees2ddmm(waypointp->longitude));
      key = buf;
    }

    if (snopt) {
      key.append(waypointp->shortname);
    }

    wpthash[key].push_back(waypointp);
  }

  for (const auto& [key, values] : wpthash) {
    if (values.size() > 1) {
      Waypoint* wptfirst = values.front(); // first inserted
      if (correct_coords) {
        Waypoint* wptlast = values.back(); // last inserted
        wptfirst->latitude = wptlast->latitude;
        wptfirst->longitude = wptlast->longitude;
      }
      for (Waypoint* wpt : values) {
        if (purge_duplicates || (wpt != wptfirst)) {
          wpt->wpt_flags.marked_for_deletion = 1;
        }
      }
    }
  }
  del_marked_wpts();
}

#endif

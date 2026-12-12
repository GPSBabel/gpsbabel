/*
  Support reading the device-local Google Maps Timeline export ("Timeline.json").

  Copyright (C) 2026 Tyler MacDonald, tyler@macdonald.name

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
  Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA  02110-1301,
  USA.
*/
#ifndef GOOGLETIMELINE_H_INCLUDED_
#define GOOGLETIMELINE_H_INCLUDED_

#include <vector>                // for std::vector

#include "defs.h"
#include "format.h"              // for Format
#include "src/core/json_shim.h"  // for gb::JsonShim

/*
 * Reads the device-local Google Maps Timeline export (a single "Timeline.json"
 * with a top-level "semanticSegments" array), the format Google switched to after
 * retiring the Takeout Location History download. For the older Takeout structure
 * (a "timelineObjects" array, or per-year folders) use the "googletakeout" format.
 *
 * Read-only.
 */
class GoogleTimelineFormat : public Format
{
public:
  using Format::Format;

  /* Member functions */
  std::vector<arglist_t>* get_args() override
  {
    return &googletimeline_args;
  }

  ff_type get_type() const override
  {
    return ff_type_file;
  }

  std::vector<ff_cap> get_cap() const override
  {
    /* waypoints (visits), tracks (paths/activities), no routes */
    return { ff_cap_read, ff_cap_read, ff_cap_none };
  }

  void rd_init(std::string_view fname) override
  {}
  void read() override;

private:
  /* Constants — top level */
  static constexpr char SEMANTIC_SEGMENTS[] = "semanticSegments";
  static constexpr char START_TIME[] = "startTime";
  static constexpr char END_TIME[] = "endTime";

  /* Constants — the three semanticSegment sub-types */
  static constexpr char VISIT[] = "visit";
  static constexpr char ACTIVITY[] = "activity";
  static constexpr char TIMELINE_PATH[] = "timelinePath";

  /* Constants — fields within the sub-types */
  static constexpr char TOP_CANDIDATE[] = "topCandidate";
  static constexpr char PLACE_LOCATION[] = "placeLocation";
  static constexpr char LATLNG[] = "latLng";
  static constexpr char SEMANTIC_TYPE[] = "semanticType";
  static constexpr char PLACE_ID[] = "placeId";
  static constexpr char POINT[] = "point";
  static constexpr char TIME[] = "time";
  static constexpr char START[] = "start";
  static constexpr char END[] = "end";
  static constexpr char TYPE[] = "type";
  static constexpr char PARKING[] = "parking";
  static constexpr char LOCATION[] = "location";


  // Parse a "lat°, lng°" decimal-degree string. Returns false (and leaves lat/lon
  // untouched) on a malformed value.
  static bool parse_latlng(std::string_view s, double& lat, double& lon);
  static gb::DateTime parse_time(std::string_view s);
  static Waypoint* make_waypoint(double lat, double lon, std::string_view shortname = {},
                                 std::string_view description = {}, std::string_view time_str = {});
  static bool track_maybe_add_wpt(route_head* route, Waypoint* waypoint);
  static void title_case(gb::string& title);
  // Returns true if a waypoint was added, false if the visit had no usable
  // coordinate and was skipped.
  static bool add_visit(const gb::JsonObject& visit, std::string_view start_time);
  static int add_activity(const gb::JsonObject& activity, std::string_view start_time,
                          std::string_view end_time);
  // Returns true if a parking waypoint was added, false if the activity had no
  // parking location or an unusable one.
  static bool add_parking(const gb::JsonObject& activity);
  static int add_timeline_path(const gb::JsonArray& path, std::string_view track_name);

  /* Data Members */
  std::vector<arglist_t> googletimeline_args;
};

#endif /* GOOGLETIMELINE_H_INCLUDED_ */

/*
  Support reading Google Takeout Timeline Location History JSON format.

  Copyright (C) 2023 Tyler MacDonald, tyler@macdonald.name
  Copyright (C) 2023 Robert Lipe, robertlipe+source@gpsbabel.org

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
#ifndef GOOGLETAKEOUT_H_INCLUDED_
#define GOOGLETAKEOUT_H_INCLUDED_

#include <deque>
#include <vector>

#include "defs.h"
#include "format.h"        // for Format
#include "src/core/json_shim.h"

/*
 * Reads Location History JSON files and return each timelineObject
 * that should be processed.
 *
 * TODO: Allow date ranges
 */
/* Read-only Google Timeline Location History gpsbabel Format */
class GoogleTakeoutFormat : public Format
{
public:
  using Format::Format;

  /* Member functions */
  std::vector<arglist_t>* get_args() override
  {
    return &googletakeout_args;
  }

  ff_type get_type() const override
  {
    return ff_type_file;
  }

  std::vector<ff_cap> get_cap() const override
  {
    return { ff_cap_read, ff_cap_read, ff_cap_none };
  }

  void rd_init(std::string_view filename) override
  {
    fname = filename;
  }
  void read() override;

private:
  gb::string fname;
  /* Constants */

  static constexpr char TIMELINE_OBJECTS[] = "timelineObjects";
  static constexpr char PLACE_VISIT[] = "placeVisit";
  static constexpr char ACTIVITY_SEGMENT[] = "activitySegment";
  static constexpr char ACTIVITY_TYPE[] = "activityType";
  static constexpr char LOCATION[] = "location";
  static constexpr char LOCATION_LATE7[] = "latitudeE7";
  static constexpr char LOCATION_LONE7[] = "longitudeE7";
  static constexpr char NAME[] = "name";
  static constexpr char ADDRESS[] = "address";
  static constexpr char DURATION[] = "duration";
  static constexpr char START_TIMESTAMP[] = "startTimestamp";
  static constexpr char START_LOCATION[] = "startLocation";
  static constexpr char END_TIMESTAMP[] = "endTimestamp";
  static constexpr char END_LOCATION[] = "endLocation";
  static constexpr char TIMESTAMP[] = "timestamp";
  static constexpr char SIMPLE_PATH[] = "simplifiedRawPath";
  static constexpr char POINTS[] = "points";
  static constexpr char WAYPOINT_PATH[] = "waypointPath";
  static constexpr char WAYPOINTS [] = "waypoints";
  // for some reason that probably only a former Google engineer knows,;
  // we use[] = "latE7"/"lngE7" here instead of "latitudeE7"/"longitudeE7".;
  // +10 points for brevity, but -100 points for inconsistency.;
  static constexpr char LATE7[] = "latE7";
  static constexpr char LONE7[] = "lngE7";

  /* Types */

  class GoogleTakeoutInputStream
  {
  public:
    /* Special Member Functions */
    GoogleTakeoutInputStream() = default;
    GoogleTakeoutInputStream(std::string_view source) : sources({gb::string(source)}) {}

    /* Member Functions */

    // Returns the next timelineObject, or a null JsonValue if we're at the end
    gb::JsonValue next();

  private:
    /* Member Functions */

    static std::vector<gb::JsonObject> readJson(std::string_view source);
    static std::vector<gb::string> readDir(std::string_view source);
    void loadSource(std::string_view source);

    /* Data Members */

    std::deque<gb::string> sources;
    std::deque<gb::JsonObject> timelineObjects;
  };

  /* Member Functions */


  static Waypoint* takeout_waypoint(int lat_e7, int lon_e7,
                                    std::string_view shortname = {},
                                    std::string_view description = {},
                                    std::string_view start_str = {});
  static bool track_maybe_add_wpt(route_head* route, Waypoint* waypoint);
  static void title_case(gb::string& title);
  static void add_place_visit(const gb::JsonObject& placeVisit);
  static int add_activity_segment(const gb::JsonObject& activitySegment);

  /* Data Members */

  std::vector<arglist_t> googletakeout_args;
};

#endif /* GOOGLETAKEOUT_H_INCLUDED_ */

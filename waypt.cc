/*
    Perform various operations on waypoints.

    Copyright (C) 2002-2013 Robert Lipe, robertlipe+source@gpsbabel.org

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

#include <algorithm>            // for find, as_const
#include <cassert>              // for assert
#include <cmath>                // for fabs
#include <cstdio>               // for fflush, fprintf, stdout
#include <iterator>             // for next
#include <utility>              // for as_const
#include <vector>               // for vector

#include "defs.h"
#include "formspec.h"           // for FormatSpecificDataList
#include "garmin_fs.h"          // for garmin_ilink_t, garmin_fs_t
#include "geocache.h"           // for Geocache
#include "grtcirc.h"            // for RAD, gcdist, heading_true_degrees, radtometers
#include "session.h"            // for curr_session, session_t
#include "src/core/logging.h"   // for FatalMsg


WaypointList* global_waypoint_list;

Geocache Waypoint::empty_gc_data;

void
waypt_init()
{
  global_waypoint_list = new WaypointList;
}

void
waypt_add(Waypoint* wpt)
{
  global_waypoint_list->waypt_add(wpt);
}

void
waypt_del(Waypoint* wpt)
{
  global_waypoint_list->waypt_del(wpt);
}

void
del_marked_wpts()
{
  global_waypoint_list->del_marked_wpts();
}

int
waypt_count()
{
  return global_waypoint_list->count();
}

void
waypt_status_disp(int total_ct, int myct)
{
  // If we use logging the first update will have this info trailing the
  // "id: " output by qFormatLogMessage but subsequent updates will not.
  fprintf(stderr, "%d/%d/%d\r", myct*100/total_ct, myct, total_ct);
  fflush(stderr);
}

void
waypt_init_bounds(bounds* bounds)
{
  /* Set data out of bounds so that even one waypoint will reset */
  bounds->max_lat = -9999;
  bounds->max_lon = -9999;
  bounds->min_lat = 9999;
  bounds->min_lon = 9999;
  bounds->max_alt = unknown_alt;
  bounds->min_alt = -unknown_alt;
}

bool
waypt_bounds_valid(bounds* bounds)
{
  /* Returns true if bb has any 'real' data in it */
  return bounds->max_lat > -9999;
}

/*
 * Recompute bounding box based on new position point.
 */
void
waypt_add_to_bounds(bounds* bounds, const Waypoint* waypointp)
{
  if (waypointp->latitude > bounds->max_lat) {
    bounds->max_lat = waypointp->latitude;
  }
  if (waypointp->longitude > bounds->max_lon) {
    bounds->max_lon = waypointp->longitude;
  }
  if (waypointp->latitude < bounds->min_lat) {
    bounds->min_lat = waypointp->latitude;
  }
  if (waypointp->longitude < bounds->min_lon) {
    bounds->min_lon = waypointp->longitude;
  }
  if (waypointp->altitude != unknown_alt) {
    if (waypointp->altitude < bounds->min_alt) {
      bounds->min_alt = waypointp->altitude;
    }
    if (waypointp->altitude > bounds->max_alt) {
      bounds->max_alt = waypointp->altitude;
    }
  }
}


/*
 *  Makes another pass over the data to compute bounding
 *  box data and populates bounding box information.
 */

void
waypt_compute_bounds(bounds* bounds)
{
  global_waypoint_list->waypt_compute_bounds(bounds);
}

Waypoint*
find_waypt_by_name(std::string_view name)
{
  return global_waypoint_list->find_waypt_by_name(name);
}

void
waypt_flush_all()
{
  global_waypoint_list->flush();
}

void
waypt_deinit()
{
  waypt_flush_all();
  delete global_waypoint_list;
}

void
waypt_append(WaypointList* src)
{
  src->copy(&global_waypoint_list);
}

void
waypt_backup(WaypointList** head_bak)
{
  global_waypoint_list->copy(head_bak);
}

void
waypt_restore(WaypointList* head_bak)
{
  global_waypoint_list->restore(head_bak);
}

void
waypt_swap(WaypointList& other)
{
  global_waypoint_list->swap(other);
}

void
waypt_add_url(Waypoint* wpt, const gb::string& link, const gb::string& url_link_text, const gb::string& url_link_type)
{
  wpt->AddUrlLink(UrlLink(link, url_link_text, url_link_type));
}

// TODO: change inputs to PositionDeg?
double
gcgeodist(const double lat1, const double lon1,
          const double lat2, const double lon2)
{
 return radtometers(gcdist(PositionDeg(lat1, lon1), PositionDeg(lat2, lon2)));
}

/*
 * returns full creation_time with parts of seconds in fractional portion
 */

double
waypt_time(const Waypoint* wpt)
{
  if (!wpt->creation_time.isValid()) {
    return 0.0;
  } else {
    return ((double)wpt->creation_time.toMSecsSinceEpoch()) / 1000.0;
  }
}

/*
 * Calculates the distance between points "A" and "B" including
 * special data (Garmin interstep links)
 * The result comes in meters.
 */

double
waypt_distance_ex(const Waypoint* A, const Waypoint* B)
{
  double res = 0;

  if ((A == nullptr) || (B == nullptr)) {
    return 0;
  }

  if (const garmin_fs_t* gmsd = garmin_fs_t::find(A); (gmsd != nullptr) && (!gmsd->ilinks.empty())) {
    auto prev_lat = A->latitude;
    auto prev_lon = A->longitude;
    for (const auto& link : gmsd->ilinks) {
      res += gcgeodist(prev_lat, prev_lon, link.lat, link.lon);
      prev_lat = link.lat;
      prev_lon = link.lon;
    }
    res += gcgeodist(gmsd->ilinks.back().lat, gmsd->ilinks.back().lon, B->latitude, B->longitude);
  } else {
    res = gcgeodist(A->latitude, A->longitude, B->latitude, B->longitude);
  }

  return res;
}

double
waypt_distance(const Waypoint* A, const Waypoint* B)
{
  if ((A == nullptr) || (B == nullptr)) {
    return 0;
  } else {
    return gcgeodist(A->latitude, A->longitude, B->latitude, B->longitude);
  }
}

/*
 * Calculates the speed between points "A" and "B" including
 * special data (Garmin interstep links)
 * The result comes in meters per second and is always positive.
 */

double
waypt_speed_ex(const Waypoint* A, const Waypoint* B)
{
  double dist = waypt_distance_ex(A, B);
  if (dist == 0) {
    return 0;
  }

  double time = fabs((double)A->creation_time.msecsTo(B->creation_time)) / 1000.0;
  if (time > 0) {
    return (dist / time);
  } else {
    return 0;
  }
}

/*
 * Calculates the speed between points "A" and "B"
 * the result comes in meters per second and is always positive
 */

double
waypt_speed(const Waypoint* A, const Waypoint* B)
{
  double dist = waypt_distance(A, B);
  if (dist == 0) {
    return 0;
  }

  double time = fabs((double)A->creation_time.msecsTo(B->creation_time)) / 1000.0;
  if (time > 0) {
    return (dist / time);
  } else {
    return 0;
  }
}

/*
 * Calculates the vertical speed between points "A" and "B"
 * the result comes in meters per second and can be negative.
 */

std::optional<double>
waypt_vertical_speed(const Waypoint* A, const Waypoint* B)
{
  if ((A->altitude != unknown_alt) && (B->altitude != unknown_alt) &&
     A->creation_time.isValid() && B->creation_time.isValid()) {
    double altitude = A->altitude - B->altitude;
    double time = fabs((double)A->creation_time.msecsTo(B->creation_time)) / 1000.0;
    if (time > 0.0) {
      return (altitude / time);
    }
  }
  return std::optional<double>(); // infinite or undefined
}

/*
 * Returns "Road Gradient" between A and B as a percentage of slope.
 */
std::optional<double>
waypt_gradient(const Waypoint* A, const Waypoint* B)
{
  if ((A->altitude != unknown_alt) && (B->altitude != unknown_alt)) {
    double dist = waypt_distance(A, B);
    double altitude = A->altitude - B->altitude;
    if (dist != 0.0) {
      return (altitude / dist) * 100.0;
    }
  }
  return std::optional<double>(); // infinite or undefined
}

/*
 * Calculates "Course True" from A to B
 */
double
waypt_course(const Waypoint* A, const Waypoint* B)
{
  if (A && B) {
    return heading_true_degrees(A->position(), B->position());
  } else {
    return 0;
  }
}

Waypoint::Waypoint() :
  geoidheight(0),
  depth(0),
  proximity(0),
  course(0),
  speed(0),
  temperature(0),
  latitude(0),  // These should probably use some invalid data, but
  longitude(0), // it looks like we have code that relies on them being zero.
  altitude(unknown_alt),
  hdop(0),
  vdop(0),
  pdop(0),
  fix(fix_unknown),
  sat(-1),
  heartrate(0),
  cadence(0),
  power(0),
  odometer_distance(0),
  gc_data(&Waypoint::empty_gc_data),
  session(curr_session()),
  extra_data(nullptr)
{
}

Waypoint::~Waypoint()
{
  if (gc_data != &Waypoint::empty_gc_data) {
    delete gc_data;
  }
  fs.FsChainDestroy();
}

Waypoint::Waypoint(const Waypoint& other) :
  geoidheight(other.geoidheight),
  depth(other.depth),
  proximity(other.proximity),
  course(other.course),
  speed(other.speed),
  temperature(other.temperature),
  opt_flags(other.opt_flags),
  latitude(other.latitude),
  longitude(other.longitude),
  altitude(other.altitude),
  shortname(other.shortname),
  description(other.description),
  notes(other.notes),
  urls(other.urls),
  icon_descr(other.icon_descr),
  creation_time(other.creation_time),
  creation_time_of_day(other.creation_time_of_day),
  wpt_flags(other.wpt_flags),
  hdop(other.hdop),
  vdop(other.vdop),
  pdop(other.pdop),
  fix(other.fix),
  sat(other.sat),
  heartrate(other.heartrate),
  cadence(other.cadence),
  power(other.power),
  odometer_distance(other.odometer_distance),
  gc_data(other.gc_data),
  session(other.session),
  extra_data(other.extra_data)
{
  // deep copy geocache data unless it is the special static empty_gc_data.
  if (other.gc_data != &Waypoint::empty_gc_data) {
    gc_data = new Geocache(*other.gc_data);
  }

  // deep copy fs chain data.
  fs = other.fs.FsChainCopy();

  // note: session is not deep copied.
  // note: extra_data is not deep copied.
}

Waypoint& Waypoint::operator=(const Waypoint& rhs)
{
  if (this != &rhs) {

    // deallocate
    if (gc_data != &Waypoint::empty_gc_data) {
      delete gc_data;
    }
    fs.FsChainDestroy();

    // allocate and copy
    latitude = rhs.latitude;
    longitude = rhs.longitude;
    altitude = rhs.altitude;
    geoidheight = rhs.geoidheight;
    depth = rhs.depth;
    proximity = rhs.proximity;
    shortname = rhs.shortname;
    description = rhs.description;
    notes = rhs.notes;
    urls = rhs.urls;
    wpt_flags = rhs.wpt_flags;
    icon_descr = rhs.icon_descr;
    creation_time = rhs.creation_time;
    creation_time_of_day = rhs.creation_time_of_day;
    hdop = rhs.hdop;
    vdop = rhs.vdop;
    pdop = rhs.pdop;
    course = rhs.course;
    speed = rhs.speed;
    fix = rhs.fix;
    sat = rhs.sat;
    heartrate = rhs.heartrate;
    cadence = rhs.cadence;
    power = rhs.power;
    temperature = rhs.temperature;
    odometer_distance = rhs.odometer_distance;
    gc_data = rhs.gc_data;
    session = rhs.session;
    extra_data = rhs.extra_data;
    // deep copy geocache data unless it is the special static empty_gc_data.
    if (rhs.gc_data != &Waypoint::empty_gc_data) {
      gc_data = new Geocache(*rhs.gc_data);
    }

    // deep copy fs chain data.
    fs = rhs.fs.FsChainCopy();

    // note: session is not deep copied.
    // note: extra_data is not deep copied.
  }

  return *this;
}

bool
Waypoint::HasUrlLink() const
{
  return urls.HasUrlLink();
}

const UrlLink&
Waypoint::GetUrlLink() const
{
  return urls.GetUrlLink();
}

void
Waypoint::AddUrlLink(const UrlLink& l)
{
  urls.AddUrlLink(l);
}

gb::string
Waypoint::CreationTimeXML() const
{
  // "No time at all" is already said by the validity flag: a waypoint
  // with no creation time has an invalid DateTime, because that is what
  // SetCreationTime() leaves behind for every waypoint that does not
  // have one.
  //
  // The epoch is a real instant and used to be dropped here as well,
  // because a zero time_t was taken to mean "no time".  That silently
  // lost the timestamp of any waypoint that happened to be at exactly
  // 1970-01-01T00:00:00Z.
  if (!creation_time.isValid()) {
    return {};
  }

  return GetCreationTime().toUTC().toPrettyString();
}

gb::DateTime
Waypoint::GetCreationTime() const
{
  return creation_time;
}

gb::Time
Waypoint::GetCreationTimeOfDay() const
{
  return creation_time_of_day;
}

// The time of day the waypoint has: the time of day of its instant if
// it has one, or the time of day it carries without a date.  The two
// are not the same thing when the zone matters: the time of day of an
// instant is in the zone of the instant, and a time of day without a
// date is in whatever zone it was read in.
gb::Time
Waypoint::GetTimeOfDay() const
{
  if (creation_time.isValid()) {
    return creation_time.time();
  }
  return creation_time_of_day;
}

void
Waypoint::SetCreationTime(const gb::DateTime& t)
{
  creation_time = t;
  // An instant says the time of day as well, so there is no longer a
  // time of day without a date to keep.  An invalid instant says there
  // is no time at all.
  creation_time_of_day = gb::Time();
}

// A time of day is not an instant.  It used to be turned into one by
// anchoring it to the epoch, which invented a date that was published
// as if it were real; see the ledger, T2.4 and T2.13.
void
Waypoint::SetCreationTimeOfDay(const gb::Time& t)
{
  creation_time_of_day = t;
  if (t.isValid()) {
    // A time of day without a date is not an instant, so there is no
    // longer an instant to keep.
    creation_time = gb::DateTime();
  }
}

void
Waypoint::ClearCreationTime()
{
  creation_time = gb::DateTime();
  creation_time_of_day = gb::Time();
}

void
Waypoint::SetCreationTime(int64_t t, int64_t ms)
{
  creation_time.setMSecsSinceEpoch((t * 1000) + ms);
  creation_time_of_day = gb::Time();
}

Geocache*
Waypoint::AllocGCData()
{
  if (gc_data == &Waypoint::empty_gc_data) {
    gc_data = new Geocache;
  }
  return gc_data;
}

int
Waypoint::EmptyGCData() const
{
  return (gc_data == &Waypoint::empty_gc_data);
}

void Waypoint::NormalizePosition()
{
  double lat_orig = this->latitude;
  double lon_orig = this->longitude;

  if (this->latitude < -90.0 || this->latitude > 90.0) {
    bool fliplon = false;
    this->latitude = remainder(this->latitude, 360.0); // -180 <= this->latitude <= 180
    if (this->latitude < -90.0) {
      this->latitude = -180.0 - this->latitude;
      fliplon = true;
    } else if (this->latitude > 90.0) {
      this->latitude = 180.0 - this->latitude;
      fliplon = true;
    }

    if (fliplon) {
      if (this->longitude < 0.0) {
        this->longitude += 180.0;
      } else {
        this->longitude -= 180.0;
      }
    }
  }

  if (this->longitude < -180.0 || this->longitude >= 180.0) {
    this->longitude = remainder(this->longitude, 360.0); // -180 <= this->longitude <= 180
    if (this->longitude == 180.0) {
      this->longitude = -180.0;
    }
  }

  if ((this->latitude < -90) || (this->latitude > 90.0))
    gbFatal(FatalMsg() << this->session->name
          << "Invalid latitude" << lat_orig << "in waypoint"
          << this->shortname);
  if ((this->longitude < -180) || (this->longitude > 180.0))
    gbFatal(FatalMsg() << "Invalid longitude" << lon_orig << "in waypoint"
          << this->shortname);
}

void
WaypointList::waypt_add(Waypoint* wpt)
{
  push_back(wpt);

  wpt->NormalizePosition();

  /*
   * Some input may not have one or more of these types so we
   * try to be sure that we have these fields even if just by
   * copying them from elsewhere.
   */

  if (wpt->shortname.empty() && !wpt->wpt_flags.has_shortname) {
    if (!wpt->description.empty()) {
      wpt->shortname = wpt->description;
    } else if (!wpt->notes.empty()) {
      wpt->shortname = wpt->notes;
    } else {
      char numbuf[32];
      snprintf(numbuf, sizeof(numbuf), "WPT%03ld", static_cast<long>(waypt_count()));
      wpt->shortname = numbuf;
      wpt->wpt_flags.shortname_is_synthetic = 1;
    }
  }

  if (wpt->description.empty()) {
    if (!wpt->notes.empty()) {
      wpt->description = wpt->notes;
    } else if (!wpt->shortname.empty()) {
      wpt->description = wpt->shortname;
    }
  }

}

void
WaypointList::add_rte_waypt(int waypt_ct, Waypoint* wpt, bool synth, std::string_view namepart, int number_digits)
{
  push_back(wpt);

  wpt->NormalizePosition();

  if (synth && wpt->shortname.empty() && !wpt->wpt_flags.has_shortname) {
    char numbuf[64];
    snprintf(numbuf, sizeof(numbuf), "%.*s%0*d", static_cast<int>(namepart.size()), namepart.data(), number_digits, waypt_ct);
    wpt->shortname = numbuf;
    wpt->wpt_flags.shortname_is_synthetic = 1;
  }
}

void
WaypointList::waypt_del(Waypoint* wpt)
{
  auto it = std::find(begin(), end(), wpt);
  assert(it != end());
  erase(it);
}

void
WaypointList::del_marked_wpts()
{
  // For linear complexity build a new list from the points we keep.
  WaypointList oldlist;
  swap(oldlist);

  for (Waypoint* wpt : std::as_const(oldlist)) {
    if (wpt->wpt_flags.marked_for_deletion) {
      delete wpt;
    } else {
      waypt_add(wpt);
    }
  }
}

void
WaypointList::del_rte_waypt(Waypoint* wpt)
{
  auto it = std::find(begin(), end(), wpt);
  assert(it != end());
  if (wpt->wpt_flags.new_trkseg && (std::next(it) != end())) {
    auto* wpt_next = *std::next(it);
    wpt_next->wpt_flags.new_trkseg = 1;
  }
  wpt->wpt_flags.new_trkseg = 0;
  erase(it);
}

/*
 *  Makes another pass over the data to compute bounding
 *  box data and populates bounding box information.
 */

void
WaypointList::waypt_compute_bounds(bounds* bounds) const
{
  waypt_init_bounds(bounds);
  for (const Waypoint* waypointp : *this) {
    waypt_add_to_bounds(bounds, waypointp);
  }
}

Waypoint*
WaypointList::find_waypt_by_name(std::string_view name) const
{
  for (Waypoint* waypointp : *this) {
    if (waypointp->shortname == name) {
      return waypointp;
    }
  }

  return nullptr;
}

void
WaypointList::flush()
{
  for (auto* wpt : *this) {
    delete wpt;
  }
  clear();
}

void
WaypointList::copy(WaypointList** dst) const
{
  if (*dst == nullptr) {
    *dst = new WaypointList;
  }

  for (const Waypoint* wpt_old : *this) {
    (*dst)->waypt_add(new Waypoint(*wpt_old));
  }
}

void
WaypointList::restore(WaypointList* src)
{
  if (src == nullptr) {
    return;
  }
  flush();

  *this = *src;
  src->clear();
}

void WaypointList::swap(WaypointList& other)
{
  std::vector<Waypoint*>::swap(other);
}

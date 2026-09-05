/*

    Support for GlobalSat DG-388 .gpl binary track log files.

    Copyright (C) 2026 Jack Irby, jbirby@gmail.com
    Copyright (C) 2026 Robert Lipe, robertlipe+source@gpsbabel.org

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

#include "dg-388.h"

#include <bit>
#include <cstdio>                      // for snprintf
#include <cstring>                     // for memcpy

#include "defs.h"              // for Waypoint, route_head, waypt_add,
                               //     track_add_head, track_add_wpt,
                               //     KPH_TO_MPS,
#include "src/core/file.h"
#include "src/core/gbtypes.h"          // for gb::DateTime     // for File
#include "src/core/logging.h"  // for Warning

namespace {

template <typename T>
T le_to_native(T val) {
  if constexpr (std::endian::native == std::endian::little) {
    return val;
  } else if constexpr (sizeof(T) == 2) {
    auto u = static_cast<uint16_t>(val);
    uint16_t swapped = ((u & 0x00ffU) << 8) | ((u & 0xff00U) >> 8);
    return static_cast<T>(swapped);
  } else if constexpr (sizeof(T) == 4) {
    auto u = static_cast<uint32_t>(val);
    uint32_t swapped = ((u & 0x000000ffU) << 24) |
                       ((u & 0x0000ff00U) << 8)  |
                       ((u & 0x00ff0000U) >> 8)  |
                       ((u & 0xff000000U) >> 24);
    return static_cast<T>(swapped);
  } else {
    return val;
  }
}

} // namespace


void
Dg388Format::rd_init(std::string_view fname)
{
  fin = new gb::File(fname);
  fin->open(gb::File::ReadOnly);
}

void
Dg388Format::rd_deinit()
{
  fin->close();
  delete fin;
  fin = nullptr;
}

/*
 * Validate a 28-byte record buffer.
 *
 * Rejects uninitialized flash (all zeros or garbage) by checking that
 * the date and time fields form a valid QDateTime and that coordinates
 * fall within valid bounds.
 */
bool
Dg388Format::is_valid_record(const Dg388Format::record& buf)
{
  /* Reject null records */
  if (buf.date_int == 0 || (buf.lat_raw == 0 && buf.lon_raw == 0)) {
    return false;
  }

  /* Validate date and time via gb::DateTime */
  int year   = buf.date_int / 10000;
  int month  = (buf.date_int / 100) % 100;
  int day    = buf.date_int % 100;
  int hour   = buf.time_int / 10000;
  int minute = (buf.time_int / 100) % 100;
  int second = buf.time_int % 100;

  gb::Date date(year, month, day);
  gb::Time time(hour, minute, second);
  gb::DateTime dt(date, time);
  if (!dt.isValid()) {
    return false;
  }

  /* Coordinates: 1e-7 degrees, +/-90 lat, +/-180 lon */
  if (buf.lat_raw < -900000000 || buf.lat_raw > 900000000) {
    return false;
  }
  if (buf.lon_raw < -1800000000 || buf.lon_raw > 1800000000) {
    return false;
  }

  return true;
}

/*
 * Decode a single 28-byte record into a GPSBabel Waypoint.
 * Caller must have validated the record with is_valid_record() first.
 */
Waypoint*
Dg388Format::record_to_waypoint(const Dg388Format::record& buf)
{
  /* Decode date and time */
  int year   = buf.date_int / 10000;
  int month  = (buf.date_int / 100) % 100;
  int day    = buf.date_int % 100;
  int hour   = buf.time_int / 10000;
  int minute = (buf.time_int / 100) % 100;
  int second = buf.time_int % 100;

  gb::Date date(year, month, day);
  gb::Time time(hour, minute, second);
  gb::DateTime dt(date, time);

  auto* wpt = new Waypoint;

  wpt->latitude  = buf.lat_raw / 1.0e7;
  wpt->longitude = buf.lon_raw / 1.0e7;
  wpt->altitude  = buf.alt_raw / 10.0;          /* decimeters -> meters */

  wpt->SetCreationTime(dt);

  wpt->set_speed(KPH_TO_MPS(buf.speed_raw / 100.0));   /* cm-kph -> m/s */
  wpt->set_course(buf.hdg_raw / 100.0);                 /* centi-degrees -> degrees */

  return wpt;
}

/*
 * Main read entry point.
 *
 * Reads the entire .gpl file as a sequence of 28-byte records.
 * Records with flag=2 (automatic log) become track points in a single
 * track segment.  Records with flag=3 (manual waypoint button) become
 * standalone waypoints.
 */
void
Dg388Format::read()
{
  route_head* track = nullptr;
  record buf;
  int waypoint_count = 0;

  while (true) {
    size_t bytes_read = fin->read(reinterpret_cast<char*>(&buf), sizeof(buf));
    if (bytes_read == 0) {
      break;
    }
    if (bytes_read < sizeof(buf)) {
      Warning() << "Warning: Partial record at end of input ignored!";
      break;
    }

    buf.date_int = le_to_native(buf.date_int);
    buf.time_int = le_to_native(buf.time_int);
    buf.lat_raw = le_to_native(buf.lat_raw);
    buf.lon_raw = le_to_native(buf.lon_raw);
    buf.alt_raw = le_to_native(buf.alt_raw);
    buf.speed_raw = le_to_native(buf.speed_raw);
    buf.hdg_raw = le_to_native(buf.hdg_raw);
    buf.flag = le_to_native(buf.flag);

    if (!is_valid_record(buf)) {
      continue;
    }

    Waypoint* wpt = record_to_waypoint(buf);

    if (buf.flag == FLAG_WAYPOINT) {
      /* Manual waypoint: give it a sequential name */
      waypoint_count++;
      char wpt_name[32];
      snprintf(wpt_name, sizeof(wpt_name), "WPT-%03d", waypoint_count);
      wpt->shortname = wpt_name;
      waypt_add(wpt);
    } else {
      /* Track point (flag == FLAG_AUTO or any other value) */
      if (track == nullptr) {
        track = new route_head;
        track->rte_name = "DG-388 Track";
        track_add_head(track);
      }
      track_add_wpt(track, wpt);
    }
  }
}

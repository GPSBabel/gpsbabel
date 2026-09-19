/*
    Write points to SubRip subtitle file (for video geotagging)

    Copyright (C) 2010 Michael von Glasow, michael @t vonglasow d.t com
    Copyright (C) 2014 Gleb Smirnoff, glebius @t FreeBSD d.t org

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
#include "subrip.h"

#include <format>
#include <string>

#include "defs.h"
#include "src/core/logging.h"

/* internal helper functions */

gb::Time SubripFormat::video_time(const gb::DateTime &dt) const {
  return gb::Time::fromMSecsSinceStartOfDay(video_datetime.msecsTo(dt));
}

void SubripFormat::subrip_prevwp_pr(const Waypoint *waypointp) {
  static long long deltaoffset;

  /* Now that we have the next waypoint, we can write out the subtitle for
   * the previous one.
   */

  /* If this condition is not true, the waypoint is before the beginning of
   * the video and will be ignored
   */
  if (prevwpp->GetCreationTime() < video_datetime) {
    return;
  }

  *fout << stnum++ << "\n";

  /* Writes start and end time for subtitle display to file. */
  gb::DateTime end_datetime;
  if (!waypointp) {
    // prevwpp is the last waypoint, so we don't have a datetime for the
    // next waypoint.  Instead, estimate it from length of the previous
    // video frame.
    end_datetime = prevwpp->GetCreationTime().addMSecs(deltaoffset);
  } else {
    end_datetime = waypointp->GetCreationTime();
    deltaoffset =
        prevwpp->GetCreationTime().msecsTo(waypointp->GetCreationTime());
  }
  auto starttime = video_time(prevwpp->GetCreationTime());
  auto endtime = video_time(end_datetime);
  *fout << std::format("{:02d}:{:02d}:{:02d},{:03d} --> {:02d}:{:02d}:{:02d},{:03d}\n",
                       starttime.hour(), starttime.minute(), starttime.second(), starttime.msec(),
                       endtime.hour(), endtime.minute(), endtime.second(), endtime.msec());

  for (auto it = opt_format.get().cbegin(), end = opt_format.get().cend();
       it != end; ++it) {

    switch (*it) {
    case '%':
      if (++it == end) {
        gbFatal("No character after %% in subrip format.\n");
      }

      switch (*it) {
      case 's': // speed in km/h
        if (prevwpp->speed_has_value()) {
          *fout << std::format("{:4.1f}", MPS_TO_KPH(prevwpp->speed_value()));
        } else {
          *fout << "--.-";
        }
        break;
      case 'e': // elevation in meters
        if (prevwpp->altitude != unknown_alt) {
          *fout << std::format("{:4.0f}", prevwpp->altitude);
        } else {
          *fout << "   -";
        }
        break;
      case 'v': // vertical speed in m/s
        if (vspeed.has_value()) {
          *fout << std::format("{:5.2f}", *vspeed);
        } else {
          *fout << "--.--";
        }
        break;
      case 'g': // road gradient
        if (gradient.has_value()) {
          *fout << std::format("{:4.1f}%", *gradient);
        } else {
          *fout << "--.-%";
        }
        break;
      case 't': { // timestamp
        gb::Time t = prevwpp->GetCreationTime().toUTC().time();
        *fout << std::format("{:02d}:{:02d}:{:02d}", t.hour(), t.minute(), t.second());
        break;
      }
      case 'l': // coordinates
        *fout << std::format("Lat={:.5f} Lon={:.5f}", prevwpp->latitude, prevwpp->longitude);
        break;
      case 'c': // pedal cadence
        if (prevwpp->cadence != 0) {
          *fout << std::format("{:3d}", prevwpp->cadence);
        } else {
          *fout << "  -";
        }
        break;
      case 'h': // heart rate
        if (prevwpp->heartrate != 0) {
          *fout << std::format("{:3d}", prevwpp->heartrate);
        } else {
          *fout << "  -";
        }
        break;
      }

      break;

    case '\\':
      if (++it == end) {
        gbFatal("No character after \\ in subrip format.\n");
      }

      switch (*it) {
      case 'n': // newline
        *fout << "\n";
        break;
      }
      break;

    default:
      *fout << *it;
    }
  }
  *fout << "\n\n";
}

/* callback functions */

void SubripFormat::subrip_trkpt_pr(const Waypoint *waypointp) {
  /*
   * To determine the duration of the subtitle, we need the timestamp of the
   * associated waypoint plus that of the following one.
   * Since we get waypoints one at a time, the only way is to store one and
   * defer processing until we get the next one.
   *
   * To determine vertical speed we need to have not only previous waypoint,
   * but also pre-previous, so we calculate vspeed right before forgetting
   * the previous.
   */
  if (!video_datetime.isValid()) {
    if (!gps_datetime.isValid()) {
      // If gps_date and gps_time options weren't used, then we use the
      // datetime of the first waypoint to sync to the video.
      gps_datetime = waypointp->GetCreationTime().toUTC();
    }
    video_datetime = gps_datetime.addMSecs(-video_offset_ms).toUTC();
    if (global_opts.debug_level >= 2) {
      Debug() << "GPS track start is          "
              << waypointp->GetCreationTime().toUTC().toPrettyString();
      gb::Time vt = video_time(gps_datetime);
      Debug() << std::format("Synchronizing {:02d}:{:02d}:{:02d},{:03d} to {}",
                             vt.hour(), vt.minute(), vt.second(), vt.msec(),
                             gps_datetime.toPrettyString());
      Debug() << "Video start   00:00:00,000 is"
              << video_datetime.toPrettyString();
    }
  }

  if (prevwpp) {
    subrip_prevwp_pr(waypointp);
    vspeed = waypt_vertical_speed(waypointp, prevwpp);
    gradient = waypt_gradient(waypointp, prevwpp);
  }
  prevwpp = waypointp;
}

/* global callback (exported) functions */

void SubripFormat::wr_init(std::string_view fname) {
  stnum = 1;
  prevwpp = nullptr;
  vspeed.reset();
  gradient.reset();

  if (opt_gpstime != opt_gpsdate) {
    gbFatal(FatalMsg() << "Either both or neither of the gps_date and gps_time "
                          "options must be supplied!");
  }
  gps_datetime = gb::DateTime();
  if (opt_gpstime && opt_gpsdate) {
    gb::Date gps_date = gb::Date::fromString(opt_gpsdate, "%Y%m%d");
    if (!gps_date.isValid()) {
      gbFatal(FatalMsg().nospace()
              << "option gps_date value (" << opt_gpsdate.get()
              << ") is invalid.  Expected yyyymmdd.");
    }
    gb::Time gps_time = gb::Time::fromString(opt_gpstime, "%H%M%S");
    if (!gps_time.isValid()) {
      gbFatal(FatalMsg().nospace()
              << "option gps_time value (" << opt_gpstime.get()
              << ") is invalid.  Expected hhmmss[.sss]");
    }
    gps_datetime = gb::DateTime(gps_date, gps_time);
  }

  video_offset_ms = 0;
  if (opt_videotime) {
    gb::Time video_time = gb::Time::fromString(opt_videotime, "%H%M%S");
    if (!video_time.isValid()) {
      gbFatal(FatalMsg().nospace()
              << "option video_time value (" << opt_videotime.get()
              << ") is invalid.  Expected hhmmss[.sss].");
    }
    video_offset_ms = video_time.toMSecsSinceStartOfDay();
  }

  video_datetime = gb::DateTime();

  fout = new gpsbabel::TextStream;
  fout->open_for_write(fname);
}

void SubripFormat::wr_deinit() {
  fout->close();
  delete fout;
  fout = nullptr;
}

void SubripFormat::write() {
  auto subrip_trkpt_pr_lambda = [this](const Waypoint *waypointp) -> void {
    subrip_trkpt_pr(waypointp);
  };
  track_disp_all(nullptr, nullptr, subrip_trkpt_pr_lambda);

  /*
   * Due to the necessary hack, one waypoint is still in memory (unless we
   * did not get any waypoints). Check if there is one and, if so, write it.
   */
  if (prevwpp) {
    subrip_prevwp_pr(nullptr);
  }
}

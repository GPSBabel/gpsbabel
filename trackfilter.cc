/*

    Track manipulation filter
    Copyright (c) 2009 - 2013 Robert Lipe, robertlipe+source@gpsbabel.org
    Copyright (C) 2005-2006 Olaf Klein, o.b.klein@gpsbabel.org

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

static constexpr bool TRACKF_DBG = false;

#include <algorithm>                       // for_each, sort, stable_sort
#include <cassert>                         // for assert
#include <cmath>                           // for nan
#include <cstdlib>                         // for abs
#include <ctime>                           // for gmtime, strftime, time_t, tm
#include <iterator>                        // for next
#include <regex>
#include <utility>                         // for as_const
#include <vector>                          // for vector

#include <QByteArray>                      // for QByteArray
#include <QChar>                           // for QChar
#include <QDate>                           // for QDate
#include <QDateTime>                       // for QDateTime
#include <QDebug>
#include <QString>                         // for QString
#ifdef LIGHTWEIGHT_TIMEZONES_SUPPORTED
#include <QTimeZone>                       // for QTimeZone
#endif
#include <Qt>                              // for UTC, CaseInsensitive
#include <QtGlobal>                        // for qPrintable, QAddConst<>::Type, qint64

#include "defs.h"
#include "trackfilter.h"

#include "grtcirc.h"                       // for RAD, gcdist, radtometers, heading_true_degrees
#include "src/core/datetime.h"             // for DateTime
#include "src/core/logging.h"              // for FatalMsg


#if FILTERS_ENABLED || MINIMAL_FILTERS

/*******************************************************************************
* helpers
*******************************************************************************/

int TrackFilter::trackfilter_opt_count()
{
  int res = 0;

  for (const auto& arg : std::as_const(args)) {
    if (arg.argval->has_value()) {
      res++;
    }
  }
  return res;
}

qint64 TrackFilter::trackfilter_parse_time_opt(const QString& arg)
{
  qint64 result = 0;

  static const std::regex re(R"(^([+-]?\d+)([wdhmsz])(?:([+-]?\d+)([wdhmsz]))?(?:([+-]?\d+)([wdhmsz]))?(?:([+-]?\d+)([wdhmsz]))?(?:([+-]?\d+)([wdhmsz]))?(?:([+-]?\d+)([wdhmsz]))?$)", std::regex::icase);
  std::smatch match;
  std::string s_arg = QString(arg).toStdString();
  if (std::regex_match(s_arg, match, re)) {
    int lastindex = 1;
    for (int i = 1; i < (int)match.size(); i += 2) {
      if (match[i].length() > 0) lastindex = i + 1;
    }
    for (int idx = 1; idx < lastindex; idx += 2) {
      bool ok = true;
      qint64 partial = 0;
      try { partial = std::stoll(match[idx].str()); } catch(...) { ok = false; }
      if (!ok) gbFatal("time: invalid quantity in move option \"%s\"!\n", gbLogCStr(QString::fromStdString(match[idx].str())));

      switch (QString::fromStdString(match[idx+1].str()).at(0).toLower().toLatin1()) {
      case 'w':
        partial *= SECONDS_PER_DAY * 1000 * 7;
        break;
      case 'd':
        partial *= SECONDS_PER_DAY * 1000;
        break;
      case 'h':
        partial *= SECONDS_PER_HOUR * 1000;
        break;
      case 'm':
        partial *= 60 * 1000;
        break;
      case 's':
        partial *= 1000;
        break;
      case 'z':
        break;
      default:
        gbFatal("time: invalid unit in move option \"%s\"!\n", gbLogCStr(QString::fromStdString(match[idx+1].str())));
      }

      result += partial;

    }

    if constexpr(TRACKF_DBG) {
      qDebug() << "time option: shift =" << result / 1000.0 << "seconds";
    }
  } else {
    gbFatal("time: invalid value in move option \"%s\"!\n", gbLogCStr(arg));
  }

  return result;
}

bool TrackFilter::trackfilter_init_sort_cb(const route_head* ha, const route_head* hb)
{
  return trackfilter_get_first_time(ha) < trackfilter_get_first_time(hb);
}

bool TrackFilter::trackfilter_merge_sort_cb(const Waypoint* wa, const Waypoint* wb)
{
  return wa->GetCreationTime() < wb->GetCreationTime();
}

fix_type TrackFilter::trackfilter_parse_fix(int* nsats)
{
  if (!opt_fix) {
    return fix_unknown;
  }
  std::string option_fix = opt_fix.get().toStdString();
  if (gb::case_ignore_equal(option_fix, "pps")) {
    *nsats = 4;
    return fix_pps;
  }
  if (gb::case_ignore_equal(option_fix, "dgps")) {
    *nsats = 4;
    return fix_dgps;
  }
  if (gb::case_ignore_equal(option_fix, "3d")) {
    *nsats = 4;
    return fix_3d;
  }
  if (gb::case_ignore_equal(option_fix, "2d")) {
    *nsats = 3;
    return fix_2d;
  }
  if (gb::case_ignore_equal(option_fix, "none")) {
    *nsats = 0;
    return fix_none;
  }
  gbFatal("invalid fix type\n");
  return fix_unknown;
}

gpsbabel::DateTime TrackFilter::trackfilter_get_first_time(const route_head* track)
{
  if (track->waypoint_list.empty()) {
    return {};
  } else {
    return track->waypoint_list.front()->GetCreationTime();
  }
}

gpsbabel::DateTime TrackFilter::trackfilter_get_last_time(const route_head* track)
{
  if (track->waypoint_list.empty()) {
    return {};
  } else {
    return track->waypoint_list.back()->GetCreationTime();
  }
}


void TrackFilter::trackfilter_fill_track_list_cb(const route_head* track) 	/* callback for track_disp_all */
{
  if (track->rte_waypt_empty()) {
    track_del_head(const_cast<route_head*>(track));
    return;
  }

  if (opt_name) {
    std::string glob = QString(opt_name).toStdString();
    std::string rx;
    for (char c : glob) {
      if (c == '*') rx += ".*";
      else if (c == '?') rx += ".";
      else if (std::string("[](){}*+?|^$.\\").find(c) != std::string::npos) { rx += '\\'; rx += c; }
      else rx += c;
    }
    std::regex regex;
    try { regex = std::regex(rx, std::regex::icase); } catch (...) {
      gbFatal(FatalMsg() << "track: name option is an invalid expression.");
    }
    if (!std::regex_search(track->rte_name.toStdString(), regex)) {
      track_del_head(const_cast<route_head*>(track));
      return;
    }
  }

  const Waypoint* prev = nullptr;

  for (const Waypoint* wpt : track->waypoint_list) {
    if (!(opt_merge && opt_discard) && need_time && (!wpt->creation_time.isValid())) {
      gbFatal("init: Found track point at %f,%f without time!\n",
            wpt->latitude, wpt->longitude);
    }

    if (need_time && (prev != nullptr) && (prev->GetCreationTime() > wpt->GetCreationTime())) {
      if (!opt_merge) {
        gb::string t1 = prev->CreationTimeXML();
        gb::string t2 = wpt->CreationTimeXML();
        gbFatal("init: Track points badly ordered (timestamp %s > %s)!\n", gbLogCStr(t1), gbLogCStr(t2));
      }
    }
    prev = wpt;
  }

  track_list.push_back(const_cast<route_head*>(track));
}

void TrackFilter::trackfilter_minpoint_list_cb(const route_head* track)
{
  if (track->rte_waypt_ct() < minimum_points) {
    track_del_head(const_cast<route_head*>(track));
    return;
  }
}

/*******************************************************************************
* track title producers
*******************************************************************************/

void TrackFilter::trackfilter_split_init_rte_name(route_head* track, const gpsbabel::DateTime& dt)
{
  QString datetimestring;

  if (opt_interval) {
    datetimestring = QString::fromStdString(dt.toUTC().toString("%Y%m%d%H%M%S"));
  } else {
    datetimestring = QString::fromStdString(dt.toUTC().toString("%Y%m%d"));
  }

  if (!opt_title.isEmpty()) {
    if (opt_title.get().contains('%')) {
      // Uggh.  strftime format exposed to user.

      track->rte_name = QString::fromStdString(dt.toUTC().toString(opt_title.get().toStdString().c_str()));
    } else {
      track->rte_name = QStringLiteral("%1-%2").arg(opt_title.get(), datetimestring);
    }
    } else if (!track->rte_name.isEmpty()) {
        // Preserve existing name and append date string (original behavior)
        track->rte_name = QStringLiteral("%1-%2").arg(track->rte_name, datetimestring);
    } else {
        track->rte_name = datetimestring;
    }
}

void TrackFilter::trackfilter_pack_init_rte_name(route_head* track, const gpsbabel::DateTime& default_time)
{
  if (opt_title.get().contains('%')) {
    // Uggh.  strftime format exposed to user.

    gpsbabel::DateTime dt;
    if (track->rte_waypt_empty()) {
      dt = default_time;
    } else {
      const auto* wpt = track->waypoint_list.front();
      dt = wpt->GetCreationTime();
    }
    track->rte_name = QString::fromStdString(dt.toUTC().toString(opt_title.get().toStdString().c_str()));
  } else {
    track->rte_name = opt_title;
  }
}

/*******************************************************************************
* option "title"
*******************************************************************************/

void TrackFilter::trackfilter_title()
{
  if (!opt_title) {
    return;
  }

  if (opt_title.isEmpty()) {
    gbFatal("title: Missing your title!\n");
  }
  for (auto* track : std::as_const(track_list)) {
    trackfilter_pack_init_rte_name(track, gpsbabel::DateTime::fromMSecsSinceEpoch(0));
  }
}

/*******************************************************************************
* option "pack"
*******************************************************************************/

void TrackFilter::trackfilter_pack()
{
  if (!track_list.empty()) {
    int i;
    int j;

    for (i = 1, j = 0; static_cast<size_t>(i) < track_list.size(); i++, j++) {
      auto prev_last_time = trackfilter_get_last_time(track_list.at(j));
      auto curr_first_time = trackfilter_get_first_time(track_list.at(i));
      if (prev_last_time >= curr_first_time) {
        gbFatal("pack: Tracks overlap in time! %s >= %s at %d\n",
              gbLogCStr(prev_last_time.toString()),
              gbLogCStr(curr_first_time.toString()), i);
      }
    }

    /* we fill up the first track by all other track points */

    route_head* master = track_list.front();

    if (!master->waypoint_list.empty()) {
      std::for_each(std::next(master->waypoint_list.cbegin()), master->waypoint_list.cend(),
                    [](Waypoint* wpt)->void {wpt->wpt_flags.new_trkseg = 0;});
    }

    while (track_list.size() > 1) {
      route_head* curr = track_list[1];
      track_list.erase(track_list.begin() + 1);

      // Steal all the waypoints
      WaypointList curr_wpts;
      track_swap_wpts(curr, curr_wpts);
      // And add them to the master
      for (Waypoint* wpt : curr_wpts) {
        wpt->wpt_flags.new_trkseg = 0;
        track_add_wpt(master, wpt);
      }
      track_del_head(curr);
    }
  }
}

/*******************************************************************************
* option "merge"
*******************************************************************************/

void TrackFilter::trackfilter_merge()
{
  if (!track_list.empty()) {
    route_head* master = track_list.front();

    int original_waypt_count = track_waypt_count();

    std::vector<Waypoint*> buff;

    auto it = track_list.begin();
    while (it != track_list.end()) { /* put all points into temp buffer */
      route_head* track = *it;
      // steal all the wpts
      WaypointList wpts;
      track_swap_wpts(track, wpts);
      // add them to the buff or delete them
      for (Waypoint* wpt : wpts) {
        if (wpt->creation_time.isValid()) {
          // we will put the merged points in one track segment,
          // as it isn't clear how track segments in the original tracks
          // should relate to the merged track.
          wpt->wpt_flags.new_trkseg = 0;
          buff.push_back(wpt);
        } else {
          delete wpt;
        }
      }
      if (it != track_list.begin()) {
        track_del_head(track);
        it = track_list.erase(it);
      } else {
        ++it;
      }
    }

    std::stable_sort(buff.begin(), buff.end(), trackfilter_merge_sort_cb);

    const Waypoint* prev = nullptr;

    for (Waypoint* wpt : buff) {
      if (prev && (prev->GetCreationTime() == wpt->GetCreationTime())) {
        /* Drop identical timestamp */
        delete wpt;
        continue;
      }
      prev = wpt;
      track_add_wpt(master, wpt);
    }

    /* throw away all remaining track headers */

    if (track_list.size() > 1) {
      auto it2 = std::next(track_list.begin());
      while (it2 != track_list.end()) {
        route_head* track = *it2;
        track_del_head(track);
        it2 = track_list.erase(it2);
      }
    }

    if (original_waypt_count && (track_waypt_count() == 0)) {
      track_del_head(master);
      track_list.clear();
      gbWarning("merge: All %d track points have been dropped!\n", original_waypt_count);
    }
  }
}

/*******************************************************************************
* option "split"
*******************************************************************************/

void TrackFilter::trackfilter_split()
{
  if (track_list.size() > 1) {
    gbFatal("split: Cannot split more than one track, please pack (or merge) before!\n");
  } else if (!track_list.empty()) {
    route_head* master = track_list.front();
    if (master->rte_waypt_ct() <= 1) {
      return;
    }

    double interval = -1; /* seconds */
    double distance = -1; /* meters */

    /* check additional options */

    opt_interval = !opt_split.isEmpty();
    if (opt_interval) {
      static const std::regex re(R"(^([+-]?(?:\d+(?:\.\d*)?|\.\d+))([dhms])$)", std::regex::icase);
      std::smatch match;
      std::string s_opt = QString(opt_split).toStdString();
      if (std::regex_match(s_opt, match, re)) {
        bool ok = true;
        try { interval = std::stod(match[1].str()); } catch (...) { ok = false; }
        if (!ok || interval <= 0.0) {
          gbFatal("invalid time interval specified \"%s\", must be a positive number.\n", gbLogCStr(QString::fromStdString(match[1].str())));
        }

        switch (QString::fromStdString(match[2].str()).at(0).toLower().toLatin1()) {
        case 'd':
          interval *= SECONDS_PER_DAY;
          break;
        case 'h':
          interval *= SECONDS_PER_HOUR;
          break;
        case 'm':
          interval *= 60;
          break;
        case 's':
          break;
        default:
          gbFatal("invalid time interval unit specified.\n");
        }

        if constexpr(TRACKF_DBG) {
          gbDebug("interval %f seconds\n", interval);
        }
      } else {
        gbFatal("invalid timer interval specified \"%s\", must be a positive number, followed by 'd' for days, 'h' for hours, 'm' for minutes or 's' for seconds.\n", gbLogCStr(opt_split));
      }
    }

    opt_distance = !opt_sdistance.isEmpty();
    if (opt_distance) {
      static const std::regex re(R"(^([+-]?(?:\d+(?:\.\d*)?|\.\d+))([km])$)", std::regex::icase);
      std::smatch match;
      std::string s_dist = QString(opt_sdistance).toStdString();
      if (std::regex_match(s_dist, match, re)) {
        bool ok = true;
        try { distance = std::stod(match[1].str()); } catch (...) { ok = false; }
        if (!ok || distance <= 0.0) {
          gbFatal("invalid time distance specified \"%s\", must be a positive number.\n", gbLogCStr(QString::fromStdString(match[1].str())));
        }

        switch (QString::fromStdString(match[2].str()).at(0).toLower().toLatin1()) {
        case 'k': /* kilometers */
          distance *= 1000.0;
          break;
        case 'm': /* miles */
          distance *= kMetersPerMile;
          break;
        default:
          gbFatal("invalid distance unit specified.\n");
        }

        if constexpr(TRACKF_DBG) {
          gbDebug("distance %f meters\n", distance);
        }
      } else {
        gbFatal("invalid distance specified \"%s\", must be a positive number followed by 'k' for kilometers or 'm' for miles.\n", gbLogCStr(opt_sdistance.get()));
      }
    }

    // steal all the waypoints
    WaypointList buff;
    track_swap_wpts(master, buff);
    assert(!buff.empty()); // enforced above

    trackfilter_split_init_rte_name(master, buff.front()->GetCreationTime());

    route_head* curr = master;	/* will be reset by first new track */

    // add the first waypoint to the first track
    track_add_wpt(curr, buff.front());
    // and add subsequent waypoints to the first track or a new track
    for (auto prev_it = buff.cbegin(), it = std::next(buff.cbegin()); it != buff.cend(); ++prev_it, ++it) {
      const Waypoint* prev_wpt = *prev_it;
      Waypoint* wpt = *it;

      bool new_track_flag;

      if (!opt_interval && !opt_distance) {
//      FIXME: This whole function needs to be reconsidered for arbitrary time.
        new_track_flag = prev_wpt->GetCreationTime().toLocalTime().date() !=
                         wpt->GetCreationTime().toLocalTime().date();
        if constexpr(TRACKF_DBG) {
          if (new_track_flag) {
            gbDebug("new day %s\n", wpt->GetCreationTime().toLocalTime().date().toString().c_str());
          }
        }
      } else {
        new_track_flag = true;

        if (distance > 0) {
          double curdist = radtometers(
                             gcdist(prev_wpt->position(), wpt->position()));
          if (curdist <= distance) {
            new_track_flag = false;
          } else if constexpr(TRACKF_DBG) {
            gbDebug("sdistance, %g > %g\n", curdist, distance);
          }
        }

        if (interval > 0) {
          double tr_interval = 0.001 * prev_wpt->GetCreationTime().msecsTo(wpt->GetCreationTime());
          if (tr_interval <= interval) {
            new_track_flag = false;
          } else if constexpr(TRACKF_DBG) {
            gbDebug("split, %g > %g\n", tr_interval, interval);
          }
        }

      }
      if (new_track_flag) {
        if constexpr(TRACKF_DBG) {
          gbDebug("splitting new track\n");
        }
        curr = new route_head;
        trackfilter_split_init_rte_name(curr, wpt->GetCreationTime());
        track_add_head(curr);
        track_list.push_back(curr);
      }
      wpt->wpt_flags.new_trkseg = 0;
      track_add_wpt(curr, wpt);
    }
  }
}

/*******************************************************************************
* option "move"
*******************************************************************************/

void TrackFilter::trackfilter_move()
{
  qint64 delta = trackfilter_parse_time_opt(opt_move);
  if (delta == 0) {
    return;
  }

  int timeless_points = 0;

  for (auto* track : std::as_const(track_list)) {
    for (Waypoint* wpt : track->waypoint_list) {
      if (wpt->creation_time.isValid()) {
        wpt->creation_time = wpt->creation_time.addMSecs(delta);
      } else {
        ++timeless_points;
      }
    }
  }
  if (timeless_points > 0) {
    gbWarning("move: %d points out of %d total points didn't have "
            "time information and could not be moved.\n",
            timeless_points, track_waypt_count());
  }
}

/*******************************************************************************
* options "fix", "course", "speed"
*******************************************************************************/

void TrackFilter::trackfilter_synth()
{
  PositionDeg last_course_pos;
  PositionDeg last_speed_pos;
  gpsbabel::DateTime last_speed_time;
  int nsats = 0;

  fix_type fix = trackfilter_parse_fix(&nsats);

  for (auto* track : std::as_const(track_list)) {
    bool first = true;
    for (Waypoint* wpt : track->waypoint_list) {
      if (opt_fix) {
        wpt->fix = fix;
        if (wpt->sat == 0) {
          wpt->sat = nsats;
        }
      }
      if (first) {
        if (opt_course) {
          wpt->reset_course();
        }
        if (opt_speed) {
          wpt->reset_speed();
        }
        first = false;
        last_course_pos = wpt->position();
        last_speed_pos = wpt->position();
        last_speed_time = wpt->GetCreationTime();
      } else {
        if (opt_course) {
          wpt->set_course(heading_true_degrees(last_course_pos,
                                               wpt->position()));
          last_course_pos = wpt->position();
        }
        if (opt_speed) {
          if (last_speed_time.msecsTo(wpt->GetCreationTime()) != 0) {
            // If we have multiple points with the same time, and
            // we use the pair of points about which the time ticks then we will
            // underestimate the distance and compute low speeds on average.
            // Therefore, if we have multiple points with the same time use the
            // first ones with the new times to compute speed.
            // Note that points with the same time can occur because the input
            // has truncated times, or because we are truncating times with
            // toTime_t().
            wpt->set_speed(radtometers(gcdist(last_speed_pos, wpt->position()))
                                          /
                           (0.001 * std::abs(last_speed_time.msecsTo(wpt->GetCreationTime())))
                          );
            last_speed_pos = wpt->position();
            last_speed_time = wpt->GetCreationTime();
          } else {
            wpt->reset_speed();
          }
        }
      }
    }
  }
}


/*******************************************************************************
* option: "start" / "stop"
*******************************************************************************/

gpsbabel::DateTime TrackFilter::trackfilter_range_check(const QString& timestr)
{
  gpsbabel::DateTime result;

  QString fmtstart("00000101000000.000");
  fmtstart.replace(0, timestr.size(), timestr);

  static const std::regex re(R"(^\d{14}\.\d{3}$)");
  std::smatch match;
  std::string s_fmt = fmtstart.toStdString();
  if (std::regex_match(s_fmt, match, re)) {
    // QTime::fromString zzz expects exactly 3 digits representing milliseconds.
    QDateTime qdt = QDateTime::fromString(QString::fromStdString(match[0].str()), u"yyyyMMddHHmmss.zzz");
#ifdef LIGHTWEIGHT_TIMEZONES_SUPPORTED
    qdt.setTimeZone(QTimeZone::UTC);
#else
    qdt.setTimeSpec(Qt::UTC);
#endif
    if (qdt.isValid()) {
      result = gpsbabel::DateTime::fromMSecsSinceEpoch(qdt.toMSecsSinceEpoch());
    }
    if (!result.isValid()) {
      gbFatal("range-check: Invalid timestamp \"%s\"!\n", gbLogCStr(timestr));
    }
  } else {
    gbFatal("range-check: Invalid value for option \"%s\"!\n", gbLogCStr(timestr));
  }

  return result;
}

void TrackFilter::trackfilter_range()
{
  gpsbabel::DateTime start; // constructed such that isValid() is false
  gpsbabel::DateTime stop;  // constructed such that isValid() is false

  if (opt_start) {
    start = trackfilter_range_check(opt_start);
  }

  if (opt_stop) {
    stop = trackfilter_range_check(opt_stop);
  }

  int original_waypt_count = track_waypt_count();

  auto it = track_list.begin();
  while (it != track_list.end()) {
    route_head* track = *it;

    for (Waypoint* wpt : track->waypoint_list) {
      bool inside;
      if (wpt->creation_time.isValid()) {
        bool after_start = !start.isValid() || (wpt->GetCreationTime() >= start);
        bool before_stop = !stop.isValid() || (wpt->GetCreationTime() <= stop);
        inside = after_start && before_stop;
      } else {
        // If the time is mangled so horribly that it's
        // negative, toss it.
        inside = false;
      }

      if (!inside) {
        wpt->wpt_flags.marked_for_deletion = 1;
      }
    }
    // delete marked wpts
    track_del_marked_wpts(track);

    if (track->rte_waypt_empty()) {
      track_del_head(track);
      it = track_list.erase(it);
    } else {
      ++it;
    }
  }

  if ((original_waypt_count > 0) && (track_waypt_count() == 0)) {
    gbWarning("range: All %d track points have been dropped!\n", original_waypt_count);
  }
}

/*******************************************************************************
* option "seg2trk"
*******************************************************************************/

void TrackFilter::trackfilter_seg2trk()
{
  if (!track_list.empty()) {
    std::vector<route_head*> new_track_list;
    for (auto* src : std::as_const(track_list)) {
      new_track_list.push_back(src);
      route_head* dest = src;
      route_head* insert_point = src;
      int trk_seg_num = 1;
      bool first = true;

      // steal all the waypoints from the src
      WaypointList src_wpts;
      track_swap_wpts(src, src_wpts);

      // and add them back to the original or a new route_head.
      for (Waypoint* wpt : src_wpts) {
        if (wpt->wpt_flags.new_trkseg && !first) {

          dest = new route_head;
          dest->rte_num = src->rte_num;
          /* name in the form TRACKNAME #n */
          if (!src->rte_name.isEmpty()) {
            dest->rte_name = QStringLiteral("%1 #%2").arg(src->rte_name).arg(++trk_seg_num);
          }

          /* Insert after original track or after last newly
           * created track */
          track_insert_head(dest, insert_point);
          insert_point = dest;
          new_track_list.push_back(dest);
        }

        track_add_wpt(dest, wpt);
        first = false;
      }
    }
    track_list = std::move(new_track_list);
  }
}

/*******************************************************************************
* option "trk2seg"
*******************************************************************************/

void TrackFilter::trackfilter_trk2seg()
{
  if (!track_list.empty()) {
    route_head* master = track_list.front();

    while (track_list.size() > 1) {
      route_head* curr = track_list[1];
      track_list.erase(track_list.begin() + 1);

      // steal all the wpts
      WaypointList curr_wpts;
      track_swap_wpts(curr, curr_wpts);
      // and add them to the master
      bool first = true;
      for (Waypoint* wpt : curr_wpts) {
        if (first) {
          wpt->wpt_flags.new_trkseg = 1;
        }
        track_add_wpt(master, wpt);
        first = false;
      }
      track_del_head(curr);
    }
  }
}

/*******************************************************************************
* option: "faketime"
*******************************************************************************/

TrackFilter::faketime_t TrackFilter::trackfilter_faketime_check(const QString& timestr)
{
  faketime_t result;

  static const std::regex re(R"(^(f?)(\d{0,14})(?:\+(\d+(?:\.\d*)?|\.\d+))?$)");
  std::smatch match;
  std::string s_time = timestr.toStdString();
  if (std::regex_match(s_time, match, re)) {
    result.force = match[1].length() > 0;

    QString start = QString::fromStdString(match[2].str());
    QString fmtstart("00000101000000");
    fmtstart.replace(0, start.size(), start);
    QDateTime qdt = QDateTime::fromString(fmtstart, u"yyyyMMddHHmmss");
#ifdef LIGHTWEIGHT_TIMEZONES_SUPPORTED
    qdt.setTimeZone(QTimeZone::UTC);
#else
    qdt.setTimeSpec(Qt::UTC);
#endif
    if (qdt.isValid()) {
      result.start = gpsbabel::DateTime::fromMSecsSinceEpoch(qdt.toMSecsSinceEpoch());
    }
    if (!result.start.isValid()) {
      gbFatal("faketime-check: Invalid timestamp \"%s\"!\n", gbLogCStr(start));
    }

    if (match[3].length() > 0) {
      bool ok = true;
      try { result.step = llround(1000.0 * std::stod(match[3].str())); } catch (...) { ok = false; }
      if (!ok) {
        gbFatal("faketime-check: Invalid step \"%s\"!\n", gbLogCStr(QString::fromStdString(match[3].str())));
      }
    } else {
      result.step = 0;
    }

    if constexpr(TRACKF_DBG) {
      qDebug() << "faketime option: force =" << result.force << ", timestamp =" << QString::fromStdString(result.start.toPrettyString()) << ", step =" << result.step << "milliseconds";
    }
  } else {
    gbFatal("faketime-check: Invalid value for faketime option \"%s\"!\n", gbLogCStr(timestr));
  }

  return result;
}

void TrackFilter::trackfilter_faketime()
{
  assert(opt_faketime);
  faketime_t faketime = trackfilter_faketime_check(opt_faketime);

  for (auto* track : std::as_const(track_list)) {
    for (Waypoint* wpt : track->waypoint_list) {

      if (!wpt->creation_time.isValid() || faketime.force) {
        wpt->creation_time = faketime.start;
        faketime.start = faketime.start.addMSecs(faketime.step);
      }
    }
  }
}

bool TrackFilter::trackfilter_points_are_same(const Waypoint* wpta, const Waypoint* wptb)
{
  return
    radtometers(gcdist(wpta->position(), wptb->position())) < kDistanceLimit &&
    std::abs(wpta->altitude - wptb->altitude) < 20 &&
    wpta->courses_equal(*wptb) &&
    wpta->speeds_equal(*wptb) &&
    (wpta->heartrate == wptb->heartrate) &&
    (wpta->cadence == wptb->cadence) &&
    wpta->temperatures_equal(*wptb);
}

void TrackFilter::trackfilter_segment_head(const route_head* rte)
{
  double avg_dist = 0;
  const Waypoint* prev_wpt = nullptr;

  const auto wptlist = rte->waypoint_list;
  for (auto it = wptlist.cbegin(); it != wptlist.cend(); ++it) {
    auto* wpt = *it;
    if (it != wptlist.cbegin()) {
      double cur_dist = radtometers(gcdist(prev_wpt->position(),
                                           wpt->position()));

      // Denoise points that are on top of each other,
      // keeping the first and last of the group.
      if (cur_dist < kDistanceLimit) {
        if (auto next_it = std::next(it); next_it != wptlist.cend()) {
          const auto* next_wpt = *next_it;
          if (trackfilter_points_are_same(prev_wpt, wpt) &&
              trackfilter_points_are_same(wpt, next_wpt)) {
            wpt->wpt_flags.marked_for_deletion = 1;
            continue; // without updating prev_wpt, the first in the group.
          }
        }
      }

      if (avg_dist == 0) {
        avg_dist = cur_dist;
      }

      if (cur_dist > 6378.14 && cur_dist > 1.2 * avg_dist) {
        avg_dist = 0;
        wpt->wpt_flags.new_trkseg = 1;
      } else {
        // Update weighted moving average;
        avg_dist = (cur_dist + 4.0 * avg_dist) / 5.0;
      }
    }
    prev_wpt = wpt;
  }
  track_del_marked_wpts(const_cast<route_head*>(rte));
}

/*******************************************************************************
* global cb's
*******************************************************************************/

void TrackFilter::init()
{
  RteHdFunctor<TrackFilter> trackfilter_fill_track_list_cb_f(this, &TrackFilter::trackfilter_fill_track_list_cb);

  /*
   * check time presence only if required. Options that NOT require time:
   *
   * - opt_title (!!! only if no format specifier is present !!!)
   * - opt_course
   * - opt_name
   */
  need_time = (
                opt_merge || opt_pack || opt_split || opt_sdistance ||
                opt_fix || opt_speed ||
                (trackfilter_opt_count() == 0)	/* do pack by default */
              );
  /* in case of a formatted title we also need valid timestamps */
  if (opt_title && opt_title.get().contains('%')) {
    need_time = true;
  }

  // Perform segmenting first.
  if (opt_segment) {
    track_disp_all(trackfilter_segment_head, nullptr, nullptr);
  }

  track_list.clear();
  if (track_count() > 0) {
    /* check all tracks for time and order (except merging) */

    track_disp_all(trackfilter_fill_track_list_cb_f, nullptr, nullptr);
    if (need_time) {
      std::sort(track_list.begin(), track_list.end(), trackfilter_init_sort_cb);
    }
  }
}

void TrackFilter::deinit()
{
  track_list.clear();
}

/*******************************************************************************
* trackfilter_process: called from gpsbabel central engine
*******************************************************************************/

void TrackFilter::process()
{
  RteHdFunctor<TrackFilter> trackfilter_minpoint_list_cb_f(this, &TrackFilter::trackfilter_minpoint_list_cb);

  if (track_list.empty()) {
    return;  /* no track(s), no fun */
  }

  int opts = trackfilter_opt_count();
  if (opts == 0) {
    opts = -1;  /* flag for do "pack" by default */
  }

  if (opt_name) {
    if (--opts == 0) {
      return;
    }
  }

  if (opt_move) {		/* Correct timestamps before any other op */
    trackfilter_move();
    if (--opts == 0) {
      return;
    }
  }

  if (opt_speed || opt_course || opt_fix) {
    trackfilter_synth();
    if (opt_speed) {
      opts--;
    }
    if (opt_course) {
      opts--;
    }
    if (opt_fix) {
      opts--;
    }
    if (!opts) {
      return;
    }
  }

  if (opt_faketime) {
    opts--;

    trackfilter_faketime();
    // tracks and points within tracks may now be out of order.

    if (opts == 0) {
      return;
    }

    deinit();       /* reinitialize */
    init();

    if (track_list.empty()) {
      return;  /* no more track(s), no more fun */
    }
  }

  if (opt_stop || opt_start) {
    if (opt_start) {
      opts--;
    }
    if (opt_stop) {
      opts--;
    }

    trackfilter_range();
    // track_list may? now be invalid!

    if (opts == 0) {
      return;
    }

    // TODO: Is this needed if range maintains the track_list?
    deinit();	/* reinitialize */
    init();

    if (track_list.empty()) {
      return;  /* no more track(s), no more fun */
    }
  }

  if (opt_seg2trk) {
    trackfilter_seg2trk();
    // track_list may? now be invalid!
    if (--opts == 0) {
      return;
    }

    // TODO: Is this needed if seg2trk maintains the track_list?
    deinit();	/* reinitialize */
    init();
  }

  if (opt_trk2seg) {
    trackfilter_trk2seg();
    if (--opts == 0) {
      return;
    }
  }

  if (opt_title) {
    if (--opts == 0) {
      trackfilter_title();
      return;
    }
  }

  bool something_done = false;

  if (opt_pack || (opts == -1)) {	/* call our default option */
    trackfilter_pack();
    something_done = true;
  } else if (opt_merge) {
    trackfilter_merge();
    something_done = true;
  }

  if (something_done && (--opts <= 0)) {
    if (opt_title) {
      trackfilter_title();
    }
    return;
  }

  if (opt_split || opt_sdistance) {
    trackfilter_split();
    // track_list may? now be invalid!
  }

  // Performed last as previous options may have created "small" tracks.
  if (opt_minpoints) {
    minimum_points = opt_minpoints.get_result();
    if (minimum_points <= 0) {
      gbFatal("minimum_points: option value must be a positive integer!\n");
    }
    track_disp_all(trackfilter_minpoint_list_cb_f, nullptr, nullptr);
  }
}

#endif // FILTERS_ENABLED

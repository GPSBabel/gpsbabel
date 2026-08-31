/*
    seventymai - 70mai Dash Cam files

    Copyright (C) 2025 Robert Lipe, robertlipe+source@gpsbabel.org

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

#include "seventymai.h"

#include <cctype>                  // for tolower
#include <charconv>                // for from_chars
#include <string>                  // for to_string
#include <string_view>             // for string_view
#include <vector>                  // for vector

#include <QIODevice>               // for QIODevice

#include "defs.h"                  // for gbWarning, Waypoint, route_head, track_add_head, track_add_wpt
#include "src/core/file.h"         // for File
#include "src/core/textstream.h"   // for TextStream


void SeventymaiFormat::add_track_head(route_head* trk, int& trk_num)
{
  // save or delete existing track
  if (!trk->rte_waypt_empty()) {
    trk->rte_num = ++trk_num;
    trk->rte_name = "Track " + std::to_string(trk_num);
    track_add_head(trk);
  } else {
    delete trk;
  }
}

void SeventymaiFormat::read()
{
  int line_no = 0;
  int trk_num = 0;
  auto* trk = new route_head;

  QString qbuff;
  while (stream->readLineInto(&qbuff)) {
    line_no++;
    gb::string buff = qbuff.toStdString();

    // new track indicator?
    std::string_view sv = buff;
    if (sv.size() >= 4 &&
        sv[0] == '$' &&
        (sv[1] == 'V' || sv[1] == 'v') &&
        sv[2] == '0' &&
        sv[3] == '2') {
      // save or delete existing track
      add_track_head(trk, trk_num);
      // allocate new track
      trk = new route_head;
      // skip to next record
      continue;
    }

    // Split on comma
    std::vector<std::string_view> values;
    size_t start = 0;
    while (start <= sv.size()) {
      size_t comma = sv.find(',', start);
      if (comma == std::string_view::npos) {
        values.push_back(sv.substr(start));
        break;
      }
      values.push_back(sv.substr(start, comma - start));
      start = comma + 1;
    }

    if (static_cast<int>(values.size()) != kNumCols) {
      gbWarning("Expected %d columns, got %zu.  Ignoring line number %d.\n", kNumCols,
                values.size(), line_no);
      continue;
    }

    auto* wpt = new Waypoint;

    for (int i = 0; i < kNumCols; ++i) {
      std::string_view val = values[i];
      // trim
      while (!val.empty() && (val.front() == ' ' || val.front() == '\t' || val.front() == '\r' || val.front() == '\n')) {
        val.remove_prefix(1);
      }
      while (!val.empty() && (val.back() == ' ' || val.back() == '\t' || val.back() == '\r' || val.back() == '\n')) {
        val.remove_suffix(1);
      }

      switch (i + 1) {
      case kColTime: {
        int64_t tt = 0;
        auto [p, ec] = std::from_chars(val.data(), val.data() + val.size(), tt);
        if (ec == std::errc() && p == val.data() + val.size()) {
          wpt->SetCreationTime(tt);
        } else {
          gbWarning("parse of string '%.*s' on line number %d as time_t failed.\n",
                    static_cast<int>(values[0].size()), values[0].data(), line_no);
        }
        break;
      }
      case kColStatus:
        if (val.size() == 1 && (val[0] == 'A' || val[0] == 'a')) {
          wpt->fix = fix_2d;
        } else {
          wpt->fix = fix_none;
        }
        break;
      case kColLatitude: {
        try {
          size_t idx = 0;
          double lat = std::stod(std::string(val), &idx);
          if (idx == val.size()) {
            wpt->latitude = lat;
          } else {
            gbWarning("parse of string '%.*s' on line number %d as double failed.\n",
                      static_cast<int>(values[2].size()), values[2].data(), line_no);
          }
        } catch (...) {
          gbWarning("parse of string '%.*s' on line number %d as double failed.\n",
                    static_cast<int>(values[2].size()), values[2].data(), line_no);
        }
        break;
      }
      case kColLongitude: {
        try {
          size_t idx = 0;
          double lon = std::stod(std::string(val), &idx);
          if (idx == val.size()) {
            wpt->longitude = lon;
          } else {
            gbWarning("parse of string '%.*s' on line number %d as double failed.\n",
                      static_cast<int>(values[3].size()), values[3].data(), line_no);
          }
        } catch (...) {
          gbWarning("parse of string '%.*s' on line number %d as double failed.\n",
                    static_cast<int>(values[3].size()), values[3].data(), line_no);
        }
        break;
      }
      case kColCourse: {
        int course = 0;
        auto [p, ec] = std::from_chars(val.data(), val.data() + val.size(), course);
        if (ec == std::errc() && p == val.data() + val.size()) {
          wpt->set_course(static_cast<float>(course) / 100.0F);
        } else {
          gbWarning("parse of string '%.*s' on line number %d as double failed.\n",
                    static_cast<int>(values[4].size()), values[4].data(), line_no);
        }
        break;
      }
      case kColSpeed: {
        int speed = 0;
        auto [p, ec] = std::from_chars(val.data(), val.data() + val.size(), speed);
        if (ec == std::errc() && p == val.data() + val.size()) {
          wpt->set_speed(static_cast<float>(speed) / 100.0F);
        } else {
          gbWarning("parse of string '%.*s' on line number %d as double failed.\n",
                    static_cast<int>(values[5].size()), values[5].data(), line_no);
        }
        break;
      }
      case kColVideo:
        // A500 uses 0 instead of video file name
        if (val != "0") {
          wpt->notes = gb::string(val);
        }
        break;
      default:
        break;
      }
    }

    // Ignore lines that don't have active satellite status.
    if (wpt->fix == fix_none) {
      delete wpt;
      continue;
    }

    // ignore points from the NULL island.
    if ((wpt->latitude == 0.0) && (wpt->longitude == 0.0)) {
      gbWarning("Point at latitude 0, longitude 0. Ignoring line number %d.\n", line_no);
      delete wpt;
      continue;
    }

    track_add_wpt(trk, wpt);
  }

  // save or delete existing track
  add_track_head(trk, trk_num);
}

void SeventymaiFormat::rd_init(std::string_view fname)
{
  stream = new gpsbabel::TextStream;
  stream->open(fname, QIODevice::ReadOnly);
}

void SeventymaiFormat::rd_deinit()
{
  stream->close();
  delete stream;
  stream = nullptr;
}

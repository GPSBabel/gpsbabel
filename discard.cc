/*
    Discard points based on high Degree of Precision (DOP) values.

    Copyright (C) 2005-2014 Robert Lipe, robertlipe+source@gpsbabel.org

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

#include "discard.h"

#include <QDebug>              // for QDebug
#include <regex>

#include "defs.h"              // for Waypoint, gbFatal, route_head (ptr only), del_marked_wpts, route_del_marked_wpts, route_disp_all, track_del_marked_wpts, track_disp_all, waypt_disp_all, fix_none, fix_unknown
#include "src/core/logging.h"  // for FatalMsg


#if FILTERS_ENABLED

/*
 * Decide whether to keep or toss this point.
 */
void DiscardFilter::fix_process_wpt(const Waypoint* wpt)
{
  bool del = false;
  bool delh = false;
  bool delv = false;

  if ((hdopf >= 0.0) && (wpt->hdop > hdopf)) {
    delh = true;
  }
  if ((vdopf >= 0.0) && (wpt->vdop > vdopf)) {
    delv = true;
  }

  if (andopt) {
    del = delh && delv;
  } else {
    del = delh || delv;
  }

  if ((satpf >= 0) && (wpt->sat < satpf)) {
    del = true;
  }

  if ((fixnoneopt) && (wpt->fix == fix_none)) {
    del = true;
  }

  if ((fixunknownopt) && (wpt->fix == fix_unknown)) {
    del = true;
  }

  if ((eleminopt) && (wpt->altitude < eleminpf)) {
    del = true;
  }

  if ((elemaxopt) && (wpt->altitude > elemaxpf)) {
    del = true;
  }

  if (nameopt && std::regex_search(wpt->shortname.toStdString(), name_regex)) {
    del = true;
  }
  if (descopt && std::regex_search(wpt->description.toStdString(), desc_regex)) {
    del = true;
  }
  if (cmtopt && std::regex_search(wpt->notes.toStdString(), cmt_regex)) {
    del = true;
  }
  if (iconopt && std::regex_search(wpt->icon_descr.toStdString(), icon_regex)) {
    del = true;
  }

  if (del) {
    const_cast<Waypoint*>(wpt)->wpt_flags.marked_for_deletion = 1;
  }
}

void DiscardFilter::process()
{
  auto waypoint_cb_lambda = [this](const Waypoint* wpt) -> void {
    fix_process_wpt(wpt);
  };

  // Filter waypoints.
  waypt_disp_all(waypoint_cb_lambda);
  del_marked_wpts();

  // Filter tracks
  auto track_tlr_lambda = [](const route_head* rte)->void {
    track_del_marked_wpts(const_cast<route_head*>(rte));
  };
  track_disp_all(nullptr, track_tlr_lambda, waypoint_cb_lambda);

  // And routes
  auto route_tlr_lambda = [](const route_head* rte)->void {
    route_del_marked_wpts(const_cast<route_head*>(rte));
  };
  route_disp_all(nullptr, route_tlr_lambda, waypoint_cb_lambda);
}

std::regex DiscardFilter::generateRegExp(std::string_view glob_pattern)
{
  std::string rx;
  for (char c : glob_pattern) {
    if (c == '*') rx += ".*";
    else if (c == '?') rx += ".";
    else if (std::string("[](){}*+?|^$.\\").find(c) != std::string::npos) {
      rx += '\\';
      rx += c;
    } else rx += c;
  }
  return std::regex(rx, std::regex::icase);
}

void DiscardFilter::init()
{
  if (hdopopt) {
    hdopf = hdopopt.get_result();
  } else {
    hdopf = -1.0;
  }

  if (vdopopt) {
    vdopf = vdopopt.get_result();
  } else {
    vdopf = -1.0;
  }

  if (satopt) {
    satpf = satopt.get_result();
  } else {
    satpf = -1;
  }

  if (eleminopt) {
    eleminpf = eleminopt.get_result();
  }

  if (elemaxopt) {
    elemaxpf = elemaxopt.get_result();
  }

  if (nameopt) {
    try { name_regex = generateRegExp(nameopt.get_view()); } catch (...) {
      gbFatal(FatalMsg() << "discard: matchname option is an invalid expression.");
    }
  }
  if (descopt) {
    try { desc_regex = generateRegExp(descopt.get_view()); } catch (...) {
      gbFatal(FatalMsg() << "discard: matchdesc option is an invalid expression.");
    }
  }
  if (cmtopt) {
    try { cmt_regex = generateRegExp(cmtopt.get_view()); } catch (...) {
      gbFatal(FatalMsg() << "discard: matchcmt option is an invalid expression.");
    }
  }
  if (iconopt) {
    try { icon_regex = generateRegExp(iconopt.get_view()); } catch (...) {
      gbFatal(FatalMsg() << "discard: matchicon option is an invalid expression.");
    }
  }
}

#endif

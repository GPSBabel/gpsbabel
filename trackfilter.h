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
#ifndef TRACKFILTER_H_INCLUDED_
#define TRACKFILTER_H_INCLUDED_

#include <cstdint>
#include <vector>

#include "defs.h"               // for route_head (ptr only), ARG...
#include "filter.h"             // for Filter
#include "option.h"             // for OptionString, OptionBool

#if FILTERS_ENABLED || MINIMAL_FILTERS

class TrackFilter:public Filter
{
public:
  std::vector<arglist_t>* get_args() override
  {
    return &args;
  }
  void init() override;
  void process() override;
  void deinit() override;

private:

  /* Types */

  struct faketime_t {
    gb::DateTime start;
    long long step{0};
    bool force{false};
  };

  /* Constants */

  static constexpr double kDistanceLimit = 1.11319; // for points to be considered the same, meters.

  /* Member Functions */

  int trackfilter_opt_count();
  static int64_t trackfilter_parse_time_opt(std::string_view arg);
  static bool trackfilter_init_sort_cb(const route_head* ha, const route_head* hb);
  static bool trackfilter_merge_sort_cb(const Waypoint* wa, const Waypoint* wb);
  fix_type trackfilter_parse_fix(int* nsats);
  static gb::DateTime trackfilter_get_first_time(const route_head* track);
  static gb::DateTime trackfilter_get_last_time(const route_head* track);
  void trackfilter_fill_track_list_cb(const route_head* track);
  void trackfilter_minpoint_list_cb(const route_head* track);
  void trackfilter_split_init_rte_name(route_head* track, const gb::DateTime& dt);
  void trackfilter_pack_init_rte_name(route_head* track, const gb::DateTime& default_time);
  void trackfilter_title();
  void trackfilter_pack();
  void trackfilter_merge();
  void trackfilter_split();
  void trackfilter_move();
  void trackfilter_synth();
  static gb::DateTime trackfilter_range_check(std::string_view timestr);
  void trackfilter_range();
  void trackfilter_seg2trk();
  void trackfilter_trk2seg();
  static faketime_t trackfilter_faketime_check(std::string_view timestr);
  void trackfilter_faketime();
  static bool trackfilter_points_are_same(const Waypoint* wpta, const Waypoint* wptb);
  static void trackfilter_segment_head(const route_head* rte);

  /* Data Members */

  OptionString opt_merge;
  OptionBool opt_pack;
  OptionString opt_split;
  OptionString opt_sdistance;
  OptionString opt_move;
  OptionString opt_title;
  OptionString opt_start;
  OptionString opt_stop;
  OptionString opt_fix;
  OptionBool opt_course;
  OptionBool opt_speed;
  OptionString opt_name;
  OptionBool opt_seg2trk;
  OptionBool opt_trk2seg;
  OptionBool opt_segment;
  OptionString opt_faketime;
  OptionBool opt_discard;
  OptionInt opt_minpoints;
  int minimum_points{0};

  std::vector<arglist_t> args = {
    { .argstring = "move", .argval = &opt_move, .helpstring = "Correct trackpoint timestamps by a delta", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "pack", .argval = &opt_pack, .helpstring = "Pack all tracks into one", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "split", .argval = &opt_split, .helpstring = "Split by date or time interval", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "sdistance", .argval = &opt_sdistance, .helpstring = "Split by distance", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "merge", .argval = &opt_merge, .helpstring = "Merge multiple tracks for the same way", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "name", .argval = &opt_name, .helpstring = "Use only track(s) where title matches given name", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "start", .argval = &opt_start, .helpstring = "Use only track points after or at this timestamp", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "stop", .argval = &opt_stop, .helpstring = "Use only track points before or at this timestamp", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "title", .argval = &opt_title, .helpstring = "Basic title for new track(s)", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "fix", .argval = &opt_fix, .helpstring = "Synthesize GPS fixes (PPS, DGPS, 3D, 2D, NONE)", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "course", .argval = &opt_course, .helpstring = "Synthesize course", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "speed", .argval = &opt_speed, .helpstring = "Synthesize speed", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "seg2trk", .argval = &opt_seg2trk, .helpstring = "Split track at segment boundaries into multiple tracks", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "trk2seg", .argval = &opt_trk2seg, .helpstring = "Merge tracks inserting segment separators at boundaries", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "segment", .argval = &opt_segment, .helpstring = "segment tracks with abnormally long gaps", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "faketime", .argval = &opt_faketime, .helpstring = "Add specified timestamp to each trackpoint", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "discard", .argval = &opt_discard, .helpstring = "Discard track points without timestamps during merge", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "minimum_points", .argval = &opt_minpoints, .helpstring = "Discard tracks with fewer than these points", .defaultvalue = nullptr, .argtype = ARGTYPE_INT, .minvalue = "0", .maxvalue = "50" },
  };

  std::vector<route_head*> track_list;
  bool opt_interval = false;
  bool opt_distance = false;
  bool need_time{};		/* initialized within trackfilter_init */

};

#endif // FILTERS_ENABLED
#endif // TRACKFILTER_H_INCLUDED_

/*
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
#ifndef GEOCACHE_H_INCLUDED_
#define GEOCACHE_H_INCLUDED_

#include <string_view>          // for std::string_view
#include <vector>               // for std::vector

#include "src/core/datetime.h"  // for DateTime
#include "src/core/gbtypes.h"   // for gb::string


/*
 * Extended data if waypoint happens to represent a geocache.  This is
 * totally voluntary data...
 */
class Geocache
{
public:

  /* Types */

  enum class type_t {
    gt_unknown = 0,
    gt_traditional,
    gt_multi,
    gt_virtual,
    gt_letterbox,
    gt_event,
    gt_surprise,
    gt_webcam,
    gt_earth,
    gt_locationless,
    gt_benchmark, /* Extension to Groundspeak for GSAK */
    gt_cito,
    gt_ape,
    gt_mega,
    gt_wherigo
  };

  enum class container_t {
    gc_unknown = 0,
    gc_micro,
    gc_other,
    gc_regular,
    gc_large,
    gc_virtual,
    gc_small
  };

  enum class status_t {
    gs_unknown = 0,
    gs_true,
    gs_false
  };

  class UtfString
  {
  public:

    gb::string strip_html() const;

    bool is_html{false};
    gb::string utf_string;
  };

  /* Member Functions */

  void set_type(std::string_view type_name);
  gb::string get_type() const;
  void set_container(std::string_view container_name);
  gb::string get_container() const;
  gb::string get_icon() const;

  /* Data Members */

  long long id{0}; /* The decimal cache number */
  type_t type:5{type_t::gt_unknown};
  container_t container:4{container_t::gc_unknown};
  unsigned int diff:6{0}; /* (multiplied by ten internally) */
  unsigned int terr:6{0}; /* (likewise) */
  status_t is_archived:2{status_t::gs_unknown};
  status_t is_available:2{status_t::gs_unknown};
  status_t is_memberonly:2{status_t::gs_unknown};
  status_t has_customcoords:2{status_t::gs_unknown};
  gpsbabel::DateTime last_found;
  gb::string placer; /* Placer name */
  int placer_id{0}; /* Placer id */
  gb::string hint; /* all these UTF8, XML entities removed, May be not HTML. */
  UtfString desc_short;
  UtfString desc_long;
  int favorite_points{0};
  gb::string personal_note;

private:

  /* Types */

  struct type_mapping {
    type_t type;
    const char* name;
  };

  struct container_mapping {
    container_t container;
    const char* name;
  };

  /* Constants */

  static const std::vector<type_mapping> type_map;
  static const std::vector<container_mapping> container_map;
};
#endif // GEOCACHE_H_INCLUDED_

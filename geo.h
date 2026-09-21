/*
    Copyright (C) 2002 Robert Lipe, robertlipe+source@gpsbabel.org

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
#ifndef GEO_H_INCLUDED_
#define GEO_H_INCLUDED_

#include <vector>            // for std::vector

#include "defs.h"
#include "format.h"          // for Format
#include "geocache.h"        // for Geocache, Geocache::container_t
#include "option.h"          // for OptionBool, OptionString
#include "tinyxml2.h"        // for tinyxml2::XMLDocument, XMLElement


class GeoFormat : public Format
{
public:
  using Format::Format;

  std::vector<arglist_t>* get_args() override
  {
    return &geo_args;
  }

  ff_type get_type() const override
  {
    return ff_type_file;
  }

  std::vector<ff_cap> get_cap() const override
  {
    return { (ff_cap)(ff_cap_read | ff_cap_write), ff_cap_none, ff_cap_none };
  }
  void rd_init(std::string_view fname) override
  {}
  void read() override;
  void wr_init(std::string_view fname) override
  {}
  void write() override;

private:

  /* Member Functions */

  static void GeoReadLoc(tinyxml2::XMLDocument& doc);
  void geo_waypt_pr(const Waypoint* waypointp, tinyxml2::XMLElement* parent, tinyxml2::XMLDocument& doc);
  static Geocache::container_t wpt_container(std::string_view args);

  /* Data Members */

  OptionString deficon;

  std::vector<arglist_t> geo_args = {
    { .argstring = "deficon", .argval = &deficon, .helpstring = "Default icon name", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
  };
};
#endif // GEO_H_INCLUDED_

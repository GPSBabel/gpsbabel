/*
    Copyright (C) 2016 Robert Lipe, robertlipe+source@gpsbabel.org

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
#ifndef GEOJSON_H_INCLUDED_
#define GEOJSON_H_INCLUDED_

#include <string_view>
#include <vector>          // for std::vector

#include "src/core/json_shim.h" // for JsonObject, JsonArray

#include "defs.h"             // for arglist_t, Waypoint, route_head, ARG_NOMINMAX, ARGTYPE_STRING, ff_type, ARGTYPE_BOOL, FF_CAP_RW_ALL, ff_cap
#include "format.h"           // for Format
#include "option.h"           // for OptionString, OptionBool
#include "src/core/file.h"    // for File

class GeoJsonFormat : public Format
{
public:
  /* Member Functions */

  std::vector<arglist_t>* get_args() override
  {
    return &geojson_args;
  }

  ff_type get_type() const override
  {
    return ff_type_file;
  }

  std::vector<ff_cap> get_cap() const override
  {
    return FF_CAP_RW_ALL;
  }

  void rd_init(std::string_view fname) override;
  void read() override;
  void rd_deinit() override;
  void wr_init(std::string_view fname) override;
  void write() override;
  void wr_deinit() override;

private:
  /* Member Functions */

  void geojson_waypt_pr(const Waypoint* waypoint) const;
  static Waypoint* waypoint_from_coordinates(const gb::JsonArray& coordinates);
  static void routes_from_polygon_coordinates(const gb::JsonArray& polygon);
  void geojson_track_hdr(const route_head* track);
  void geojson_track_disp(const Waypoint* trackpoint) const;
  void geojson_track_tlr(const route_head* unused);
  void geojson_route_hdr(const route_head* route);
  void geojson_route_disp(const Waypoint* routepoint) const;
  void geojson_route_tlr(const route_head* unused);

  /* Data Members */

  gb::File* ifd{nullptr};
  gb::File* ofd{nullptr};
  OptionBool compact_opt;
  OptionString name_opt;
  OptionString desc_opt;
  gb::JsonObject* track_object = nullptr;
  gb::JsonArray* track_coords = nullptr;
  gb::JsonObject* route_object = nullptr;
  gb::JsonArray* route_coords = nullptr;

  static constexpr std::string_view FEATURE_COLLECTION = "FeatureCollection";
  static constexpr std::string_view FEATURE = "Feature";
  static constexpr std::string_view POINT = "Point";
  static constexpr std::string_view MULTIPOINT = "MultiPoint";
  static constexpr std::string_view LINESTRING = "LineString";
  static constexpr std::string_view MULTILINESTRING = "MultiLineString";
  static constexpr std::string_view POLYGON = "Polygon";
  static constexpr std::string_view MULTIPOLYGON = "MultiPolygon";
  static constexpr std::string_view TYPE = "type";
  static constexpr std::string_view FEATURES = "features";
  static constexpr std::string_view COORDINATES = "coordinates";
  static constexpr std::string_view GEOMETRY = "geometry";
  static constexpr std::string_view PROPERTIES = "properties";
  static constexpr std::string_view URL = "url";
  static constexpr std::string_view URLNAME = "urlname";

  std::vector<arglist_t> geojson_args = {
    { .argstring = "compact", .argval = &compact_opt, .helpstring = "Compact Output. Default is off", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "name", .argval = &name_opt, .helpstring = "Property key to use for name", .defaultvalue = "name", .argtype = ARGTYPE_STRING },
    { .argstring = "desc", .argval = &desc_opt, .helpstring = "Property key to use for description", .defaultvalue = "description", .argtype = ARGTYPE_STRING },
  };

  gb::JsonArray* feature_collection = nullptr;

};
#endif // GEOJSON_H_INCLUDED_

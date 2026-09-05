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

#include "defs.h"
#include "geojson.h"
#include "src/core/file.h"         // for File
#include "src/core/json_shim.h"
#include "src/core/logging.h"      // for Fatal


void
GeoJsonFormat::rd_init(std::string_view fname)
{
  ifd = new gb::File(fname);
  /*
   * Deliberately not gb::File::Text: it translates line endings on read, so
   * the parser would not see the bytes that are actually on disk. JSON treats
   * CR and LF alike as whitespace, so the translation gains nothing.
   */
  ifd->open(gb::File::ReadOnly);
}

void
GeoJsonFormat::wr_init(std::string_view fname)
{
  feature_collection = new gb::JsonArray;
  ofd = new gb::File(fname);
  ofd->open(gb::File::WriteOnly);
}

void
GeoJsonFormat::geojson_waypt_pr(const Waypoint* waypoint) const
{
  gb::JsonObject geometry;
  geometry[TYPE] = POINT;
  gb::JsonArray coordinates;
  coordinates.append(waypoint->longitude);
  coordinates.append(waypoint->latitude);
  if (waypoint->altitude != unknown_alt && waypoint->altitude != 0) {
    coordinates.append(waypoint->altitude);
  }
  geometry[COORDINATES] = coordinates;

  gb::JsonObject feature;
  feature[TYPE] = FEATURE;
  feature[GEOMETRY] = geometry;

  // Build up the properties.
  gb::JsonObject properties;
  if (!waypoint->shortname.empty()) {
    properties[name_opt.get()] = waypoint->shortname;
  }
  if (!waypoint->description.empty()) {
    properties[desc_opt.get()] = waypoint->description;
  }
  if (waypoint->HasUrlLink()) {
    const UrlLink& link = waypoint->GetUrlLink();
    if (!link.url_.empty()) {
      properties[URL] = link.url_;
    }
    if (!link.url_link_text_.empty()) {
      properties[URLNAME] = link.url_link_text_;
    }
  }
  if (!properties.empty()) {
    feature[PROPERTIES] = properties;
  }

  feature_collection->append(feature);
}

void
GeoJsonFormat::rd_deinit()
{
  ifd->close();
  delete ifd;
  ifd = nullptr;
}

void
GeoJsonFormat::wr_deinit()
{
  gb::JsonObject object;
  object[TYPE] = FEATURE_COLLECTION;
  object[FEATURES]  = *feature_collection;

  std::string json_str = gb::dump_json(object, compact_opt);
  ofd->write(json_str);
  ofd->close();

  delete ofd;
  ofd = nullptr;
  delete feature_collection;
  feature_collection = nullptr;
}

Waypoint*
GeoJsonFormat::waypoint_from_coordinates(const gb::JsonArray& coordinates)
{
  auto* waypoint = new Waypoint();
  waypoint->latitude = coordinates.at(1).toDouble();
  waypoint->longitude = coordinates.at(0).toDouble();
  if (coordinates.size() > 2) {
    waypoint->altitude = coordinates.at(2).toDouble();
  }
  return waypoint;
}

void
GeoJsonFormat::routes_from_polygon_coordinates(const gb::JsonArray& polygon)
{
  for (const auto& lineString : polygon) {
    gb::JsonArray coordinates = lineString.toArray();
    auto* route = new route_head;
    route_add_head(route);
    for (const auto& coordinate : coordinates) {
      auto* waypoint = waypoint_from_coordinates(coordinate.toArray());
      route_add_wpt(route, waypoint);
    }
  }
}

void
GeoJsonFormat::read()
{
  /*
   * Hand the bytes to the parser. Decoding to QString and re-encoding with
   * toUtf8() copies the whole buffer an extra time and, worse, launders invalid
   * UTF-8: the decode substitutes U+FFFD, so a corrupt file parses
   * "successfully" and the damage lands silently in the output. Parsing the
   * QByteArray reports gb::JsonParseError::IllegalUTF8String instead.
   */
  std::string error_msg;
  gb::JsonObject rootObject = gb::parse_json(ifd->readAll(), error_msg);
  if (!error_msg.empty()) {
    gbFatal(FatalMsg().nospace() << "GeoJSON parse error in " << ifd->fileName() << ": " << error_msg);
  }

  if (rootObject[TYPE] != FEATURE_COLLECTION) {
    return;
  }
  gb::JsonArray features = rootObject.value(FEATURES).toArray();
  for (const auto& featureRef : features) {
    gb::JsonObject feature = featureRef.toObject();
    gb::JsonObject properties = feature.value(PROPERTIES).toObject();
    gb::string name;
    gb::string description;
    if (!properties.empty()) {
      auto name_key = name_opt.get();
      auto desc_key = desc_opt.get();
      if (properties.contains(name_key)) {
        name = properties[name_key].toString();
      }
      if (properties.contains(desc_key)) {
        description = properties[desc_key].toString();
      }
    }

    gb::JsonObject geometry = feature.value(GEOMETRY).toObject();
    auto geometry_type = geometry[TYPE];
    if (geometry_type == POINT) {
      gb::JsonArray coordinates = geometry.value(COORDINATES).toArray();
      auto* waypoint = waypoint_from_coordinates(coordinates);
      waypoint->shortname = name;
      waypoint->description = description;
      if (properties.contains(URL)) {
        gb::string url = properties[URL].toString();
        if (properties.contains(URLNAME)) {
          gb::string url_text = properties[URLNAME].toString();
          waypoint->AddUrlLink(UrlLink(url, url_text));
        } else {
          waypoint->AddUrlLink(UrlLink(url));
        }
      }
      waypt_add(waypoint);
    } else if (geometry_type == MULTIPOINT) {
      gb::JsonArray coordinates = geometry.value(COORDINATES).toArray();
      for (const auto& coordinate : coordinates) {
        auto* waypoint = waypoint_from_coordinates(coordinate.toArray());
        waypt_add(waypoint);
      }
    } else if (geometry_type == LINESTRING) {
      gb::JsonArray coordinates = geometry.value(COORDINATES).toArray();
      auto* route = new route_head;
      route->rte_name = name;
      route_add_head(route);
      for (const auto& coordinate : coordinates) {
        auto* waypoint = waypoint_from_coordinates(coordinate.toArray());
        route_add_wpt(route, waypoint);
      }
    } else if (geometry_type == POLYGON) {
      gb::JsonArray polygon = geometry.value(COORDINATES).toArray();
      routes_from_polygon_coordinates(polygon);
    } else if (geometry_type == MULTIPOLYGON) {
      gb::JsonArray polygons = geometry.value(COORDINATES).toArray();
      for (const auto& polygonRef : polygons) {
        routes_from_polygon_coordinates(polygonRef.toArray());
      }
    } else if (geometry_type == MULTILINESTRING) {
      gb::JsonArray line_strings = geometry.value(COORDINATES).toArray();
      for (const auto& line_string : line_strings) {
        gb::JsonArray coordinates = line_string.toArray();
        auto* route = new route_head;
        route->rte_name = name;
        track_add_head(route);
        for (const auto& coordinate : coordinates) {
          auto* waypoint = waypoint_from_coordinates(coordinate.toArray());
          route_add_wpt(route, waypoint);
        }
      }
    }
  }
}


void GeoJsonFormat::geojson_track_hdr(const route_head* track)
{
  track_object = new gb::JsonObject();

  (*track_object)[TYPE] = FEATURE;
  track_coords = new gb::JsonArray();

  gb::JsonObject properties;
  if (!track->rte_name.empty()) {
    properties[name_opt.get()] = track->rte_name;
  }
  properties["gpsbabel_feature"] = "track";
  (*track_object)[PROPERTIES] = properties;
}

void GeoJsonFormat::geojson_track_disp(const Waypoint* trackpoint) const
{

  gb::JsonArray coords;
  coords.append(trackpoint->longitude);
  coords.append(trackpoint->latitude);
  if (trackpoint->altitude != unknown_alt && trackpoint->altitude != 0) {
    coords.append(trackpoint->altitude);
  }
  track_coords->append(coords);
}

void GeoJsonFormat::geojson_track_tlr(const route_head* /*unused*/)
{
  gb::JsonObject geometry;
  geometry[TYPE] = LINESTRING;
  geometry[COORDINATES] = *track_coords;
  (*track_object)[GEOMETRY] = geometry;
  feature_collection->append(*track_object);
  delete track_object;
  track_object = nullptr;
  delete track_coords;
  track_coords = nullptr;
}

void GeoJsonFormat::geojson_route_hdr(const route_head* route)
{
  route_object = new gb::JsonObject();
  (*route_object)[TYPE] = FEATURE;
  route_coords = new gb::JsonArray();

  gb::JsonObject properties;
  if (!route->rte_name.empty()) {
    properties[name_opt.get()] = route->rte_name;
  }
  properties["gpsbabel_feature"] = "route";
  (*route_object)[PROPERTIES] = properties;
}

void GeoJsonFormat::geojson_route_disp(const Waypoint* routepoint) const
{
  gb::JsonArray coords;
  coords.append(routepoint->longitude);
  coords.append(routepoint->latitude);
  if (routepoint->altitude != unknown_alt && routepoint->altitude != 0) {
    coords.append(routepoint->altitude);
  }
  route_coords->append(coords);

  gb::JsonObject props = (*route_object)[PROPERTIES].toObject();
  gb::JsonArray routepoints_array = props["routepoints"].toArray();
  gb::JsonObject pt_obj;
  pt_obj["lat"] = routepoint->latitude;
  pt_obj["lng"] = routepoint->longitude;
  pt_obj["name"] = routepoint->shortname.c_str();
  routepoints_array.append(pt_obj);
  props["routepoints"] = routepoints_array;
  (*route_object)[PROPERTIES] = props;
}

void GeoJsonFormat::geojson_route_tlr(const route_head* /*unused*/)
{
  gb::JsonObject geometry;
  geometry[TYPE] = LINESTRING;
  geometry[COORDINATES] = *route_coords;
  (*route_object)[GEOMETRY] = geometry;
  feature_collection->append(*route_object);
  delete route_object;
  route_object = nullptr;
  delete route_coords;
  route_coords = nullptr;
}

void
GeoJsonFormat::write()
{
  auto geojson_waypt_pr_lambda = [this](const Waypoint* waypointp)->void {
    geojson_waypt_pr(waypointp);
  };
  waypt_disp_all(geojson_waypt_pr_lambda);

  auto geojson_track_hdr_lambda = [this](const route_head* rte)->void {
    geojson_track_hdr(rte);
  };
  auto geojson_track_tlr_lambda = [this](const route_head* rte)->void {
    geojson_track_tlr(rte);
  };
  auto geojson_track_disp_lambda = [this](const Waypoint* waypointp)->void {
    geojson_track_disp(waypointp);
  };
  track_disp_all(geojson_track_hdr_lambda, geojson_track_tlr_lambda, geojson_track_disp_lambda);

  auto geojson_route_hdr_lambda = [this](const route_head* rte)->void {
    geojson_route_hdr(rte);
  };
  auto geojson_route_tlr_lambda = [this](const route_head* rte)->void {
    geojson_route_tlr(rte);
  };
  auto geojson_route_disp_lambda = [this](const Waypoint* waypointp)->void {
    geojson_route_disp(waypointp);
  };
  route_disp_all(geojson_route_hdr_lambda, geojson_route_tlr_lambda, geojson_route_disp_lambda);
}

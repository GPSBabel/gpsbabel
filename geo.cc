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

#include "geo.h"

#include <cstdio>                // for sscanf, snprintf
#include <string>
#include <string_view>

#include "defs.h"
#include "geocache.h"            // for Geocache, Geocache::container_t
#include "src/core/file.h"       // for File
#include "tinyxml2.h"            // for XMLDocument, XMLElement, XMLDeclaration, etc.


void GeoFormat::GeoReadLoc(tinyxml2::XMLDocument& doc)
{
  tinyxml2::XMLElement* loc = doc.FirstChildElement("loc");
  if (!loc) {
    return;
  }

  for (tinyxml2::XMLElement* wpt_elem = loc->FirstChildElement("waypoint");
       wpt_elem != nullptr;
       wpt_elem = wpt_elem->NextSiblingElement("waypoint")) {

    auto* wpt = new Waypoint;
    wpt->AllocGCData();
    // There is no 'unknown' alt value and so many reference files have
    // leaked it that we just paper over that here.
    wpt->altitude = 0;

    for (tinyxml2::XMLElement* child = wpt_elem->FirstChildElement();
         child != nullptr;
         child = child->NextSiblingElement()) {
      std::string_view tag = child->Name() ? child->Name() : "";
      const char* text = child->GetText();
      std::string_view text_view = text ? text : "";

      if (tag == "name") {
        const char* id = child->Attribute("id");
        if (id) {
          wpt->shortname = id;
        }
        wpt->description = text_view;
      } else if (tag == "coord") {
        double lat = 0.0;
        double lon = 0.0;
        if (child->QueryDoubleAttribute("lat", &lat) == tinyxml2::XML_SUCCESS) {
          wpt->latitude = lat;
        }
        if (child->QueryDoubleAttribute("lon", &lon) == tinyxml2::XML_SUCCESS) {
          wpt->longitude = lon;
        }
      } else if (tag == "type") {
        wpt->icon_descr = text_view;
      } else if (tag == "link") {
        const char* link_text = child->Attribute("text");
        waypt_add_url(wpt, gb::string(text_view), gb::string(link_text ? link_text : ""));
      } else if (tag == "difficulty") {
        double diff = 0.0;
        if (sscanf(text_view.data(), "%lf", &diff) == 1) {
          wpt->gc_data->diff = static_cast<int>(diff * 10.0);
        }
      } else if (tag == "terrain") {
        double terr = 0.0;
        if (sscanf(text_view.data(), "%lf", &terr) == 1) {
          wpt->gc_data->terr = static_cast<int>(terr * 10.0);
        }
      } else if (tag == "container") {
        wpt->gc_data->container = wpt_container(text_view);
      }
    }

    waypt_add(wpt);
  }
}

void GeoFormat::read()
{
  gpsbabel::File ifile = gpsbabel::File(fname);
  ifile.open(QIODevice::ReadOnly);
  QByteArray data = ifile.readAll();
  ifile.close();

  tinyxml2::XMLDocument doc;
  tinyxml2::XMLError err = doc.Parse(data.constData(), data.size());
  if (err != tinyxml2::XML_SUCCESS) {
    gbFatal("Read error: %s (%s, line %d)\n",
            doc.ErrorStr(),
            gbLogCStr(ifile.fileName()),
            doc.ErrorLineNum());
  }

  GeoReadLoc(doc);
}

Geocache::container_t GeoFormat::wpt_container(std::string_view args)
{
  int val = 0;
  if (sscanf(args.data(), "%d", &val) != 1) {
    return Geocache::container_t::gc_unknown;
  }

  switch (val) {
  case 1:
    return Geocache::container_t::gc_unknown;
  case 2:
    return Geocache::container_t::gc_micro;
  case 3:
    return Geocache::container_t::gc_regular;
  case 4:
    return Geocache::container_t::gc_large;
  case 5:
    return Geocache::container_t::gc_virtual;
  case 6:
    return Geocache::container_t::gc_other;
  case 8:
    return Geocache::container_t::gc_small;
  default:
    return Geocache::container_t::gc_unknown;
  }
}

void GeoFormat::geo_waypt_pr(const Waypoint* waypointp, tinyxml2::XMLElement* parent, tinyxml2::XMLDocument& doc)
{
  tinyxml2::XMLElement* wpt = doc.NewElement("waypoint");
  parent->InsertEndChild(wpt);

  tinyxml2::XMLElement* name = doc.NewElement("name");
  name->SetAttribute("id", waypointp->shortname.c_str());
  tinyxml2::XMLText* cdata = doc.NewText(waypointp->description.c_str());
  cdata->SetCData(true);
  name->InsertEndChild(cdata);
  wpt->InsertEndChild(name);

  tinyxml2::XMLElement* coord = doc.NewElement("coord");
  char lat_buf[32];
  char lon_buf[32];
  snprintf(lat_buf, sizeof(lat_buf), "%f", waypointp->latitude);
  snprintf(lon_buf, sizeof(lon_buf), "%f", waypointp->longitude);
  coord->SetAttribute("lat", lat_buf);
  coord->SetAttribute("lon", lon_buf);
  wpt->InsertEndChild(coord);

  tinyxml2::XMLElement* type_elem = doc.NewElement("type");
  type_elem->SetText(deficon ? deficon.c_str() : waypointp->icon_descr.c_str());
  wpt->InsertEndChild(type_elem);

  if (waypointp->HasUrlLink()) {
    tinyxml2::XMLElement* link = doc.NewElement("link");
    link->SetAttribute("text ", "Cache Details");
    const UrlLink& url_link = waypointp->GetUrlLink();
    link->SetText(url_link.url_.c_str());
    wpt->InsertEndChild(link);
  }

  if (waypointp->gc_data && waypointp->gc_data->diff) {
    tinyxml2::XMLElement* diff = doc.NewElement("difficulty");
    diff->SetText(waypointp->gc_data->diff / 10);
    wpt->InsertEndChild(diff);

    tinyxml2::XMLElement* terr = doc.NewElement("terrain");
    terr->SetText(waypointp->gc_data->terr / 10);
    wpt->InsertEndChild(terr);

    int v = 1;
    switch (waypointp->gc_data->container) {
    case Geocache::container_t::gc_unknown:
      v = 1;
      break;
    case Geocache::container_t::gc_micro:
      v = 2;
      break;
    case Geocache::container_t::gc_regular:
      v = 3;
      break;
    case Geocache::container_t::gc_large:
      v = 4;
      break;
    case Geocache::container_t::gc_virtual:
      v = 5;
      break;
    case Geocache::container_t::gc_other:
      v = 6;
      break;
    case Geocache::container_t::gc_small:
      v = 8;
      break;
    default:
      v = 1;
      break;
    }
    tinyxml2::XMLElement* container = doc.NewElement("container");
    container->SetText(v);
    wpt->InsertEndChild(container);
  }
}

void GeoFormat::write()
{
  tinyxml2::XMLDocument doc;
  tinyxml2::XMLDeclaration* decl = doc.NewDeclaration("xml version=\"1.0\" encoding=\"UTF-8\"");
  doc.InsertFirstChild(decl);

  tinyxml2::XMLElement* loc = doc.NewElement("loc");
  loc->SetAttribute("version", "1.0");
  loc->SetAttribute("src", "EasyGPS");
  doc.InsertEndChild(loc);

  auto geo_waypt_pr_lambda = [this, loc, &doc](const Waypoint* waypointp)->void {
    geo_waypt_pr(waypointp, loc, doc);
  };
  waypt_disp_all(geo_waypt_pr_lambda);

  tinyxml2::XMLPrinter printer(nullptr, false, 0); // compact / flat format
  doc.Print(&printer);

  gpsbabel::File ofile = gpsbabel::File(fname);
  ofile.open(QIODevice::WriteOnly | QIODevice::Text);
  ofile.write(printer.CStr(), printer.CStrSize() - 1);
  ofile.close();
}

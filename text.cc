/*
    Output only format for Human Readable formats.

    Copyright (C) 2004 Scott Brynen, scott (at) brynen.com
    Copyright (C) 2002-2014 Robert Lipe, robertlipe+source@gpsbabel.org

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

#include "text.h"

#include <QIODevice>               // for QIODevice, QIODevice::WriteOnly
#include <regex>
#include <QString>                 // for QString, operator!=
#include <QTextStream>             // for QTextStream
#include <Qt>                      // for CaseInsensitive

#include <cstdint>                 // for int32_t

#include "defs.h"
#include "formspec.h"              // for FormatSpecificDataList, kFsGpx
#include "geocache.h"              // for Geocache, Geocache::UtfString
#include "jeeps/gpsmath.h"         // for GPS_Math_WGS84_To_UTM_EN
#include "src/core/datetime.h"     // for DateTime
#include "src/core/textstream.h"   // for TextStream
#include "src/core/xmltag.h"       // for xml_findfirst, xml_tag, xml_attribute, fs_xml, xml_findnext


void
TextFormat::wr_init(const QString& fname)
{
  waypoint_count = 0;
  output_name = fname.toStdString();
  if (!split_output) {
    file_out = new gpsbabel::TextStream;
    file_out->open(output_name, QIODevice::WriteOnly);
  }
  mkshort_handle = new MakeShort;

  if (opt_degformat.get_view() == "ddd" || opt_degformat.get_view() == "dmm" || opt_degformat.get_view() == "dms") {
    degformat = opt_degformat.c_str()[2];
  } else {
    gbFatal("Unrecognized degformat %s, expected 'ddd', 'dmm' or 'dms'.\n", gbLogCStr(opt_degformat));
  }

  if (!opt_altunits.empty() && opt_altunits.c_str()[0] == 'f') {
    altunits = 'f';
  } else if (!opt_altunits.empty() && opt_altunits.c_str()[0] == 'm') {
    altunits = 'm';
  } else {
    gbFatal("Unrecognized altunits %s, expected 'f' for feet or 'm' for meters.\n", gbLogCStr(opt_altunits));
  }

}

void
TextFormat::wr_deinit()
{
  if (!split_output) {
    file_out->close();
    delete file_out;
    file_out = nullptr;
  }
  delete mkshort_handle;
  mkshort_handle = nullptr;
  output_name.clear();
}

void
TextFormat::text_disp(const Waypoint* wpt)
{
  int32_t utmz;
  double utme;
  double utmn;
  char utmzc;

  waypoint_count++;

  if (split_output) {
    gb::string thisfname = output_name + std::to_string(waypoint_count);
    file_out = new gpsbabel::TextStream;
    file_out->open(thisfname, QIODevice::WriteOnly);
  }

  GPS_Math_WGS84_To_UTM_EN(wpt->latitude, wpt->longitude,
                           &utme, &utmn, &utmz, &utmzc);
  char pos_buf[128];
  gb::string deg_str = pretty_deg_format(wpt->latitude, wpt->longitude, degformat, " ", false);
  if (wpt->altitude != unknown_alt) {
    int alt_val = static_cast<int>((altunits == 'f') ? METERS_TO_FEET(wpt->altitude) : wpt->altitude);
    snprintf(pos_buf, sizeof(pos_buf), "%s (%d%c %6.0f %7.0f) alt:%d",
             deg_str.c_str(), utmz, utmzc, utme, utmn, alt_val);
  } else {
    snprintf(pos_buf, sizeof(pos_buf), "%s (%d%c %6.0f %7.0f)",
             deg_str.c_str(), utmz, utmzc, utme, utmn);
  }
  gb::string sn;
  if (global_opts.synthesize_shortnames) {
    sn = mkshort_handle->mkshort_from_wpt(wpt).toStdString();
  } else {
    sn = wpt->shortname;
  }
  char line_buf[128];
  snprintf(line_buf, sizeof(line_buf), "%-16s  %59s\n", sn.c_str(), pos_buf);
  *file_out << line_buf;

  if (wpt->description != wpt->shortname) {
    *file_out << wpt->description.c_str();
    if (!wpt->gc_data->placer.empty()) {
      *file_out << " by " << wpt->gc_data->placer.c_str();
    }
  }
  if (wpt->gc_data->terr) {
    char gc_buf[128];
    snprintf(gc_buf, sizeof(gc_buf), " - %s / %s - (%d%s / %d%s)\n",
             wpt->gc_data->get_type().c_str(),
             wpt->gc_data->get_container().c_str(),
             static_cast<int>(wpt->gc_data->diff / 10),
             (wpt->gc_data->diff % 10) ? ".5" : "",
             static_cast<int>(wpt->gc_data->terr / 10),
             (wpt->gc_data->terr % 10) ? ".5" : "");
    *file_out << gc_buf;
    if (!wpt->gc_data->desc_short.utf_string.empty()) {
      *file_out << "\n" << wpt->gc_data->desc_short.strip_html().c_str() << "\n";
    }
    if (!wpt->gc_data->desc_long.utf_string.empty()) {
      *file_out << "\n" << wpt->gc_data->desc_long.strip_html().c_str() << "\n";
    }
    if (!wpt->gc_data->hint.empty()) {
      gb::string hint;
      if (txt_encrypt) {
        hint = rot13(wpt->gc_data->hint);
      } else {
        hint = wpt->gc_data->hint;
      }
      *file_out << "\nHint: " << hint.c_str() << "\n";
    }
  } else if (!wpt->notes.empty() && (wpt->description.empty() || wpt->notes != wpt->description)) {
    *file_out << "\n" << wpt->notes.c_str() << "\n";
  }

  if (includelogs) {
    const auto* fs_gpx = reinterpret_cast<fs_xml*>(wpt->fs.FsChainFind(kFsGpx));
    if (fs_gpx && fs_gpx->tag) {
      XmlTag* root = fs_gpx->tag;
      XmlTag* curlog = root->xml_findfirst("groundspeak:log");
      while (curlog) {
        *file_out << "\n";

        XmlTag* logpart = curlog->xml_findfirst("groundspeak:type");
        if (logpart) {
          *file_out << logpart->cdata << " by ";
        }

        logpart = curlog->xml_findfirst("groundspeak:finder");
        if (logpart) {
          *file_out << logpart->cdata << " on ";
        }

        logpart = curlog->xml_findfirst("groundspeak:date");
        if (logpart) {
          gpsbabel::DateTime logtime = xml_parse_time(logpart->cdata).toUTC();
          *file_out << logtime.toString("yyyy-MM-dd") << "\n";
        }

        logpart = curlog->xml_findfirst("groundspeak:log_wpt");
        if (logpart) {
          double lat = 0.0;
          double lon = 0.0;
          sscanf(logpart->xml_attribute("lat").c_str(), "%lf", &lat);
          sscanf(logpart->xml_attribute("lon").c_str(), "%lf", &lon);
          *file_out << pretty_deg_format(lat, lon, degformat, " ", false) << "\n";
        }

        logpart = curlog->xml_findfirst("groundspeak:text");
        if (logpart) {
          gb::string encstr = logpart->xml_attribute("encoded");
          bool encoded = encstr.empty() || (encstr.front() != 'F' && encstr.front() != 'f');

          gb::string s;
          if (txt_encrypt && encoded) {
            s = rot13(logpart->cdata);
          } else {
            s = logpart->cdata;
          }

          *file_out << s;
        }

        *file_out << "\n";
        curlog = curlog->xml_findnext(root, "groundspeak:log");
      }
    }
  }
  if (!suppresssep) {
    *file_out << "\n-----------------------------------------------------------------------------\n";
  } else {
    *file_out << "\n";
  }

  if (split_output) {
    file_out->close();
    delete file_out;
    file_out = nullptr;
  }
}

void
TextFormat::write()
{
  if (!suppresssep && !split_output) {
    *file_out << "-----------------------------------------------------------------------------\n";
  }
  mkshort_handle->set_length(6);
  auto text_disp_lambda = [this](const Waypoint* waypointp)->void {
    text_disp(waypointp);
  };
  waypt_disp_all(text_disp_lambda);
}

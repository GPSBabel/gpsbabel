/*
    Output only format for Human Readable formats.

    Copyright (C) 2004 Scott Brynen, scott (at) brynen.com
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

#include "html.h"

#include <QChar>                   // for QChar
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
#include "mkshort.h"               // for MakeShort
#include "src/core/datetime.h"     // for DateTime
#include "src/core/textstream.h"   // for TextStream
#include "src/core/xmltag.h"       // for xml_findfirst, xml_tag, xml_attribute, fs_xml, xml_findnext


void
HtmlFormat::wr_init(std::string_view fname)
{
  file_out = new gpsbabel::TextStream;
  file_out->open(fname, QIODevice::WriteOnly);
  mkshort_handle = new MakeShort;

  static const std::regex re("^(?:ddd|dmm|dms)$");
  if (std::regex_match(opt_degformat.get().toStdString(), re)) {
    degformat = opt_degformat.get().at(2).toLatin1();
  } else {
    gbFatal("Unrecognized degformat %s, expected 'ddd', 'dmm' or 'dms'.\n", gbLogCStr(opt_degformat));
  }

  if (opt_altunits.get().startsWith('f')) {
    altunits = 'f';
  } else if (opt_altunits.get().startsWith('m')) {
    altunits = 'm';
  } else {
    gbFatal("Unrecognized altunits %s, expected 'f' for feet or 'm' for meters.\n", gbLogCStr(opt_altunits));
  }

}

void
HtmlFormat::wr_deinit()
{
  file_out->close();
  delete file_out;
  file_out = nullptr;
  delete mkshort_handle;
  mkshort_handle = nullptr;
}

QString HtmlFormat::create_id(int sequence_number)
{
  // It's easier to create a legal fragment and identifer from scratch than
  // from user supplied text.
  return QStringLiteral("WPT%1").arg(sequence_number, 3, 10, QChar('0'));
}

void
HtmlFormat::html_disp(const Waypoint* wpt) const
{
  int32_t utmz;
  double utme;
  double utmn;
  char utmzc;


  GPS_Math_WGS84_To_UTM_EN(wpt->latitude, wpt->longitude,
                           &utme, &utmn, &utmz, &utmzc);

  *file_out << "  <div id=\"" << create_id(waypoint_number) << "\"><hr>\n";
  *file_out << "    <table style=\"width:100%\">\n";
  QString sn = global_opts.synthesize_shortnames ? mkshort_handle->mkshort_from_wpt(wpt) : QString::fromStdString(wpt->shortname);
  *file_out << "      <tr>\n";
  *file_out << "        <td>\n";
  *file_out << "          <p class=\"gpsbabelwaypoint\">" << sn << " - ";
  *file_out << QStringLiteral("%1 (%2%3 %4 %5)")
            .arg(pretty_deg_format(wpt->latitude, wpt->longitude, degformat, " ", true).c_str())
            .arg(utmz)
            .arg(utmzc)
            .arg(utme, 6, 'f', 0)
            .arg(utmn, 7, 'f', 0);
  if (wpt->altitude != unknown_alt) {
    *file_out << QStringLiteral(" alt:%1")
              .arg((int)((altunits == 'f') ? METERS_TO_FEET(wpt->altitude) : wpt->altitude));
  }
  *file_out << "<br>\n";
  if (wpt->description != wpt->shortname) {
    if (wpt->HasUrlLink()) {
      *file_out << "<a href=\"" << wpt->GetUrlLink().url_.c_str() << "\">"
                << wpt->description.toHtmlEscaped().c_str() << "</a>";
    } else {
      *file_out << wpt->description.toHtmlEscaped().c_str();
    }
    if (!wpt->gc_data->placer.empty()) {
      *file_out << " by " << wpt->gc_data->placer.c_str();
    }
  }
  *file_out << "</p>\n";
  *file_out << "        </td>\n";

  *file_out << "        <td style=\"text-align:right\">\n";
  if (wpt->gc_data->terr) {
    *file_out << QStringLiteral("          <p class=\"gpsbabelcacheinfo\">%1%2 / %3%4<br>\n")
              .arg((int)(wpt->gc_data->diff / 10))
              .arg((wpt->gc_data->diff%10) ? "&frac12;" : "")
              .arg((int)(wpt->gc_data->terr / 10))
              .arg((wpt->gc_data->terr%10) ? "&frac12;" : "");
    *file_out << wpt->gc_data->get_type().c_str() << " / "
              << wpt->gc_data->get_container().c_str() << "</p>\n";
  }
  *file_out << "        </td>\n";
  *file_out << "      </tr>\n";


  *file_out << "      <tr>\n";
  *file_out << "        <td colspan=\"2\">\n";
  if (!wpt->gc_data->desc_short.utf_string.empty()) {
    *file_out << "          <div><p class=\"gpsbabeldescshort\">"
              << strip_nastyhtml(wpt->gc_data->desc_short.utf_string).c_str() << "</div>\n";
  }
  if (!wpt->gc_data->desc_long.utf_string.empty()) {
    *file_out << "          <div><p class=\"gpsbabeldesclong\">"
              << strip_nastyhtml(wpt->gc_data->desc_long.utf_string).c_str() << "</div>\n";
  }
  if (!wpt->gc_data->hint.empty()) {
    gb::string hint;
    if (html_encrypt) {
      hint = rot13(wpt->gc_data->hint);
    } else {
      hint = wpt->gc_data->hint;
    }
    *file_out << "          <p class=\"gpsbabelhint\"><strong>Hint:</strong> "
              << hint.c_str() << "</p>\n";
  } else if (!wpt->notes.empty() && (wpt->description.empty() || wpt->notes != wpt->description)) {
    *file_out << "          <p class=\"gpsbabelnotes\">" << wpt->notes.c_str() << "</p>\n";
  }

  if (includelogs) {
    const auto* fs_gpx = reinterpret_cast<fs_xml*>(wpt->fs.FsChainFind(kFsGpx));
    if (fs_gpx && fs_gpx->tag) {
      XmlTag* root = fs_gpx->tag;
      XmlTag* curlog = root->xml_findfirst("groundspeak:log");
      while (curlog) {
        *file_out << "          <p class=\"gpsbabellog\">\n";

        XmlTag* logpart = curlog->xml_findfirst("groundspeak:type");
        if (logpart) {
          *file_out << "<span class=\"gpsbabellogtype\">"
                    << logpart->cdata.c_str() << "</span> by ";
        }

        logpart = curlog->xml_findfirst("groundspeak:finder");
        if (logpart) {
          *file_out << "<span class=\"gpsbabellogfinder\">"
                    << QString::fromStdString(logpart->cdata).toHtmlEscaped() << "</span> on ";
        }

        logpart = curlog->xml_findfirst("groundspeak:date");
        if (logpart) {
          gpsbabel::DateTime logtime = xml_parse_time(logpart->cdata).toUTC();
          *file_out << "<span class=\"gpsbabellogdate\">"
                    << logtime.toString("yyyy-MM-dd") << "</span><br>\n";
        }

        logpart = curlog->xml_findfirst("groundspeak:log_wpt");
        if (logpart) {
          double lat = 0.0;
          double lon = 0.0;
          sscanf(logpart->xml_attribute("lat").c_str(), "%lf", &lat);
          sscanf(logpart->xml_attribute("lon").c_str(), "%lf", &lon);
          *file_out << "<span class=\"gpsbabellogcoords\">"
                    << pretty_deg_format(lat, lon, degformat, " ", true).c_str() << "</span><br>\n";
        }

        logpart = curlog->xml_findfirst("groundspeak:text");
        if (logpart) {
          gb::string encstr = logpart->xml_attribute("encoded");
          bool encoded = encstr.empty() || (encstr.front() != 'F' && encstr.front() != 'f');

          gb::string s;
          if (html_encrypt && encoded) {
            s = rot13(logpart->cdata);
          } else {
            s = logpart->cdata;
          }

          *file_out << QString::fromStdString(s).toHtmlEscaped();
        }

        *file_out << "</p>\n";
        curlog = curlog->xml_findnext(root, "groundspeak:log");
      }
    }
  }
  *file_out << "        </td>\n";
  *file_out << "      </tr>\n";
  *file_out << "    </table>\n";
  *file_out << "  </div>\n";
}

void
HtmlFormat::html_index(const Waypoint* wpt) const
{
  *file_out << "    <a href=\"#" << create_id(waypoint_number) << "\">"
            << wpt->shortname.toHtmlEscaped().c_str() << " - " << wpt->description.toHtmlEscaped().c_str()
            << "</a><br>\n";
}

void
HtmlFormat::write()
{
  mkshort_handle->set_length(6);

  *file_out << "<!DOCTYPE html>\n";
  *file_out << "<html>\n";
  *file_out << "<head>\n";
  *file_out << "  <meta http-equiv=\"Content-Type\" content=\"text/html; charset=utf-8\">\n";

  // Don't write this line when running test suite.  Actually, we should
  // probably not write this line at all...
  if (!gpsbabel_testmode()) {
    *file_out << R"(  <meta name="Generator" content="GPSBabel )"
              << gpsbabel_version << "\">\n";
  }
  *file_out << "  <title>GPSBabel HTML Output</title>\n";
  if (opt_stylesheet) {
    *file_out << R"(  <link rel="stylesheet" type="text/css" href=")"
              << opt_stylesheet.get() << "\">\n";
  } else {
    *file_out << "  <style>\n";
    *file_out << "    p.gpsbabelwaypoint { font-size: 120%; font-weight: bold }\n";
    *file_out << "  </style>\n";
  }
  *file_out << "</head>\n";
  *file_out << "<body>\n";

  *file_out << "  <p class=\"index\">\n";

  auto html_index_lambda = [this](const Waypoint* waypointp)->void {
    waypoint_number++;
    html_index(waypointp);
  };

  waypoint_number = 0;
  waypt_disp_all(html_index_lambda);
  *file_out << "  </p>\n";

  auto html_disp_lambda = [this](const Waypoint* waypointp)->void {
    waypoint_number++;
    html_disp(waypointp);
  };
  waypoint_number = 0;
  waypt_disp_all(html_disp_lambda);

  *file_out << "</body>\n";
  *file_out << "</html>\n";

}

/*
    Output only format for Vcard format, VCF

    Copyright (C) 2005 Robert Lipe, robertlipe+source@gpsbabel.org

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

#include "vcf.h"

#include <QChar>                  // for QChar
#include <QIODevice>              // for QIODevice
#include <QString>                // for QString
#include <QStringLiteral>         // for qMakeStringPrivate, QStringLiteral
#include <QTextStream>            // for QTextStream
#include <Qt>                     // for CaseSensitivity

#include <cmath>                  // for fabs
#include <cstdlib>                // for abs

#include "defs.h"                 // for Waypoint, UrlLink, rot13, waypt_disp_all
#include "geocache.h"             // for Geocache
#include "src/core/textstream.h"  // for TextStream


void
VcfFormat::wr_init(const QString& fname)
{
  file_out = new gpsbabel::TextStream;
  file_out->open(fname, QIODevice::WriteOnly | QIODeviceBase::Text);
}

void
VcfFormat::wr_deinit()
{
  file_out->close();
  delete file_out;
  file_out = nullptr;
}

/*
 * Print a possibly empty input string, replacing newlines with escaped
 * newlines as we go.
 */
void
VcfFormat::vcf_print_utf(const Geocache::UtfString& s)
{
  if (s.utf_string.empty()) {
    return;
  }

  gb::string stripped_html = s.strip_html();

  gb::string result;
  for (size_t i = 0; i < stripped_html.size(); ++i) {
    if (stripped_html[i] == '\n') {
      result.append("\\n");
    } else if (stripped_html.compare(i, 3, "<p>") == 0 || stripped_html.compare(i, 3, "<P>") == 0) {
      result.append("\\n");
      i += 2;
    } else if (stripped_html[i] == ';') {
      result.append("\\;");
    } else if (stripped_html[i] == ',') {
      result.append("\\,");
    } else {
      result.push_back(stripped_html[i]);
    }
  }

  *file_out << result.c_str();
}

void
VcfFormat::vcf_print(std::string_view s)
{
  if (s.empty()) {
    return;
  }

  gb::string cleaned;
  for (char c : s) {
    if (c == '\n') {
      cleaned.append("\\n");
    } else if (c == ',') {
      cleaned.append("\\,");
    } else {
      cleaned.push_back(c);
    }
  }

  *file_out << cleaned.c_str();
}

void
VcfFormat::vcf_disp(const Waypoint* wpt)
{
  int lonint = abs(static_cast<int>(wpt->longitude));
  int latint = abs(static_cast<int>(wpt->latitude));

  *file_out << "BEGIN:VCARD\nVERSION:3.0\n";
  *file_out << "N:" << wpt->description.c_str() << ";" << wpt->shortname.c_str() << ";;;\n";
  *file_out << QStringLiteral("ADR:%1%2 %3 %4%5 %6\n")
            .arg(wpt->latitude < 0 ? 'S' : 'N').arg(abs(latint)).arg(60.0 * (fabs(wpt->latitude) - latint), 6, 'f', 3, QChar('0'))
            .arg(wpt->longitude < 0 ? 'W' : 'E').arg(abs(lonint)).arg(60.0 * (fabs(wpt->longitude) - lonint), 6, 'f', 3, QChar('0'));

  if (wpt->HasUrlLink()) {
    const UrlLink& link = wpt->GetUrlLink();
    *file_out << "URL:" << link.url_.c_str() << "\n";
  }

  *file_out << "NOTE:";
  vcf_print_utf(wpt->gc_data->desc_short);
  *file_out << "\\n";
  vcf_print_utf(wpt->gc_data->desc_long);
  *file_out << R"(\n\nHINT:\n)";
  if (vcf_encrypt) {
    vcf_print(rot13(wpt->gc_data->hint));
  } else {
    vcf_print(wpt->gc_data->hint);
  }

  *file_out << "\nEND:VCARD\n";
}

void VcfFormat::write()
{
  auto vcf_disp_lambda = [this](const Waypoint* waypointp)->void {
    vcf_disp(waypointp);
  };
  waypt_disp_all(vcf_disp_lambda);
}

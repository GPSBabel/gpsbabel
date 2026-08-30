/*
	Support for Columbus/Visiontac V900 csv format
        This format pads fields with NULL up to a fixed per field length.
        Because of that, and because xcsv does not allow a regex as a field delimiter,
        a special module is required.

	Copyright (C) 2009 Tal Benavidor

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

	TODO:
		- QUESTION: course = heading ??
                - HEIGHT: Altitude in meters (not corrected to WGS84...) ??
 */

/******************************************************************************
 FILE FORMAT INFO
=================

File has csv extension, and is somewhat csv like creature...
All lines end with \r\n
First line is a header line. It contains no nulls.
Following lines are record lines. They are comma separated, but fields always
have the exact same length (per field), and therefore, the commas are always
at the exact same position on the line. Fields are padded with nulls, in case
they have shorter value then the fixed field length.
Two modes are available: basic and advanced.

The following two examples show "*" where null appears.

------basic mode - start-------------------------
INDEX,TAG,DATE,TIME,LATITUDE N/S,LONGITUDE E/W,HEIGHT,SPEED,HEADING,VOX
1*****,T,090404,063401,31.765931N,035.206969E,821**,0***,0**,*********
2*****,T,090404,063402,31.765931N,035.206969E,821**,0***,0**,*********
3*****,T,090404,063403,31.765933N,035.206971E,821**,0***,0**,*********
4*****,T,090404,063404,31.765933N,035.206971E,822**,0***,0**,*********
5*****,T,090404,063407,31.765934N,035.206971E,824**,0***,0**,*********
------basic mode - end---------------------------


------advanced mode - start-------------------------
INDEX,TAG,DATE,TIME,LATITUDE N/S,LONGITUDE E/W,HEIGHT,SPEED,HEADING,FIX MODE,VALID,PDOP,HDOP,VDOP,VOX
1*****,T,090204,055722,31.768380N,035.209656E,149**,0***,0**,3D,SPS ,2.6**,2.4**,1.0**,*********
2*****,T,090204,055723,31.768380N,035.209656E,149**,0***,0**,3D,SPS ,2.5**,2.3**,0.9**,*********
3*****,T,090204,055724,31.768378N,035.209658E,149**,0***,0**,3D,SPS ,2.5**,2.3**,0.9**,*********
4*****,T,090204,055725,31.768378N,035.209658E,149**,0***,0**,3D,SPS ,2.5**,2.3**,0.9**,*********
5*****,T,090204,055728,31.768376N,035.209660E,150**,0***,0**,3D,SPS ,2.5**,2.3**,0.9**,*********
6*****,T,090204,055729,31.768376N,035.209660E,150**,0***,0**,3D,SPS ,4.0**,2.8**,2.9**,*********
7*****,T,090204,055730,31.768376N,035.209661E,150**,0***,0**,3D,SPS ,2.5**,2.3**,0.9**,*********
8*****,T,090204,055731,31.768376N,035.209661E,150**,0***,0**,3D,SPS ,2.5**,2.3**,0.9**,*********
9*****,T,090204,055737,31.768326N,035.209993E,150**,0***,0**,3D,SPS ,2.5**,2.3**,0.9**,*********
10****,T,090204,055738,31.768339N,035.209976E,153**,0***,0**,3D,SPS ,2.5**,2.3**,0.9**,*********
11****,T,090204,055739,31.768338N,035.209991E,155**,0***,0**,3D,SPS ,2.5**,2.3**,0.9**,*********
42****,C,090724,162320,31.763841N,035.205461E,788**,9***,344,3D,SPS ,1.2**,0.9**,0.8**,*********
121***,V,090724,162502,31.769619N,035.208964E,786**,16**,306,3D,SPS ,1.1**,0.8**,0.8**,VOX00003*
------advanced mode - end---------------------------

for a little more info, see structures:
	one_line_advanced_mode, one_line_basic_mode, one_line_common_start.
******************************************************************************/

#include "v900.h"

#include <cassert>         // for assert
#include <cctype>          // for isspace
#include <filesystem>
#include <memory>          // for unique_ptr, make_unique
#include <string>
#include <unordered_map>
#include <utility>         // for pair
#include <vector>

#include <QIODevice>       // for QIODevice
#include <QString>         // for QString in rd_init

#include "defs.h"
#include "parse.h"         // for parse_double
#include "src/core/gbtypes.h"
#include "src/core/logging.h"


void
V900Format::rd_init(const QString& fname)
{
  stream = new gpsbabel::TextStream;
  stream->open(fname, QIODevice::ReadOnly);

  utc_offset = opt_utc ? opt_utc.get_result() * SECONDS_PER_HOUR : 0;
  fileName = std::filesystem::path(fname.toStdString()).filename().string();
}

void
V900Format::rd_deinit()
{
  stream->close();
  delete stream;
  stream = nullptr;
}

std::vector<V900Format::field_id_t> V900Format::parse_header(const gb::string& line)
{
  static const std::unordered_map<std::string, field_id_t> field_idxs = {
    {"INDEX", field_id_t::index},
    {"TAG", field_id_t::tag},
    {"DATE", field_id_t::date},
    {"TIME", field_id_t::time},
    {"LATITUDEN/S", field_id_t::latitude}, /* Columbus V-1000 has no space before N/S, others do */
    {"LONGITUDEE/W", field_id_t::longitude}, /* Columbus V-1000 has no space before E/W, others do */
    {"HEIGHT", field_id_t::height},
    {"SPEED", field_id_t::speed},
    {"HEADING", field_id_t::heading},
    {"FIXMODE", field_id_t::fix}, /* dropped space between FIX and MODE */
    {"VALID", field_id_t::valid},
    {"PDOP", field_id_t::pdop},
    {"HDOP", field_id_t::hdop},
    {"VDOP", field_id_t::vdop},
    {"VOX", field_id_t::vox},
    {"PRES", field_id_t::pres}, /* Columbus V-1000, ignored */
    {"TEMP", field_id_t::temp}  /* Columbus V-1000 */
  };

  /* Because at least one field (VOX) can appear in different columns
   * we build a list to get the field type from the column index.
   */
  const std::vector<gb::string> header_parts = line.split(',');
  std::vector<field_id_t> ids;
  for (const auto& header_part : header_parts) {
    gb::string upper = header_part.toUpper();
    std::string column_header;
    for (char ch : upper) {
      if (!isspace(static_cast<unsigned char>(ch))) {
        column_header.push_back(ch);
      }
    }
    auto it = field_idxs.find(column_header);
    if (it != field_idxs.end()) {
      ids.push_back(it->second);
    } else {
      ids.push_back(field_id_t::unknown);
      Warning() << "Ignoring unrecognized field" << header_part;
    }
  }
  return ids;
}

V900Format::V900Map V900Format::parse_line(const std::vector<gb::string>& parts, const std::vector<field_id_t>& ids)
{
  /* Build a hash to get the field value from the field type */
  V900Map map;
  for (size_t idx = 0; idx < parts.size(); ++idx) {
    const field_id_t fldid = ids[idx];
    map[fldid] = parts[idx].trimmed();
  }
  return map;
}

bool V900Format::isDupe(const V900Map& a, const V900Map& b)
{
  // While the V900Maps from all the records should have identical keys, the initial
  // previous V900Map won't have any keys.
  if (a.size() != b.size()) {
    return false;
  }
  for (const auto& [key, val] : a) {
    auto it = b.find(key);
    assert(it != b.end());
    if ((key != field_id_t::index) && (key != field_id_t::tag)) {
      if (val != it->second) {
        return false;
      }
    }
  }
  return true;
}

void
V900Format::read()
{
  int lc = 0;

  /*
  Traditionally we supported two modes, with rather strict requirements about field order, field lengths,
  field padding and line endings.
  Basic mode:    INDEX,TAG,DATE,TIME,LATITUDE N/S,LONGITUDE E/W,HEIGHT,SPEED,HEADING,VOX
  Advanced mode: INDEX,TAG,DATE,TIME,LATITUDE N/S,LONGITUDE E/W,HEIGHT,SPEED,HEADING,FIX MODE,VALID,PDOP,HDOP,VDOP,VOX
  We are now somewhat more relaxed about things.  This allows us to support Columbus "P-1 Mark II", which
  is similar to Basic Mode but without VOX, without field padding, and with different length Lat/Lon fields.
  */

  QString qline;
  if (!stream->readLineInto(&qline)) {
    gbFatal("error reading header (first) line from input file\n");
  }
  ++lc;
  gb::string line = qline.toStdString();

  /* Build a list to get the field type from the column index. */
  const std::vector<field_id_t> ids = parse_header(line);

  auto* track = new route_head;
  track->rte_name = ("Columbus tracklog " + fileName).c_str();
  track->rte_desc = ("Columbus GPS tracklog data " + fileName).c_str();
  track_add_head(track);

  V900Map prev;
  while (stream->readLineInto(&qline)) {
    ++lc;
    line = qline.toStdString();
    // Remove null characters
    gb::string cleaned;
    cleaned.reserve(line.size());
    for (char c : line) {
      if (c != '\0') {
        cleaned.push_back(c);
      }
    }
    const std::vector<gb::string> parts = cleaned.split(',');

    if (parts.size() != ids.size()) {
      gbWarning("skipping malformed record at line %d.  The number of fields don't match the header.\n", lc);
      continue;
    }

    /* Build a hash to get field value from the field type */
    const V900Map map = parse_line(parts, ids);

    auto wpt = std::make_unique<Waypoint>();

    bool ok;
    std::string end;

    /* handle date/time fields.  base year is 2000, default time zone is UTC. */
    auto date_it = map.find(field_id_t::date);
    auto time_it = map.find(field_id_t::time);
    if (date_it == map.end() || time_it == map.end()) {
      gbWarning("skipping malformed record at line %d.  Missing date and or time.\n", lc);
      continue;
    }
    const gb::Date date = gb::Date::fromString("20" + date_it->second, "%Y%m%d");
    const gb::Time time = gb::Time::fromString(time_it->second, "%H%M%S");
    gb::DateTime dt; // invalid
    if (date.isValid() && time.isValid()) {
      dt = gb::DateTime(date, time);
      if (opt_utc) {
        dt = dt.addSecs(-utc_offset);
      }
    }
    if (dt.isValid()) {
      wpt->SetCreationTime(dt.toSecsSinceEpoch(), dt.time().msec());
    } else {
      gbWarning("skipping malformed record at line %d.  Failed to parse date and or time.\n", lc);
      continue;
    }

    auto get_map_val = [&map](field_id_t id) -> gb::string {
      auto it = map.find(id);
      return (it != map.end()) ? it->second : gb::string();
    };

    wpt->latitude = parse_double(get_map_val(field_id_t::latitude), "", &ok, &end);
    if (!ok || !((end == "N") || (end == "S"))) {
      gbWarning("skipping malformed record at line %d.  Failed to parse latitude.\n", lc);
      continue;
    }
    if (end == "S") {
      wpt->latitude = -wpt->latitude;
    }

    wpt->longitude = parse_double(get_map_val(field_id_t::longitude), "", &ok, &end);
    if (!ok || !((end == "E") || (end == "W"))) {
      gbWarning("skipping malformed record at line %d.  Failed to parse longitude.\n", lc);
      continue;
    }
    if (end == "W") {
      wpt->longitude = -wpt->longitude;
    }

    wpt->altitude = parse_double(get_map_val(field_id_t::height), "", &ok);
    if (!ok) {
      gbWarning("skipping malformed record at line %d.  Failed to parse height.\n", lc);
      continue;
    }

    wpt->set_speed(KPH_TO_MPS(parse_double(get_map_val(field_id_t::speed), "", &ok)));
    if (!ok) {
      gbWarning("skipping malformed record at line %d.  Failed to parse speed.\n", lc);
      continue;
    }

    wpt->set_course(parse_double(get_map_val(field_id_t::heading), "", &ok));
    if (!ok) {
      gbWarning("skipping malformed record at line %d.  Failed to parse heading.\n", lc);
      continue;
    }

    if (map.find(field_id_t::pdop) != map.end()) {
      wpt->pdop = parse_double(get_map_val(field_id_t::pdop), "", &ok);
      if (!ok) {
        gbWarning("skipping malformed record at line %d.  Failed to parse pdop.\n", lc);
        continue;
      }
    }

    if (map.find(field_id_t::hdop) != map.end()) {
      wpt->hdop = parse_double(get_map_val(field_id_t::hdop), "", &ok);
      if (!ok) {
        gbWarning("skipping malformed record at line %d.  Failed to parse hdop.\n", lc);
        continue;
      }
    }

    if (map.find(field_id_t::vdop) != map.end()) {
      wpt->vdop = parse_double(get_map_val(field_id_t::vdop), "", &ok);
      if (!ok) {
        gbWarning("skipping malformed record at line %d.  Failed to parse vdop.\n", lc);
        continue;
      }
    }

    /* handle fix mode (2d, 3d, etc.) */
    if (get_map_val(field_id_t::valid) == "DGPS") {
      wpt->fix = fix_dgps;
    } else if (get_map_val(field_id_t::fix) == "3D") {
      wpt->fix = fix_3d;
    } else if (get_map_val(field_id_t::fix) == "2D") {
      wpt->fix = fix_2d;
    } else {
      wpt->fix = fix_unknown;
    }

    /* Columbus V-1000 has temperature */
    if (map.find(field_id_t::temp) != map.end()) {
      wpt->set_temperature(parse_double(get_map_val(field_id_t::temp), "", &ok));
      if (!ok) {
        gbWarning("skipping malformed record at line %d.  Failed to parse temp.\n", lc);
        continue;
      }
    }

    /* The Columbus P-10 Pro Quick Start Guide describes some types.
     * T:Normal point
     * C:POI
     * D:Second type of POI
     * G:Wake-up point
     */
    const gb::string tag = get_map_val(field_id_t::tag);
    if (tag != "T") {
      // A 'G' tag appears to be a 'T' tag, but generated on the trailing
      // edge of a DGPS fix as it decays to an SPS fix.  See 1/13/13 email
      // thread on gpsbabel-misc with Jamie Robertson.
      if ((tag == "C") ||
          (tag == "G") ||
          (tag == "V")) {
        auto wpt2 = std::make_unique<Waypoint>(*wpt);
        if (tag == "V") {	// waypoint with voice recording?
          gb::string vox = get_map_val(field_id_t::vox);
          if (!vox.empty()) {
            vox.append(".WAV");
            wpt2->shortname = vox.c_str();
            wpt2->description = vox.c_str();
            waypt_add_url(wpt2.get(), vox.c_str(), vox.c_str());
          }
        }
        waypt_add(wpt2.release());
      } else {
        if (!tag.empty()) {
          Warning() << " unrecognized tag \"" << tag
		  << "\" at line " << lc
		  << ". Skipping waypoint generation.";
        } else {
          Warning() << "missing or empty tag at line" << lc
		  << ". Skipping waypoint generation.";
        }
      }
    }

    // Some lines may be duplicates except for a different index and tag.
    // For example on the Columbus "P-1 Mark II" tag 'T' (normal point) lines may be duplicated
    // as a tag 'C' (POI) line.
    if (!isDupe(map, prev)) {
      track_add_wpt(track, wpt.release());
    }
    prev = map;
  }
}

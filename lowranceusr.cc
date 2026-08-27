/*
  Access to Lowrance USR files.

  Initial contribution to gpsbabel by Jason Rust (jrust at rustyparts.com)

  Copyright (C) 2005 - 2018 Robert Lipe, robertlipe+source@gpsbabel.org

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

  HISTORY:

  6/21/05 - Ling Nero (rnlnero@yahoo.com)
    - Added Routes, Icons, & Tracks support
    - Fixed waypoint date/time stamp conversion
  02/09/08 - oliskoli
    - gbfile API
    - check for buffer overflows when reading names or comments
  02/25/2008 - Alan Porter (alan@kr4jb.net)
    - Added new icons for Lowrance iFinder Expedition C
    - Categorized geocaching waypoints using different icons
  01/06/2012 - Kris Beevers (beevek at gmail.com)
    - First pass read-write support for USR 4 in lowranceusr4.cc
  10/02/2018 - BJ Kowalski (bj dot kowalski at gmail.com)
    - Added support to lowranceusr4.cc for USR 4 route version 2
      format data.
    - Combined processing of USR 2/3/4/5/6 formats into a single
      file. The previous implementation did not support conversion
      between USR 2/3 and 4/5/6 or between 4/5/6 and 2/3 because of
      the separation in processing between lowranceusr.cc and
      lowranceusr4.cc.

  USR Background Information

  Collected from various WEB sources and Lowrance HOOK2 User Manual.

    Lowrance Support Site - https://www.lowrance.com/help-and-support/
    Hook2 Series Operator Manual (English) - //software.lowrance.com/Documents/Hook2-Series_OM_EN_988-11760-001_w.pdf
    Lowrance Endura FAQs II - http://support.lowrance.com/system/selfservice.controller?CONFIGURATION=1001&PARTITION_ID=1&secureFlag=false&TIMEZONE_OFFSET=&CMD=VIEW_ARTICLE&ARTICLE_ID=2028
    BBCBoards.Net : Lowrance Sonar/GPS Topic : Waypoints; USR Versions Thread : http://www.bbcboards.net/showthread.php?t=855028
    Python USR4 (Version 4) to GPX Converter - http://lowranceusrv4togpxconverter.blogspot.com/2011/12/about-this-blog.html

      User Data File version 6 - USRv6
       Latest format.
       Supports trail characteristics speed and temperature.

      User Data File version 5 - USRv5
        Lowrance introduced universally unique identifiers (UUIDs) in this version.

      User Data File version 4 - USRv4
        Seems to be the best option for transferring data from older Lowrance units.
        Many of the counts (Number of Waypoints, Number of Routes, etc) were expanded from
        16-bit integer values (maximum value of 65,535) to 32-bit (maxumum value 2,147,483,647)
        USRv4 and above support a maximum of 20,000 trail-points (actually 24K and change).
        USRv4 and above and GPX support trails with trail-segments.

      User Data File version 3 - USRv3
        Legacy file format.
        Added depth information to Route waypoints.
        Supports trails with a maximum of 10,000 trail-points.
        Last version that supports Event Marker ICONs.

      User Data File version 2 - USRv2
        Legacy file format.
        This is the default output USR version used by GPSBabel.
        This format contains ony basic information on waypoints, routes, and trails.

      GPX (GPS Exchange)
        Common format supported by many vendors and programs.  Lowrance only provides
        minimal support for GPX export with their HOOK2 series.  Waypoints include
        longitude, latitude, timestamp, name and symbol information.  Routes include
        name and for route points longitude, latitude, timestamp, name, and symbol.
        Tracks include name and for track points longitude, latitude, and timestamp.

*/

#include "lowranceusr.h"

#include <algorithm>
#include <cinttypes>            // for PRId64
#include <cmath>                // for round, atan, exp, log, tan, isnan, abs
#include <cstdio>               // for SEEK_CUR, snprintf
#include <cstdint>              // for int64_t, uint8_t, uint16_t, uint32_t
#include <cstdlib>              // for abs
#include <numbers>              // for pi
#include <string>               // for string
#include <string_view>          // for string_view
#include <utility>              // for as_const
#include <vector>               // for vector

#include <QString>              // for Format interface and shims
#include <QTimeZone>            // for QTimeZone

#include "defs.h"
#include "formspec.h"           // for FsChainFind, FsChainAdd, kFsLowranceusr4, FormatSpecificData
#include "gbfile.h"             // for gbfgetint32, gbfputint32, gbfputint16, gbfgetc, gbfgetint16, gbfwrite, gbfputc, gbfeof, gbfgetflt, gbfclose, gbfgetdbl, gbfopen_le, gbfputdbl, gbfputs, gbfile, gbfputflt, gbfread, gbfseek
#include "geocache.h"           // for Geocache, Geocache::status_t
#include "src/core/datetime.h"  // for DateTime
#include "src/core/gbtypes.h"   // for gb::string, gb::Date, gb::Time
#include "src/core/logging.h"   // for Warning


/* from waypt.c, we need to iterate over waypoints when extracting routes */
extern WaypointList* global_waypoint_list;

/* below couple of functions mostly borrowed from raymarine.c */

/* make waypoint shortnames unique */
bool
LowranceusrFormat::same_points(const Waypoint* A, const Waypoint* B)
{
  return ( /* !!! We are case-sensitive !!! */
           (A->shortname == B->shortname) &&
           (A->latitude == B->latitude) &&
           (A->longitude == B->longitude));
}

void
LowranceusrFormat::register_waypt(const Waypoint* wpt)
{
  for (const Waypoint* cmp : std::as_const(*waypt_table)) {
    if (same_points(wpt, cmp)) {
      return;
    }
  }

  if (global_opts.debug_level >= 2) {
    gbDebug("adding waypt %s (%s) to table at index %zu\n",
           gbLogCStr(wpt->shortname), gbLogCStr(wpt->description), waypt_table->size());
  }

  waypt_table->push_back(wpt);
}

/* end borrowed from raymarine.c */

const Waypoint*
LowranceusrFormat::lowranceusr4_find_waypt(uint uid_unit, int uid_seq_low, int uid_seq_high)
{
  // Iterate with waypt_disp_all?
  for (const Waypoint* waypointp : std::as_const(*global_waypoint_list)) {
    const auto* fs = reinterpret_cast<lowranceusr4_fsdata*>(waypointp->fs.FsChainFind(kFsLowranceusr4));

    if (fs && fs->uid_unit == uid_unit &&
        fs->uid_seq_low == uid_seq_low &&
        fs->uid_seq_high == uid_seq_high) {
      return waypointp;
    }
  }

  if (global_opts.debug_level >= 1) {
    gbDebug("lowranceusr4_find_waypt: warning, failed finding waypoint with ids %u %d %d\n",
           uid_unit, uid_seq_low, uid_seq_high);
  }
  return nullptr;
}

const Waypoint*
LowranceusrFormat::lowranceusr4_find_global_waypt(uint id1, uint id2, uint id3, uint id4)
{
  // Iterate with waypt_disp_all?
  for (const Waypoint* waypointp : std::as_const(*global_waypoint_list)) {
    const auto* fs = reinterpret_cast<lowranceusr4_fsdata*>(waypointp->fs.FsChainFind(kFsLowranceusr4));

    if (fs && fs->UUID1 == id1 &&
        fs->UUID2 == id2 &&
        fs->UUID3 == id3 &&
        fs->UUID4 == id4) {
      return waypointp;
    }
  }

  if (global_opts.debug_level >= 1) {
    gbDebug("lowranceusr4_find_global_waypt: warning, failed finding waypoint with ids %08x %08x %08x %08x\n",
           id1, id2, id3, id4);
  }
  return nullptr;
}

static gb::string
utf16le_bytes_to_utf8(const char* data, size_t byte_len)
{
  gb::string out;
  size_t num_chars = byte_len / 2;
  const auto* u16 = reinterpret_cast<const uint8_t*>(data);
  for (size_t i = 0; i < num_chars; ++i) {
    uint16_t cp = u16[2 * i] | (u16[2 * i + 1] << 8);
    if (cp == 0) {
      break;
    }
    if (cp < 0x80) {
      out.push_back(static_cast<char>(cp));
    } else if (cp < 0x800) {
      out.push_back(static_cast<char>(0xC0 | (cp >> 6)));
      out.push_back(static_cast<char>(0x80 | (cp & 0x3F)));
    } else if (cp >= 0xD800 && cp <= 0xDBFF && i + 1 < num_chars) {
      uint16_t cp2 = u16[2 * (i + 1)] | (u16[2 * (i + 1) + 1] << 8);
      if (cp2 >= 0xDC00 && cp2 <= 0xDFFF) {
        uint32_t full_cp = 0x10000 + (((cp & 0x3FF) << 10) | (cp2 & 0x3FF));
        out.push_back(static_cast<char>(0xF0 | (full_cp >> 18)));
        out.push_back(static_cast<char>(0x80 | ((full_cp >> 12) & 0x3F)));
        out.push_back(static_cast<char>(0x80 | ((full_cp >> 6) & 0x3F)));
        out.push_back(static_cast<char>(0x80 | (full_cp & 0x3F)));
        ++i;
      }
    } else {
      out.push_back(static_cast<char>(0xE0 | (cp >> 12)));
      out.push_back(static_cast<char>(0x80 | ((cp >> 6) & 0x3F)));
      out.push_back(static_cast<char>(0x80 | (cp & 0x3F)));
    }
  }
  return out;
}

static std::vector<uint8_t>
utf8_to_utf16le_bytes(std::string_view s)
{
  std::vector<uint8_t> out;
  size_t i = 0;
  while (i < s.size()) {
    auto c = static_cast<unsigned char>(s[i]);
    uint32_t cp = 0;
    if (c < 0x80) {
      cp = c;
      i += 1;
    } else if ((c & 0xE0) == 0xC0 && i + 1 < s.size()) {
      cp = ((c & 0x1F) << 6) | (static_cast<unsigned char>(s[i + 1]) & 0x3F);
      i += 2;
    } else if ((c & 0xF0) == 0xE0 && i + 2 < s.size()) {
      cp = ((c & 0x0F) << 12) | ((static_cast<unsigned char>(s[i + 1]) & 0x3F) << 6) | (static_cast<unsigned char>(s[i + 2]) & 0x3F);
      i += 3;
    } else if ((c & 0xF8) == 0xF0 && i + 3 < s.size()) {
      cp = ((c & 0x07) << 18) | ((static_cast<unsigned char>(s[i + 1]) & 0x3F) << 12) | ((static_cast<unsigned char>(s[i + 2]) & 0x3F) << 6) | (static_cast<unsigned char>(s[i + 3]) & 0x3F);
      i += 4;
    } else {
      cp = c;
      i += 1;
    }
    if (cp < 0x10000) {
      out.push_back(static_cast<uint8_t>(cp & 0xFF));
      out.push_back(static_cast<uint8_t>((cp >> 8) & 0xFF));
    } else {
      cp -= 0x10000;
      uint16_t high = 0xD800 + ((cp >> 10) & 0x3FF);
      uint16_t low = 0xDC00 + (cp & 0x3FF);
      out.push_back(static_cast<uint8_t>(high & 0xFF));
      out.push_back(static_cast<uint8_t>((high >> 8) & 0xFF));
      out.push_back(static_cast<uint8_t>(low & 0xFF));
      out.push_back(static_cast<uint8_t>((low >> 8) & 0xFF));
    }
  }
  return out;
}

//  Starting with USR 4, adopted a UTF-16 character string format
gb::string
LowranceusrFormat::lowranceusr4_readstr(gbfile* file, int bytes_per_char) const
{
  gb::string retval;

  const int len = gbfgetint32(file); /* bytes */
  if (len <= 0) {
    return retval;
  }
  std::vector<char> buf(len);
  int bytesread = gbfread(buf.data(), 1, len, file);
  if (bytes_per_char == 1) {
    for (int i = 0; i < bytesread; ++i) {
      if (buf[i] == 0x01) {
        buf[i] = '*'; // IWay 350C puts 0x01 for the accented o in the street name of the Montreal Holiday Inn.
      }
    }
    retval = gb::string(buf.data(), bytesread);
  } else {
    retval = utf16le_bytes_to_utf8(buf.data(), bytesread);
  }
  if (len > bytesread) {
    (void) gbfseek(file, (len - bytesread), SEEK_CUR);
  }

  return retval;
}

//  Starting with USR 4, adopted a UTF-16 character string format
void
LowranceusrFormat::lowranceusr4_writestr(std::string_view buf, gbfile* file, int bytes_per_char) const
{
  if (bytes_per_char == 1) {
    std::string_view sv = buf.substr(0, MAXUSRSTRINGSIZE);
    int len = static_cast<int>(sv.size());
    gbfputint32(len, file_out);
    gbfwrite(sv.data(), 1, len, file);
  } else {
    std::vector<uint8_t> u16 = utf8_to_utf16le_bytes(buf);
    int len = static_cast<int>(u16.size());
    gbfputint32(len, file_out);
    gbfwrite(u16.data(), 1, len, file);
  }
}

gpsbabel::DateTime
LowranceusrFormat::lowranceusr4_get_timestamp(unsigned int jd_number, unsigned int msecs)
{
  gb::Date date = gb::Date::fromJulianDay(jd_number);
  unsigned int secs = msecs / 1000;
  unsigned int ms = msecs % 1000;
  unsigned int s = secs % 60;
  unsigned int mins = (secs / 60) % 60;
  unsigned int h = (secs / 3600);
  QDateTime qdt(QDate(date.year(), date.month(), date.day()), QTime(h, mins, s, ms), QTimeZone::UTC);
  return gpsbabel::DateTime(qdt);
}

LowranceusrFormat::Lowranceusr4Timestamp
LowranceusrFormat::lowranceusr4_jd_from_timestamp(const gpsbabel::DateTime& dt)
{
  gpsbabel::DateTime jdt = dt.toUTC();
  gb::Date date(jdt.date().year(), jdt.date().month(), jdt.date().day());
  unsigned int jd_number = static_cast<unsigned int>(date.toJulianDay());
  QTime jd_time = jdt.time();
  unsigned int msecs = (((((jd_time.hour() * 60) + jd_time.minute()) * 60) + jd_time.second()) * 1000) + jd_time.msec();
  return Lowranceusr4Timestamp(jd_number, msecs);
}

gb::string
LowranceusrFormat::lowranceusr_find_desc_from_icon_number(const int icon)
{
  return lowranceusr_common_find_desc_from_icon_number(icon, lowranceusr_icon_value_table);
}

int
LowranceusrFormat::lowranceusr_find_icon_number_from_desc(std::string_view desc)
{
  return lowranceusr_common_find_icon_number_from_desc(desc, lowranceusr_icon_value_table, DEF_ICON);
}

gb::string
LowranceusrFormat::lowranceusr4_find_desc_from_icon_number(const int icon)
{
  return lowranceusr_common_find_desc_from_icon_number(icon, lowranceusr4_icon_value_table);
}

int
LowranceusrFormat::lowranceusr4_find_icon_number_from_desc(std::string_view desc)
{
  return lowranceusr_common_find_icon_number_from_desc(desc, lowranceusr4_icon_value_table, DEF_USR4_ICON);
}

const char*
LowranceusrFormat::lowranceusr4_find_color_from_icon_number_plus_color_index(const int icon, const int index)
{
  for (const lowranceusr4_icon_mapping_t* i = lowranceusr4_icon_value_table; i->icon; i++) {
    if (icon == i->value) {
      return i->color[index];
    }
  }

  return nullptr;
}

int
LowranceusrFormat::lowranceusr4_find_index_from_icon_desc_and_color_desc(std::string_view icon, std::string_view color)
{
  if (icon.empty()) {
    return DEF_USR4_COLOR;
  }

  /*
   * If we were given a numeric icon number as a description
   * (i.e. 8255), just return DEF_USR4_COLOR.
   */
  try {
    size_t pos = 0;
    int n = std::stoi(std::string(icon), &pos);
    if (pos == icon.size() && n != 0) {
      return DEF_USR4_COLOR;
    }
  } catch (...) {}

  for (const lowranceusr4_icon_mapping_t* i = lowranceusr4_icon_value_table; i->icon; i++) {
    if (gb::case_ignore_equal(icon, i->icon)) {
      // Found ICON, now look for color
      for (int index = 0; index < 7; index++) {
        if (i->color[index] && gb::case_ignore_equal(color, i->color[index])) {
          return index;
        }
      }
    }
  }

  return DEF_USR4_COLOR;
}

void
LowranceusrFormat::rd_init(const QString& fname)
{
  file_in = gbfopen_le(fname, "rb");
}

void
LowranceusrFormat::rd_deinit()
{
  gbfclose(file_in);
}

void
LowranceusrFormat::wr_init(const QString& fname)
{
  file_out = gbfopen_le(fname, "wb");
  mkshort_handle = new MakeShort;
  waypt_out_count = 0;
  writing_version = opt_wversion.get_result();
  if ((writing_version < 2) || (writing_version > 4)) {
    gbFatal("wversion value %s is not supported !!\n", gbLogCStr(opt_wversion));
  }
  waypt_table = new std::vector<const Waypoint*>;
}

void
LowranceusrFormat::wr_deinit()
{
  gbfclose(file_out);
  delete mkshort_handle;
  mkshort_handle = nullptr;
  delete waypt_table;
  waypt_table = nullptr;
}

/**
 * Latitude and longitude for USR coords are in the lowrance mercator meter
 * format in WGS84.  The below code converts them to degrees.
 */
double
LowranceusrFormat::lon_mm_to_deg(double x)
{
  return x / (DEGREESTORADIANS * SEMIMINOR);
}

double
LowranceusrFormat::lat_mm_to_deg(double x)
{
  return (2.0 * atan(exp(x / SEMIMINOR)) - std::numbers::pi / 2.0) / DEGREESTORADIANS;
}

long
LowranceusrFormat::lon_deg_to_mm(double x)
{
  return round(x * SEMIMINOR * DEGREESTORADIANS);
}

long
LowranceusrFormat::lat_deg_to_mm(double x)
{
  return round(SEMIMINOR * log(tan((x * DEGREESTORADIANS + std::numbers::pi / 2.0) / 2.0)));
}

void
LowranceusrFormat::lowranceusr_parse_waypt(Waypoint* wpt_tmp, int object_num_present)
{
  /* Object num */
  if (object_num_present) {
    short object_num = gbfgetint16(file_in);
    if (global_opts.debug_level == 99) {
      gbDebug("parse_waypt: %5d", object_num);
    }
  }

  wpt_tmp->latitude = lat_mm_to_deg(gbfgetint32(file_in));
  wpt_tmp->longitude = lon_mm_to_deg(gbfgetint32(file_in));
  /*
   * From available data, looks like stream version = 0 used float to store for altitude in feet
   * and version 1 used int32.  If that is found to not be the case may need to add flag for input.
   * Only have a small sample size.
   */
  if (rstream_version == 0) {
    float read_alt = gbfgetflt(file_in);
    if (std::isnan(read_alt)) {
      wpt_tmp->altitude = unknown_alt;
    } else if (METERS_TO_FEET(wpt_tmp->altitude) <= -10000) {
      wpt_tmp->altitude = unknown_alt;
    } else {
      wpt_tmp->altitude = FEET_TO_METERS(read_alt);
    }
  } else {
    wpt_tmp->altitude = FEET_TO_METERS(gbfgetint32(file_in));
    if (METERS_TO_FEET(wpt_tmp->altitude) <= -10000) {
      wpt_tmp->altitude = unknown_alt;
    }
  }

  /* Waypoint name; input is 1 byte per char */
  gb::string name = lowranceusr4_readstr(file_in, 1);
  if (!name.empty()) {
    wpt_tmp->shortname = name.c_str();
  }

  if (global_opts.debug_level > 1) {
    if (global_opts.debug_level == 99) {
      if (wpt_tmp->shortname.length() > 16) {
        gbDebug(" %.13s...", gbLogCStr(wpt_tmp->shortname));
      } else {
        gbDebug(" %16.16s", gbLogCStr(wpt_tmp->shortname));
      }
      gbDebug(" %+15.10f %+15.10f", wpt_tmp->latitude, wpt_tmp->longitude);
      if (wpt_tmp->altitude == unknown_alt) {
        gbDebug(" %13s", "UNKNOWN ALT");
      } else {
        gbDebug(" %5d %7.1f", (int)METERS_TO_FEET(wpt_tmp->altitude), wpt_tmp->altitude);
      }
    } else {
      gbDebug("parse_waypt: Waypt name = '%s' Lat = %+f Lon = %+f alt = ",
             gbLogCStr(wpt_tmp->shortname), wpt_tmp->latitude, wpt_tmp->longitude);
      if (wpt_tmp->altitude == unknown_alt) {
        gbDebug("UNKNOWN ALT\n");
      } else {
        gbDebug("%d (%f)\n", (int)METERS_TO_FEET(wpt_tmp->altitude), wpt_tmp->altitude);
      }
    }
  }

  /* Description; input is 1 byte per char */
  gb::string description = lowranceusr4_readstr(file_in, 1);
  if (!description.empty()) {
    wpt_tmp->description = description.c_str();
  }

  /* Input is the number of seconds since Jan. 1, 2000 */
  int64_t waypt_time = gbfgetint32(file_in);
  if (waypt_time) {
    /* Waypoint needs the number of seconds since UNIX Epoch (Jan 1, 1970) */
    wpt_tmp->SetCreationTime(waypt_time += base_time_secs);
  }

  if (global_opts.debug_level > 2) {
    if (global_opts.debug_level == 99) {
      gbDebug(" '%s'", gbLogCStr(wpt_tmp->GetCreationTime().toString(u"yyyy/MM/dd hh:mm:ss")));
    } else {
      gbDebug("parse_waypt: creation time '%s', waypt_time %" PRId64 "\n",
             gbLogCStr(wpt_tmp->GetCreationTime().toString(u"yyyy/MM/dd hh:mm:ss")), waypt_time);
    }
  }

  /* Symbol ID */
  int icon_number = gbfgetint32(file_in);
  if (icon_number == 0) {
    // Assume have extra field generated by HOOK2 in USR 2 & 3 formats, read again
    icon_number = gbfgetint32(file_in);
  }
  if (global_opts.debug_level == 99) {
    gbDebug(" %08x (%d)", icon_number, icon_number);
  }
  wpt_tmp->icon_descr = lowranceusr_find_desc_from_icon_number(icon_number).c_str();

  /* Waypoint Type (USER, TEMPORARY, POINT_OF_INTEREST) */
  short waypt_type = gbfgetint16(file_in);
  if (global_opts.debug_level > 2) {
    if (global_opts.debug_level == 99) {
      gbDebug(" %04x (%d)", (int)waypt_type, (int)waypt_type);
    } else {
      gbDebug("parse_waypt: waypt_type = %d\n",waypt_type);
    }
  }

  // Version 3 has a depth field here.
  if (reading_version == 3) {
    float depth_feet = gbfgetflt(file_in);
    if (std::abs(depth_feet - 99999.0)  > .1) {
      wpt_tmp->set_depth(FEET_TO_METERS(depth_feet));
      if (global_opts.debug_level == 99) {
        gbDebug("   %10.1f", depth_feet);
      }
    } else {
      if (global_opts.debug_level == 99) {
        gbDebug("      UNKNOWN");
      }
    }
  }

  if (global_opts.debug_level == 99) {
    gbDebug("\n");
  }
}

void
LowranceusrFormat::lowranceusr4_parse_waypt(Waypoint* wpt_tmp)
{
  auto* fsdata = new lowranceusr4_fsdata;
  wpt_tmp->fs.FsChainAdd(fsdata);

  if (reading_version > 4) {
    /* USR 5 and 6 have four additional data values at the start of each Waypoint */
    /* These values are used to identify global way points that define routes */
    fsdata->UUID1 = gbfgetint32(file_in);
    fsdata->UUID2 = gbfgetint32(file_in);
    fsdata->UUID3 = gbfgetint32(file_in);
    fsdata->UUID4 = gbfgetint32(file_in);
  }

  /* UID unit number */
  fsdata->uid_unit = gbfgetint32(file_in);

  /* 64-bit UID sequence number */
  fsdata->uid_seq_low = gbfgetint32(file_in);
  fsdata->uid_seq_high = gbfgetint32(file_in);

  /* Waypt stream version number */
  int waypoint_version = gbfgetint16(file_in);

  /* Waypoint name; input is 2 bytes per char, we convert to 1 */
  gb::string name = lowranceusr4_readstr(file_in, 2);
  if (!name.empty()) {
    wpt_tmp->shortname = name.c_str();
  }

  if (reading_version > 4) {
    /* USR 5 and 6 have a second Unit Number captured in Waypoints */
    fsdata->uid_unit2 = gbfgetint32(file_in);
  }

  /* Long/Lat */
  wpt_tmp->longitude = lon_mm_to_deg(gbfgetint32(file_in));
  wpt_tmp->latitude = lat_mm_to_deg(gbfgetint32(file_in));

  /* Flags, discard for now */
  fsdata->flags = gbfgetint32(file_in);

  /* Icon ID */
  fsdata->icon_num = gbfgetint16(file_in);
  wpt_tmp->icon_descr = lowranceusr4_find_desc_from_icon_number(fsdata->icon_num).c_str();

  /* Color ID */
  fsdata->color = gbfgetint16(file_in);
  fsdata->color_desc = lowranceusr4_find_color_from_icon_number_plus_color_index(fsdata->icon_num, fsdata->color);

  /* Waypoint descr; input is 2 bytes per char, we convert to 1 */
  gb::string desc = lowranceusr4_readstr(file_in, 2);
  if (!desc.empty()) {
    wpt_tmp->description = desc.c_str();
  }

  /* Alarm radius; XXX: I'm not sure what the units are here,
     assuming meters but may be feet? */
  wpt_tmp->set_proximity(gbfgetflt(file_in));

  /* Creation date/time */
  /* The date is a Julian day number, and the time is a unix timestamp. */
  uint create_date = gbfgetint32(file_in);
  uint create_time = gbfgetint32(file_in);

  // Julian date 2440487 is 1/1/1970.  If that's the date we're working
  // with, as a practical matter, we have no date, so don't even compute
  // or set it.
  if (create_date > 2440587) {
    wpt_tmp->SetCreationTime(lowranceusr4_get_timestamp(create_date, create_time));
  }

  /* Unused byte */
  char unused_byte = gbfgetc(file_in);

  /* Depth in feet */
  fsdata->depth = gbfgetflt(file_in);

  /* Loran data, discard for now */
  int loran_GRI = gbfgetint32(file_in);
  int loran_Tda = gbfgetint32(file_in);
  int loran_Tdb = gbfgetint32(file_in);

  if (global_opts.debug_level > 1) {
    if (global_opts.debug_level == 99) {
      gbDebug("parse_waypoints: ");
      if (reading_version > 4) {
        gbDebug("%08x %08x %08x %08x ",
               fsdata->UUID1, fsdata->UUID2, fsdata->UUID3, fsdata->UUID4);
      }
      gbDebug(" %10u %8d %8d %8d %6zu",
             fsdata->uid_unit, fsdata->uid_seq_low, fsdata->uid_seq_high,
             waypoint_version, name.length());
      if (name.length() > 16) {
        gbDebug(" %13.13s...", name.c_str());
      } else {
        gbDebug(" %16.16s", name.c_str());
      }
      if (reading_version > 4) {
        gbDebug("  %10u ", fsdata->uid_unit2);
      }
      gbDebug(" %+15.10f %+15.10f", wpt_tmp->longitude, wpt_tmp->latitude);
      gbDebug(" %08x %4d %4d %7s", fsdata->flags, fsdata->icon_num, fsdata->color,
             (fsdata->color_desc == nullptr ? "unk" : fsdata->color_desc));
      if (desc.length() > 16) {
        gbDebug(" %6zu %.13s...", desc.length(), desc.c_str());
      } else {
        gbDebug(" %6zu %16s", desc.length(), desc.c_str());
      }
      gbDebug(" '%s'", gbLogCStr(wpt_tmp->GetCreationTime().toString(u"yyyy/MM/dd hh:mm:ss")));
      gbDebug(" %08x %8.3f %08x %08x %08x\n",
             unused_byte, fsdata->depth, loran_GRI, loran_Tda, loran_Tdb);
    } else {
      gbDebug("parse_waypoints: version = %d, name = %s, uid_unit = %u, "
             "uid_seq_low = %d, uid_seq_high = %d, lat = %+.10f, lon = %+.10f, depth = %f\n",
             waypoint_version, gbLogCStr(wpt_tmp->shortname), fsdata->uid_unit,
             fsdata->uid_seq_low, fsdata->uid_seq_high,
             wpt_tmp->longitude, wpt_tmp->latitude, fsdata->depth);
    }
  }
}

void
LowranceusrFormat::lowranceusr_parse_waypts()
{
  int NumWaypoints;

  if (reading_version < 4) {
    /* USR versions 2 & 3 have a 16 bit count */
    NumWaypoints = gbfgetint16(file_in);
  } else {
    /* Starting with USR version 4 have 32 bit count */
    NumWaypoints = gbfgetint32(file_in);
  }

  if (global_opts.debug_level >= 1) {
    gbDebug("parse_waypts: Num Waypoints = %d\n", NumWaypoints);
  }

  if (global_opts.debug_level == 99) {
    if (reading_version > 3) {
      gbDebug("parse_waypts: ");
      if (reading_version > 4) {
        gbDebug("Universal ID                        ");
      }
      gbDebug("              Sequence Number  Stream  Waypoint\n");

      gbDebug("parse_waypoints: ");
      if (reading_version > 4) {
        gbDebug("    ID1      ID2      ID3      ID4  ");
      }
      gbDebug("Unit Number     Low      High  Version Length Name            ");
      if (reading_version > 4) {
        gbDebug(" Unit Number2");
      }
      gbDebug(" Latitude        Longitude       Flags    ICON Color        Length Description     ");
      gbDebug(" Date       Time  Unknown  Depth    LoranGRI LoranTda LoranTdb\n");

      gbDebug("parse_waypoints: ");
      if (reading_version > 4) {
        gbDebug("-------- -------- -------- -------- ");
      }
      gbDebug("----------- -------- -------- -------- ------ ----------------");
      if (reading_version > 4) {
        gbDebug(" ------------");
      }
      gbDebug(" --------------- --------------- -------- ---- ------------ ------ ----------------");
      gbDebug(" ---------- ----- -------- -------- -------- -------- --------\n");
    } else {
      gbDebug("parse_waypts: Number Name            Longitude       Latitude       Altitude       Time            ");
      gbDebug(" ICON ID (dec)    Flag (dec)");
      if (reading_version == 3) {
        gbDebug(" Depth (ft)");
      }
      gbDebug("\n");
      gbDebug("parse_waypts: ------ --------------- --------------- -------------- -------------- ----------------");
      gbDebug(" ---------------- ----------");
      if (reading_version == 3) {
        gbDebug(" ----------");
      }
      gbDebug("\n");
    }
  }

  for (int i = 0; i < NumWaypoints && !gbfeof(file_in); i++) {
    auto* wpt_tmp = new Waypoint;

    switch (reading_version) {
    case 2:
    case 3:
      lowranceusr_parse_waypt(wpt_tmp, 1);  /* Indicate object number present */
      break;
    case 4:
    case 5:
    case 6:
      lowranceusr4_parse_waypt(wpt_tmp);
      break;
    default:
      Warning() << "Unknown internal version " << reading_version;
    }
    waypt_add(wpt_tmp);
  }
}

void
LowranceusrFormat::lowranceusr_parse_route()
{
  /* route name */
  gb::string name = lowranceusr4_readstr(file_in, 1);
  if (!name.empty()) {
    rte_head->rte_name = name.c_str();
  }

  /* num Legs */
  short num_legs = gbfgetint16(file_in);

  if (global_opts.debug_level > 1) {
    gbDebug("parse_route: Route '%s', Num Legs = %d", name.c_str(), num_legs);
  }

  /* route reversed */
  char reversed = gbfgetc(file_in);
  if (global_opts.debug_level > 1) {
    gbDebug(", reversed '%x' - %s\n", reversed, (reversed ? "Yes" : "No"));
  }

  if (global_opts.debug_level == 99) {
    gbDebug("parse_route:  Name            Longitude        Latitude       Altitude      Time             Unknown  ICON ID (dec)    Flag (dec) Depth (ft)\n");
    gbDebug("parse_route:  --------------- ---------------  -------------- ------------- ---------------- -------- ---------------- ---------- ----------\n");
  }

  /* waypoints */
  for (int j = 0; j < num_legs; j++) {
    auto* wpt_tmp = new Waypoint;
    if (global_opts.debug_level == 99) {
      gbDebug("parse_route:");
    }
    lowranceusr_parse_waypt(wpt_tmp, 0); /* Indicate object number missing */
    route_add_wpt(rte_head, wpt_tmp);
  }
}

void
LowranceusrFormat::lowranceusr4_parse_route()
{
  int UUID1 = 0;
  int UUID2 = 0;
  int UUID3 = 0;
  int UUID4 = 0;

  auto* fsdata = new lowranceusr4_fsdata;
  rte_head->fs.FsChainAdd(fsdata);

  if (reading_version >= 5) {
    /* Routes have Universal IDs */
    UUID1 = gbfgetint32(file_in);
    UUID2 = gbfgetint32(file_in);
    UUID3 = gbfgetint32(file_in);
    UUID4 = gbfgetint32(file_in);
  }

  /* UID unit number */
  fsdata->uid_unit = gbfgetint32(file_in);
  if (global_opts.debug_level > 1) {
    gbDebug("parse_route: Unit %u (0x%08x)\n", fsdata->uid_unit, fsdata->uid_unit);
  }

  /* 64-bit UID sequence number */
  fsdata->uid_seq_low = gbfgetint32(file_in);
  fsdata->uid_seq_high = gbfgetint32(file_in);

  /* Route stream version number */
  int route_version = gbfgetint16(file_in);
  if (global_opts.debug_level > 1) {
    gbDebug("parse_route: Version = %d\n", route_version);
  }

  /* Route name; input is 2 bytes per char, we convert to 1 */
  gb::string buff = lowranceusr4_readstr(file_in, 2);
  if (!buff.empty()) {
    rte_head->rte_name = buff.c_str();
  }

  if (reading_version >= 5) {
    /* USR Version 5 and greater include unit ID in each route */
    gbfgetint32(file_in);
  }

  int num_legs = gbfgetint32(file_in);

  if (global_opts.debug_level > 1) {
    if (reading_version >= 5) {
      gbDebug("parse_route: route '%s' (UUID %08x %08x %8x %08x) has %d legs\n",
             gbLogCStr(rte_head->rte_name), UUID1, UUID2, UUID3, UUID4, num_legs);
    } else {
      gbDebug("parse_route: route '%s' has %d legs\n",
             gbLogCStr(rte_head->rte_name), num_legs);
    }
  }

  if (reading_version <= 4) {
    /* Use UID based sequence numbers for route */
    for (int j = 0; j < num_legs; ++j) {
      uint uid_unit = gbfgetint32(file_in);
      uint uid_seq_low = gbfgetint32(file_in);
      uint uid_seq_high = gbfgetint32(file_in);
      const Waypoint* wpt_tmp = lowranceusr4_find_waypt(uid_unit, uid_seq_low, uid_seq_high);
      if (wpt_tmp) {
        if (global_opts.debug_level >= 2) {
          gbDebug("parse_route: added leg #%d routepoint %s (%+.10f, %+.10f)\n",
                 j, gbLogCStr(wpt_tmp->shortname), wpt_tmp->longitude, wpt_tmp->latitude);
        }
        route_add_wpt(rte_head, new Waypoint(*wpt_tmp));
      }
    }
  } else {
    /* Use global sequence number for route */
    for (int j = 0; j < num_legs; ++j) {
      UUID1 = gbfgetint32(file_in);
      UUID2 = gbfgetint32(file_in);
      UUID3 = gbfgetint32(file_in);
      UUID4 = gbfgetint32(file_in);
      const Waypoint* wpt_tmp = lowranceusr4_find_global_waypt(UUID1, UUID2, UUID3, UUID4);
      if (wpt_tmp) {
        if (global_opts.debug_level >= 2) {
          gbDebug("parse_route: added leg #%d routepoint %s (%+.10f, %+.10f)\n",
                 j, gbLogCStr(wpt_tmp->shortname), wpt_tmp->longitude, wpt_tmp->latitude);
        }
        route_add_wpt(rte_head, new Waypoint(*wpt_tmp));
      }
    }
  }

  if (reading_version > 4) {
    /* USR Version 5 or greater, more mystery data, ignore for now */
    gbfgetint32(file_in);
    gbfgetint32(file_in);
    gbfgetc(file_in);
  }

  /* Mystery byte, discard */
  if (global_opts.debug_level == 99) {
    gbDebug("parse_route: end of route %02x\n", gbfgetc(file_in));
  } else {
    gbfgetc(file_in);
  }
}

void
LowranceusrFormat::lowranceusr_parse_routes()
{
  short int num_routes;

  if (reading_version < 4) {
    /* USR versions 2 & 3 have a 16 bit count */
    num_routes = gbfgetint16(file_in);
  } else {
    /* Starting with USR version 4 have 32 bit count */
    num_routes = gbfgetint32(file_in);
  }

  if (global_opts.debug_level >= 1) {
    gbDebug("parse_routes: Num Routes = %d\n", num_routes);
  }

  for (int i = 0; i < num_routes; i++) {
    rte_head = new route_head;
    route_add_head(rte_head);
    rte_head->rte_num = i+1;

    if (reading_version < 4) {
      lowranceusr_parse_route();
    } else {
      lowranceusr4_parse_route();
    }
  }
}

/*
 * Icons are automatically converted to waypoints unless
 * option of ignoreicons is used
 */
void
LowranceusrFormat::lowranceusr_parse_icons()
{
  short int num_icons = gbfgetint16(file_in);

  if (global_opts.debug_level >= 1) {
    gbDebug("parse_icons: Num Event Marker Icons = %d\n", num_icons);
  }

  for (int i = 0; i < num_icons && !gbfeof(file_in); i++) {
    double latitude    = lat_mm_to_deg(gbfgetint32(file_in));
    double longitude   = lon_mm_to_deg(gbfgetint32(file_in));
    int    icon_number = gbfgetint32(file_in);

    if (!opt_ignoreicons) {
      auto* wpt_tmp = new Waypoint;

      /* position coord lat & long */
      wpt_tmp->latitude = latitude;
      wpt_tmp->longitude = longitude;
      wpt_tmp->altitude = unknown_alt;

      /* shortname */
      char buf[64];
      snprintf(buf, sizeof(buf), "Event Marker %d", i + 1);
      wpt_tmp->shortname = buf;

      /* symbol */
      wpt_tmp->icon_descr = lowranceusr_find_desc_from_icon_number(icon_number).c_str();

      if (global_opts.debug_level > 1) {
        gbDebug("parse_icons: '%s' %d %16.16s %+15.10f %+15.10f\n",
               gbLogCStr(wpt_tmp->shortname), icon_number, gbLogCStr(wpt_tmp->icon_descr), wpt_tmp->latitude, wpt_tmp->longitude);
      }
      waypt_add(wpt_tmp);
    }
  }
}

void
LowranceusrFormat::lowranceusr_parse_trail(int* trail_num)
{
  /* Trail name; input is 1 byte per char */
  gb::string name = lowranceusr4_readstr(file_in, 1);
  if (!name.empty()) {
    trk_head->rte_name = name.c_str();
  }

  if (global_opts.debug_level > 1) {
    gbDebug("parse_trails: Trail '%s'\n", gbLogCStr(trk_head->rte_name));
  }

  /* visible */
  char visible = gbfgetc(file_in);

  if (global_opts.debug_level > 1) {
    gbDebug("parse_trails: Visible '%x' - %s\n", visible, (visible ? "Yes" : "No"));
  }

  /* num trail points */
  short num_trail_points = gbfgetint16(file_in);

  if (global_opts.debug_level > 1) {
    gbDebug("parse_trails: Num Trail Points = %d\n", num_trail_points);
  }

  /* max trail size */
  int itmp = gbfgetint16(file_in);

  if (global_opts.debug_level > 1) {
    gbDebug("parse_trails: Max Trail size = %d\n", itmp);
  }

  if (num_trail_points) {

    while (num_trail_points && !gbfeof(file_in)) {
      /* num section points */
      num_section_points = gbfgetint16(file_in);

      if (global_opts.debug_level > 1) {
        gbDebug("parse_trails: Num Section Points = %d\n", num_section_points);
      }

      for (int j = 0; j < num_section_points && !gbfeof(file_in); j++, num_trail_points--) {
        auto* wpt_tmp = new Waypoint;
        wpt_tmp->latitude = lat_mm_to_deg(gbfgetint32(file_in));
        wpt_tmp->longitude = lon_mm_to_deg(gbfgetint32(file_in));

        char continuous_flag = gbfgetc(file_in);
        if (!continuous_flag) {
          if (opt_seg_break) {
            /* option to break trails into segments was specified */
            if (!trk_head->rte_waypt_empty()) {
              auto* trk_tmp = new route_head;
              trk_tmp->rte_num = ++(*trail_num);
              trk_tmp->rte_name = trk_head->rte_name;
              track_add_head(trk_tmp);
              trk_head = trk_tmp;
            }
          } else {
            wpt_tmp->wpt_flags.new_trkseg = 1;
          }
        }

        /* Track Point */
        track_add_wpt(trk_head, wpt_tmp);

        if (global_opts.debug_level > 2) {
          gbDebug("parse_trails: Trail pt lat %f lon %f\n", wpt_tmp->latitude, wpt_tmp->longitude);
        }
      }
    }
  } else {
    /* remove the trail since it's empty */
    track_del_head(trk_head);
  }
}

void
LowranceusrFormat::lowranceusr4_parse_trail(int* trail_num)
{
  auto* fsdata = new lowranceusr4_fsdata;
  trk_head->fs.FsChainAdd(fsdata);

  /* UID unit number */
  fsdata->uid_unit = gbfgetint32(file_in);

  /* 64-bit UID sequence number */
  fsdata->uid_seq_low = gbfgetint32(file_in);
  fsdata->uid_seq_high = gbfgetint32(file_in);

  /* Trail stream version number */
  int trail_version = gbfgetint16(file_in);
  if (global_opts.debug_level == 99) {
    gbDebug("parse_trails: trail Version %d\n", trail_version);
  }
  if ((trail_version < 3) || (trail_version > 5)) {
    gbFatal("trail version %d not supported!!\n", trail_version);
  }

  /* Trail name; input is 2 bytes per char, we convert to 1 */
  gb::string name = lowranceusr4_readstr(file_in, 2);
  if (!name.empty()) {
    trk_head->rte_name = name.c_str();
  }
  if (global_opts.debug_level >= 2) {
    gbDebug("parse_trails: Trail '%s'\n", gbLogCStr(trk_head->rte_name));
  }

  /* Flags, discard for now */
  int trail_flags = gbfgetint32(file_in);

  /* Color ID, discard for now */
  int trail_color = gbfgetint32(file_in);

  /* Comment/description; input is 2 bytes per char, we convert to 1 */
  gb::string desc = lowranceusr4_readstr(file_in, 2);
  if (!desc.empty()) {
    trk_head->rte_desc = desc.c_str();
  }
  if (global_opts.debug_level == 99) {
    gbDebug("parse_trails: Comment '%s'\n", desc.c_str());
  }

  /* Creation date/time, discard for now */
  /* The date is a Julian day number, and the time is a unix timestamp. */
  int create_date = gbfgetint32(file_in);
  int create_time = gbfgetint32(file_in);
  if (global_opts.debug_level == 99) {
    gpsbabel::DateTime dt = lowranceusr4_get_timestamp(create_date, create_time);
    gbDebug("parse_trails: creation date/time = %s\n", gbLogCStr(dt.toString(u"yyyy-MM-dd hh:mm:ss AP")));
  }

  /* Some flag bytes */
  if (global_opts.debug_level == 99) {
    gbDebug("parse_trails: unknown flag bytes %02x %02x %02x\n",
           gbfgetc(file_in), gbfgetc(file_in), gbfgetc(file_in));
  } else {
    /* just discard */
    gbfgetc(file_in);
    gbfgetc(file_in);
    gbfgetc(file_in);
  }

  /* Mysterious attribute "data count" */
  int attr_count = gbfgetint32(file_in);
  if (global_opts.debug_level == 99) {
    gbDebug("parse_trails: attribute count %4d : (", attr_count);
    for (int i=0; i<attr_count; i++) {
      if (trail_version == 5) {
        gbDebug("%08x ", gbfgetint32(file_in));
      } else {
        gbDebug("%02x ", gbfgetc(file_in));
      }
    }
    gbDebug(")\n");
  } else {
    /* just discard */
    for (int i=0; i<attr_count; i++) {
      if (trail_version == 5) {
        gbfgetint32(file_in);
      } else {
        gbfgetc(file_in);
      }
    }
  }

  int num_trail_pts = gbfgetint32(file_in);

  if (global_opts.debug_level >= 2) {
    gbDebug("parse_trails: trail %d name='%s' color=%d flags=%d has %d (%x) trailpoints\n",
           *trail_num, gbLogCStr(trk_head->rte_name), trail_color, trail_flags, num_trail_pts, num_trail_pts);

    if (global_opts.debug_level == 99) {
      gbDebug("parse_trails: Longitude      Latitude       Flag/Value pairs (01=Speed)\n");
      gbDebug("parse_trails: -------------- -------------- -- -------- -- -------- -- --------\n");
    }
  }
  for (int j = 0; j < num_trail_pts; ++j) {
    auto* wpt_tmp = new Waypoint;

    /* Some unknown bytes */
    gbfgetint16(file_in);
    gbfgetc(file_in);

    /* POSIX timestamp (a.k.a. UNIX Epoch) - seconds since Jan 1, 1970 */
    wpt_tmp->SetCreationTime(gbfgetint32(file_in));

    /* Long/Lat */
    wpt_tmp->longitude = gbfgetdbl(file_in) / DEGREESTORADIANS; /* rad to deg */
    wpt_tmp->latitude = gbfgetdbl(file_in) / DEGREESTORADIANS;

    if (global_opts.debug_level >= 2) {
      if (global_opts.debug_level == 99) {
        gbDebug("parse_trails: %+14.9f %+14.9f", wpt_tmp->longitude, wpt_tmp->latitude);
        gbDebug(" '%s'", gbLogCStr(wpt_tmp->GetCreationTime().toString(u"yyyy/MM/dd hh:mm:ss")));
      } else {
        gbDebug("parse_trails: added trailpoint %+.9f,%+.9f to trail %s\n",
               wpt_tmp->longitude, wpt_tmp->latitude, gbLogCStr(trk_head->rte_name));
      }
    }

    track_add_wpt(trk_head, wpt_tmp);

    /* Mysterious per-trailpoint data, toss it for now */
    int M = gbfgetint32(file_in);
    for (int k = 0; k < M; ++k) {
      int flag = gbfgetc(file_in);
      float value = gbfgetflt(file_in);
      if (global_opts.debug_level == 99) {
        gbDebug(" %02x %f", flag, value);
      }
    }

    if (global_opts.debug_level == 99) {
      gbDebug("\n");
    }
  }
}

void
LowranceusrFormat::lowranceusr_parse_trails()
{
  int num_trails;
  int trail_num;

  if (reading_version < 4) {
    /* USR versions 2 & 3 have a 16 bit count */
    num_trails = gbfgetint16(file_in);
  } else {
    /* Starting with USR version 4 have 32 bit count */
    num_trails = gbfgetint32(file_in);
  }

  if (global_opts.debug_level >= 1) {
    gbDebug("parse_trails: Num Trails = %d\n", num_trails);
  }

  for (int i = trail_num = 0; i < num_trails && !gbfeof(file_in); i++) {
    trk_head = new route_head;
    trk_head->rte_num = ++trail_num;
    track_add_head(trk_head);

    if (reading_version < 4) {
      lowranceusr_parse_trail(&trail_num);
    } else {
      lowranceusr4_parse_trail(&trail_num);
    }
  }
}

void
LowranceusrFormat::read()
{
  reading_version = gbfgetint16(file_in);
  rstream_version = gbfgetint16(file_in);
  if (global_opts.debug_level >= 1) {
    gbDebug("input_file: USR File Format %d (Version = %d)\n", reading_version, rstream_version);
  }

  if ((reading_version < 2) || (reading_version > 6)) {
    gbFatal("input file is a USR format that is not supported\n");
  }

  if (reading_version >= 4) {

    /* Starting with USR version 4 have an unknown here */
    int unknown = gbfgetint32(file_in);
    if (global_opts.debug_level >= 1) {
      gbDebug("input_file: Unknown %d (%x)\n", unknown, unknown);
    }

    /* USR files also now contain a file title */
    gb::string title = lowranceusr4_readstr(file_in, 1);
    if (!title.empty() && global_opts.debug_level >= 1) {
      gbDebug("file title: '%s'\n", title.c_str());
    }

    /* AND a date created string */
    gb::string creation_date = lowranceusr4_readstr(file_in, 1);
    if (!creation_date.empty()  && global_opts.debug_level >= 1) {
      gbDebug("date string: '%s'\n", creation_date.c_str());
    }

    /* Creation date/time, discard for now */
    /* The date is a Julian day number, and the time is a unix timestamp. */
    int create_date = gbfgetint32(file_in);
    int create_time = gbfgetint32(file_in);
    if (global_opts.debug_level >= 1) {
      gpsbabel::DateTime dt = lowranceusr4_get_timestamp(create_date, create_time);
      gbDebug("creation date/time : '%s'\n", gbLogCStr(dt.toString(u"yyyy-MM-dd hh:mm:ss AP")));
    }

    unsigned char byte = gbfgetc(file_in); /* unused, apparently */
    (void) byte;

    /* AND the serial number of the unit that created the file */
    uint serial_num = gbfgetint32(file_in);
    if (global_opts.debug_level >= 1) {
      gbDebug("device serial number: %u\n", serial_num);
    }

    /* AND a comment on the file contents */
    gb::string comment = lowranceusr4_readstr(file_in, 1);
    if (!comment.empty() && global_opts.debug_level >= 1) {
      gbDebug("content description: '%s'\n", comment.c_str());
    }
  }

  lowranceusr_parse_waypts();
  lowranceusr_parse_routes();

  if ((reading_version == 2) || (reading_version == 3)) {
    lowranceusr_parse_icons();      // Event Marker ICONS exists only in USR 2 & 3 format
  }

  lowranceusr_parse_trails();

}

void
LowranceusrFormat::lowranceusr_waypt_disp(const Waypoint* wpt)
{
  int SymbolId;
  int alt;

  int Lat = lat_deg_to_mm(wpt->latitude);
  int Lon = lon_deg_to_mm(wpt->longitude);

  if (wpt->altitude == unknown_alt) {
    alt = UNKNOWN_USR_ALTITUDE;
  } else {
    alt = METERS_TO_FEET(wpt->altitude);
  }

  gbfputint32(Lat, file_out);
  gbfputint32(Lon, file_out);
  gbfputint32(alt, file_out);

  /* Try and make sure we have a name */
// this kind of thing would probably be more readable like
// name = blah.
// if name.isEmpty()
//   name = planB;
// if name.isEmpty()
//   name = planC;
// ...
  gb::string name;
  if ((wpt->shortname.isEmpty()) || global_opts.synthesize_shortnames) {
    if (!wpt->description.isEmpty() && global_opts.synthesize_shortnames) {
      name = mkshort_handle->mkshort_from_wpt(wpt).toStdString();
    } else if (!wpt->shortname.isEmpty()) {
      name = wpt->shortname.toStdString();
    } else if (!wpt->description.isEmpty()) {
      name = wpt->description.toStdString();
    }
  } else {
    name = wpt->shortname.toStdString();
  }

  if (global_opts.debug_level > 2) {
    /* print lat/lon/alt on one easily greppable line */
    gbDebug("waypt_disp: Waypt name = '%s' Lat = %+16.10f  Lon = %+16.10f  Alt = %f\n",
           gbLogCStr(wpt->shortname), wpt->latitude, wpt->longitude, wpt->altitude);
  }

  int text_len = static_cast<int>(name.length());
  if (text_len > MAXUSRSTRINGSIZE) {
    text_len = MAXUSRSTRINGSIZE;
  }
  gbfputint32(text_len, file_out);
  gbfwrite(name.data(), 1, text_len, file_out);

  if (global_opts.debug_level > 1) {
    gbDebug("waypt_disp: Waypt name = '%s' ", name.c_str());
  }

  /**
   * Comments are now used by the iFinder (Expedition C supports them)
   */
  if (wpt->description != wpt->shortname) {
    gb::string comment = wpt->description.toStdString();
    text_len = static_cast<int>(comment.length());
    if (text_len > MAXUSRSTRINGSIZE) {
      text_len = MAXUSRSTRINGSIZE;
    }
    gbfputint32(text_len, file_out);
    gbfwrite(comment.data(), 1, text_len, file_out);
  } else {
    text_len = 0;
    gbfputint32(text_len, file_out);
  }

  /* Waypoint creation time stored as seconds since UNIX Epoch (Jan 1, 1970) */
  int64_t waypt_time;
  if ((waypt_time = wpt->creation_time.toSecsSinceEpoch()) > base_time_secs) {
    /* This should always be true */
    /* Lowrance needs it as seconds since Jan 1, 2000 */
    waypt_time -= base_time_secs;
    if (global_opts.debug_level >= 2) {
      gbDebug("creation_time %" PRId64 ", '%s'", waypt_time, gbLogCStr(wpt->GetCreationTime().toString(u"yyyy-MM-dd hh:mm:ss")));
    }
  } else {
    /* If false, make sure it is an unknown time value */
    waypt_time = 0;
    if (global_opts.debug_level >= 2) {
      gbDebug("creation_time UNKNOWN");
    }
  }

  gbfputint32(waypt_time, file_out);

  if (!wpt->gc_data->get_icon().isEmpty() && wpt->icon_descr.compare(u"Geocache Found") == 0) {
    SymbolId = lowranceusr_find_icon_number_from_desc(wpt->gc_data->get_icon().toStdString());
  } else {
    SymbolId = lowranceusr_find_icon_number_from_desc(wpt->icon_descr.toStdString());
  }
  /* If the waypoint is archived or disabled, use a "disabled" icon instead. */
  if ((wpt->gc_data->is_archived == Geocache::status_t::gs_true) ||
      (wpt->gc_data->is_available == Geocache::status_t::gs_false)) {
    SymbolId = lowranceusr_find_icon_number_from_desc(DISABLED_CACHE_TXT);
  }

  gbfputint32(SymbolId, file_out);

  /* USER waypoint type */
  short int WayptType = 0;
  gbfputint16(WayptType, file_out);

  if (writing_version == 3) {
    float depth = wpt->depth_has_value() ?
                  METERS_TO_FEET(wpt->depth_value()) : -99999.0;
    gbfputint32(depth, file_out);
  }

  if (global_opts.debug_level > 1) {
    gbDebug("\n");
  }
}

void
LowranceusrFormat::lowranceusr4_waypt_disp(const Waypoint* wpt)
{
  const auto* fs = reinterpret_cast<lowranceusr4_fsdata*>(wpt->fs.FsChainFind(kFsLowranceusr4));

  /* UID unit number */
  if (opt_serialnum_i > 0) {
    gbfputint32(opt_serialnum_i, file_out);  // use option serial number if specified
  } else if (fs != nullptr) {
    gbfputint32(fs->uid_unit, file_out);  // else use serial number from input if valid
  } else {
    gbfputint32(0, file_out);  // else Write Serial Number = 0
  }

  /* 64-bit UID sequence number */
  gbfputint32(waypt_uid++, file_out);
  gbfputint32(0, file_out);

  /* Waypt stream version number: this always seems to be 2 in my data
     so that's what I'll use */
  gbfputint16(2, file_out);

  /* Waypt name */
  lowranceusr4_writestr(wpt->shortname.toStdString(), file_out, 2);

  /* Long/Lat */
  gbfputint32(lon_deg_to_mm(wpt->longitude), file_out);
  gbfputint32(lat_deg_to_mm(wpt->latitude), file_out);

  /* Flags: this always seems to be 2 or 4 in my data, not sure what
     it means */
  gbfputint32(2, file_out);

  int SymbolId;
  int ColorId;
  if (!wpt->gc_data->get_icon().isEmpty() && wpt->icon_descr.compare(u"Geocache Found") == 0) {
    if (writing_version == 4) {
      SymbolId = lowranceusr4_find_icon_number_from_desc(wpt->icon_descr.toStdString());
    } else {
      SymbolId = lowranceusr_find_icon_number_from_desc(wpt->gc_data->get_icon().toStdString());
    }
    ColorId = 0; // default
  } else {
    SymbolId = lowranceusr4_find_icon_number_from_desc(wpt->icon_descr.toStdString());
    if (fs != nullptr) {
      ColorId = lowranceusr4_find_index_from_icon_desc_and_color_desc(wpt->icon_descr.toStdString(), fs->color_desc ? fs->color_desc : "");
    } else {
      ColorId = DEF_USR4_COLOR; // default
    }
  }
  /* If the waypoint is archived or disabled, use a "disabled" icon instead. */
  if ((wpt->gc_data->is_archived == Geocache::status_t::gs_true) ||
      (wpt->gc_data->is_available == Geocache::status_t::gs_false)) {
    SymbolId = lowranceusr_find_icon_number_from_desc(DISABLED_CACHE_TXT);
    ColorId = 0; // default
  }
  gbfputint16(SymbolId, file_out);
  gbfputint16(ColorId, file_out);

  /* Waypt description */
  lowranceusr4_writestr(wpt->description.toStdString(), file_out, 2);

  /* Alarm radius */
  gbfputflt(wpt->proximity_value_or(0.0), file_out);

  /* Creation date/time */
  auto ts = lowranceusr4_jd_from_timestamp(wpt->GetCreationTime());
  gbfputint32(ts.julian_day_number, file_out);
  gbfputint32(ts.milliseconds, file_out);

  /* Unused byte */
  gbfputc(0, file_out);

  /* Depth in feet */
  if (fs != nullptr) {
    gbfputint32(fs->depth, file_out);
  } else {
    gbfputint32(0, file_out); // zero seems to indicate no depth
  }

  /* Loran data */
  gbfputint32(0xffffffff, file_out);  // indicate Loran not used
  gbfputint32(0, file_out);
  gbfputint32(0, file_out);
}

void
LowranceusrFormat::lowranceusr_waypt_pr(const Waypoint* wpt)
{

  /* our personal waypoint counter */
  gbfputint16(waypt_out_count, file_out);

  if (global_opts.debug_level >= 3) {
    gbDebug("waypt_pr: waypoint #%d\n",waypt_out_count);
  }

  waypt_out_count++;

  lowranceusr_waypt_disp(wpt);
}

void
LowranceusrFormat::lowranceusr4_write_waypoints()
{
  /* enumerate all waypoints from both the plain old waypoint list and
     also all routes */
  auto register_waypt_lambda = [this](const Waypoint* waypointp)->void {
    register_waypt(waypointp);
  };
  waypt_disp_all(register_waypt_lambda);
  route_disp_all(nullptr, nullptr, register_waypt_lambda);

  if (global_opts.debug_level >= 1) {
    gbDebug("writing %zu waypoints\n", waypt_table->size());
  }

  gbfputint32(static_cast<int>(waypt_table->size()), file_out);
  waypt_uid = 0;
  for (size_t i = 0; i < waypt_table->size(); ++i) {
    if (global_opts.debug_level >= 2) {
      gbDebug("writing out waypt %zu (%s - %s)\n",
             i, gbLogCStr(waypt_table->at(i)->shortname), gbLogCStr(waypt_table->at(i)->description));
    }
    lowranceusr4_waypt_disp(waypt_table->at(i));
  }
}

/*
 * In Lowrance parlance, an "Icon" is a waypoint but without any
 * kind of a name.  The header count of icons has already been written
 * before we get here, so it's just a matter of spitting out
 * 4 bytes lat
 * 4 bytes long
 * 4 bytes symbol
 */
void
LowranceusrFormat::lowranceusr_write_icon(const Waypoint* wpt)
{
  int latmm = lat_deg_to_mm(wpt->latitude);
  int lonmm = lon_deg_to_mm(wpt->longitude);
  int icon = !wpt->icon_descr.isNull() ?
             lowranceusr_find_icon_number_from_desc(wpt->icon_descr.toStdString()) :
             X_1_ICON;

  gbfputint32(latmm, file_out);
  gbfputint32(lonmm, file_out);
  gbfputint32(icon, file_out);
}

/*
 * Header format:
 *  short num_trails,
 *  int trail_name text length,
 *  char *trail_name,
 *  boolean visible,
 *  short num_trail_points,
 *  short max_trail_size,
 *  short num_section_points
 *      == don't know how many max points per section so
 *      == use num_trail_points for now
 *      == Once this is known then the waypoints ought to be
 *      == broken up into sections
 */

void
LowranceusrFormat::lowranceusr_trail_hdr(const route_head* trk)
{
  gb::string name;
  char visible = 1;

  ++trail_count;
  if (!trk->rte_name.isEmpty()) {
    name = trk->rte_name.toStdString();
  } else if (!trk->rte_desc.isEmpty()) {
    name = trk->rte_desc.toStdString();
  } else {
    char buf[64];
    snprintf(buf, sizeof(buf), "Babel %d", trail_count);
    name = buf;
  }

  int text_len = static_cast<int>(name.length());
  if (text_len > MAXUSRSTRINGSIZE) {
    text_len = MAXUSRSTRINGSIZE;
  }
  if (global_opts.debug_level >= 1) {
    gbDebug("trail_hdr: trail name '%s' ", gbLogCStr(trk->rte_name));
  }
  gbfputint32(text_len, file_out);
  gbfwrite(name.data(), 1, text_len, file_out);

  auto num_trail_points = (short) trk->rte_waypt_ct();
  short max_trail_size = MAX_TRAIL_POINTS;
  if (num_trail_points > max_trail_size) {
    num_trail_points = max_trail_size;
  }
  num_section_points = num_trail_points;

  if (global_opts.debug_level) {
    gbDebug("num_trail_points = %d ", num_trail_points);
    if (global_opts.debug_level > 1) {
      gbDebug("max_trail_size = %d num_section_points = %d\n", max_trail_size, num_section_points);
    } else {
      gbDebug("\n");
    }
  }

  gbfwrite(&visible, 1, 1, file_out);
  gbfputint16(num_trail_points, file_out);
  gbfputint16(max_trail_size, file_out);
  gbfputint16(num_section_points, file_out);
  trail_point_count=0;
}

void
LowranceusrFormat::lowranceusr_route_hdr(const route_head* rte)
{
  gb::string name;

  /* route name */
  if (!rte->rte_name.isEmpty()) {
    name = rte->rte_name.toStdString();
  } else if (!rte->rte_desc.isEmpty()) {
    name = rte->rte_desc.toStdString();
  } else {
    char buf[64];
    snprintf(buf, sizeof(buf), "Babel R%d", ++lowrance_route_count);
    name = buf;
  }
  if (name.size() > MAXUSRSTRINGSIZE) {
    name.resize(MAXUSRSTRINGSIZE);
  }
  gbfputint32(static_cast<int>(name.size()), file_out);
  gbfputs(name.c_str(), file_out);

  /* num legs */
  auto num_legs = (short) rte->rte_waypt_ct();
  gbfputint16(num_legs, file_out);
  char route_reversed=0;
  gbfwrite(&route_reversed, 1, 1, file_out);

  if (global_opts.debug_level >= 1)
    gbDebug("route_hdr: route name \"%s\" num_legs = %d\n",
           gbLogCStr(rte->rte_name), num_legs);
}

void
LowranceusrFormat::lowranceusr4_route_hdr(const route_head* rte)
{
  if (global_opts.debug_level >= 1) {
    gbDebug("writing route #%d (%s) with %d waypts\n",
           route_uid, gbLogCStr(rte->rte_name), rte->rte_waypt_ct());
  }

  const auto* fs = reinterpret_cast<lowranceusr4_fsdata*>(rte->fs.FsChainFind(kFsLowranceusr4));

  /* UID unit number */
  if (opt_serialnum_i > 0) {
    gbfputint32(opt_serialnum_i, file_out);  // use option serial number if specified
  } else if (fs != nullptr) {
    gbfputint32(fs->uid_unit, file_out);  // else use serial number from input if valid
  } else {
    gbfputint32(0, file_out);  // else Write Serial Number = 0
  }

  /* 64-bit UID sequence number */
  gbfputint32(route_uid++, file_out);
  gbfputint32(0, file_out);

  /* Route stream version number: seems to be 1 in my data */
  gbfputint16(1, file_out);

  /* Route name */
  lowranceusr4_writestr(rte->rte_name.toStdString(), file_out, 2);

  /* Num Legs */
  gbfputint32(rte->rte_waypt_ct(), file_out);
}

void
LowranceusrFormat::lowranceusr4_route_leg_disp(const Waypoint* wpt)
{
  for (size_t i = 0; i < waypt_table->size(); i++) {
    const Waypoint* cmp = waypt_table->at(i);
    if (cmp->shortname == wpt->shortname) {
      const auto* fs = reinterpret_cast<lowranceusr4_fsdata*>(cmp->fs.FsChainFind(kFsLowranceusr4));

      if (opt_serialnum_i > 0) {
        gbfputint32(opt_serialnum_i, file_out);  // use option serial number if specified
      } else if (fs != nullptr) {
        gbfputint32(fs->uid_unit, file_out);  // else use serial number from input if valid
      } else {
        gbfputint32(0, file_out);  // else Write Serial Number = 0
      }
      gbfputint32(static_cast<int>(i), file_out); // Sequence Low
      gbfputint32(0, file_out); // Sequence High
      if (global_opts.debug_level > 1) {
        gbDebug("wrote route leg with waypt '%s'\n", gbLogCStr(wpt->shortname));
      }
      break;
    }
  }
}

void
LowranceusrFormat::lowranceusr4_route_trl(const route_head* /*unused*/)
{
  /* Mystery byte */
  gbfputc(0x01, file_out);	// end of Route info ??
}

void
LowranceusrFormat::lowranceusr_trail_disp(const Waypoint* wpt)
{
  if (trail_point_count < MAX_TRAIL_POINTS) {
    trail_point_count++;
    int lat = lat_deg_to_mm(wpt->latitude);
    int lon = lon_deg_to_mm(wpt->longitude);

    if (global_opts.debug_level > 1) {
      gbDebug("trail_disp: Trail point #%d lat = %f long = %f\n",trail_point_count, wpt->latitude, wpt->longitude);
    }

    gbfputint32(lat, file_out);
    gbfputint32(lon, file_out);
    /* If this isn't the first point in the outgoing trail, and
     *   i) the source wpt was the start of a new track segment or
     *  ii) the source wpt is the first waypoint of a track that is being merged
     * then set the continuous flag to 0 to indicate a discontinuity.
     * Otherwise set the continous flag to 1.
     */
    char continuous_flag = !((trail_point_count > 1) && (wpt->wpt_flags.new_trkseg || merge_new_track));
    merge_new_track = false;
    gbfwrite(&continuous_flag, 1, 1, file_out);
  }
}

void
LowranceusrFormat::lowranceusr_merge_trail_hdr(const route_head* trk)
{
  gb::string name;
  if (++trail_count == 1) {
    if (!trk->rte_name.isEmpty()) {
      name = trk->rte_name.toStdString();
    } else if (!trk->rte_desc.isEmpty()) {
      name = trk->rte_desc.toStdString();
    } else {
      char buf[64];
      snprintf(buf, sizeof(buf), "Babel %d", trail_count);
      name = buf;
    }

    if (name.size() > MAXUSRSTRINGSIZE) {
      name.resize(MAXUSRSTRINGSIZE);
    }
    gbfputint32(static_cast<int>(name.size()), file_out);
    gbfputs(name.c_str(), file_out);

    if (global_opts.debug_level >= 1) {
      gbDebug("trail_hdr: trail name = %s\n", name.c_str());
    }
  }

  trail_point_count += (short) trk->rte_waypt_ct();
}

void
LowranceusrFormat::lowranceusr_merge_trail_tlr(const route_head* /*unused*/)
{
  if (trail_count == track_count()) {  /* last trail */
    short num_trail_points = trail_point_count;
    short max_trail_size = MAX_TRAIL_POINTS;
    if (num_trail_points > max_trail_size) {
      num_trail_points = max_trail_size;
    }
    num_section_points = num_trail_points;

    if (global_opts.debug_level >= 1)
      gbDebug("merge_trail_tlr: num_trail_points = %d\nmax_trail_size = %d\nnum_section_points = %d\n",
             num_trail_points, max_trail_size, num_section_points);

    const char visible=1;
    gbfwrite(&visible, 1, 1, file_out);
    gbfputint16(num_trail_points, file_out);
    gbfputint16(max_trail_size, file_out);
    gbfputint16(num_section_points, file_out);
  }
}
void
LowranceusrFormat::lowranceusr_merge_trail_hdr_2(const route_head* /*unused*/)
{
  merge_new_track = true;
}

void
LowranceusrFormat::lowranceusr4_trail_hdr(const route_head* trail)
{
  if (global_opts.debug_level >= 1) {
    gbDebug("writing trail %d (%s) with %d trailpoints\n",
           trail_uid, gbLogCStr(trail->rte_name), trail->rte_waypt_ct());
  }

  /* UID unit number */
  gbfputint32(opt_serialnum_i, file_out);

  /* 64-bit UID sequence number */
  gbfputint32(trail_uid++, file_out);
  gbfputint32(0, file_out);

  /* Route stream version number: always seems to be 3 in my data */
  gbfputint16(3, file_out);

  /* Track name */
  lowranceusr4_writestr(trail->rte_name.toStdString(), file_out, 2);

  /* Flags: always seems to be 2 in my data */
  gbfputint32(2, file_out);

  /* Color ID */
  gbfputint32(0, file_out);

  /* Comment */
  lowranceusr4_writestr(trail->rte_desc.toStdString(), file_out, 2);

  /* Creation date/time */
  gbfputint32(0, file_out);
  gbfputint32(0, file_out);

  /* Unused byte */
  gbfputc(0, file_out);

  /* Active flag */
  gbfputc(0, file_out);

  /* Visible flag; I'll just assume all trails should be visible for
     now */
  gbfputc(1, file_out);

  /* Mysterious "data count" and "data type" stuff */
  gbfputint32(0, file_out);
//  /* If we hadn't forced the count to zero we would need something like: */
//  for (int i=0; i< attr_count; ++i) {
//    gbfputc(0, file_out);
//  }

  /* Trackpoint count */
  gbfputint32(trail->rte_waypt_ct(), file_out);
}

void
LowranceusrFormat::lowranceusr4_trail_disp(const Waypoint* wpt)
{
  /* Some unknown bytes */
  gbfputint16(0, file_out);
  gbfputc(0, file_out);

  /* Timestamp */
  gbfputint32(wpt->GetCreationTime().toTime_t(), file_out);

  /* Long/Lat */
  gbfputdbl(wpt->longitude * DEGREESTORADIANS, file_out);
  gbfputdbl(wpt->latitude * DEGREESTORADIANS, file_out);

  /* Mysterious per-trailpoint data; we'll just say there are "0"
     mystery entries */
  gbfputint32(0, file_out);
}

void
LowranceusrFormat::write()
{
  mkshort_handle->set_length(15);

  gbfputint32(writing_version, file_out);

  int NumWaypoints = waypt_count();
  if (global_opts.debug_level >= 1) {
    gbDebug("data_write: Num Waypoints = %d\n", NumWaypoints);
  }

  // If writeasicons option specified then all Waypoints processed are written as
  // Event Marker ICONs so write the number of Waypoints as ZERO but only if
  // USR format 2 or 3
  if ((writing_version == 2) || (writing_version == 3)) {
    if (opt_writeasicons) {
      short zero = 0;
      gbfputint16(zero, file_out);
    } else {
      // USR version 2 and 3 uses 16-bit count
      gbfputint16(NumWaypoints, file_out);
      auto lowranceusr_waypt_pr_lambda = [this](const Waypoint* waypointp)->void {
        lowranceusr_waypt_pr(waypointp);
      };
      waypt_disp_all(lowranceusr_waypt_pr_lambda);
    }
  } else {
    // Ignore writeasicons option for all other USR versions
    // Before adding the Waypoint data need to add the file header information

    // Only support Version 10 of the DataStream right now
    int DataStreamVersion = 10;
    gbfputint32(DataStreamVersion, file_out);

    /* file title */
    gb::string title_val = opt_title.isEmpty() ?
          "GPSBabel generated USR data file" : opt_title.get().toStdString();
    if (global_opts.debug_level >= 1) {
      gbDebug("data_write: Title = '%s'\n", title_val.c_str());
    }
    lowranceusr4_writestr(title_val, file_out, 1);

    /* date string */
    gpsbabel::DateTime now = current_time().toUTC();
    lowranceusr4_writestr(now.toString(u"MM/dd/yyyy").toStdString(), file_out, 1);

    /* creation date/time */
    auto ts = lowranceusr4_jd_from_timestamp(now);
    gbfputint32(ts.julian_day_number, file_out);
    gbfputint32(ts.milliseconds, file_out);

    /* unused byte */
    gbfputc(0, file_out);

    /* device serial number */
    opt_serialnum_i = opt_serialnum.get_result();
    gbfputint32(opt_serialnum_i, file_out);

    /* content description */
    gb::string desc_val = opt_content_descr.isEmpty() ?
          "Waypoints, routes, and trails" : opt_content_descr.get().toStdString();
    if (global_opts.debug_level >= 1) {
      gbDebug("data_write: Description = '%s'\n", desc_val.c_str());
    }
    lowranceusr4_writestr(desc_val, file_out, 1);

    lowranceusr4_write_waypoints();
  }

  /*************************************************************************/
  /*
   * Start ROUTE Element
   */

  /* Original Route support added 6/21/05 */
  int NumRoutes = route_count();
  lowrance_route_count=0;

  if (global_opts.debug_level >= 1) {
    gbDebug("data_write: Num routes = %d\n", NumRoutes);
  }

  if ((writing_version == 2) || (writing_version == 3)) {
    // USR version 2 & 3 use 16-bit count
    gbfputint16(NumRoutes, file_out);
    if (NumRoutes) {
      auto lowranceusr_waypt_disp_lambda = [this](const Waypoint* waypointp)->void {
        lowranceusr_waypt_disp(waypointp);
      };
      auto lowranceusr_route_hdr_lambda = [this](const route_head* rte)->void {
        lowranceusr_route_hdr(rte);
      };
      route_disp_all(lowranceusr_route_hdr_lambda, nullptr, lowranceusr_waypt_disp_lambda);
    }
  } else {
    // All other USR formats use 32-bit count
    gbfputint32(NumRoutes, file_out);
    if (NumRoutes) {
      auto lowranceusr4_route_leg_disp_lambda = [this](const Waypoint* waypointp)->void {
        lowranceusr4_route_leg_disp(waypointp);
      };
      auto lowranceusr4_route_hdr_lambda = [this](const route_head* rte)->void {
        lowranceusr4_route_hdr(rte);
      };
      auto lowranceusr4_route_trl_lambda = [this](const route_head* rte)->void {
        lowranceusr4_route_trl(rte);
      };
      route_disp_all(lowranceusr4_route_hdr_lambda, lowranceusr4_route_trl_lambda, lowranceusr4_route_leg_disp_lambda);
    }
  }


  /*
   * End ROUTE Element
   */
  /*************************************************************************/

  /*************************************************************************/
  /*
   * Start EVENT MARKER ICON Element
   */

  if ((writing_version == 2) || (writing_version == 3)) {
    // Only USR versions 2 and 3 supprt Event Marker ICONs
    // Ignore for all other USR versions
    if (NumWaypoints && opt_writeasicons) {
      gbfputint16(NumWaypoints, file_out);
      auto lowranceusr_write_icon_lambda = [this](const Waypoint* waypointp)->void {
        lowranceusr_write_icon(waypointp);
      };
      waypt_disp_all(lowranceusr_write_icon_lambda);
    } else {
      short NumIcons = 0;
      gbfputint16(NumIcons, file_out);
    }
  }

  /*
   * End EVENT MARKER ICON Element
   */
  /*************************************************************************/

  /* Trail support added 6/21/05 */
  short int NumTrails = track_count();

  if (NumTrails && merge) {
    NumTrails = 1;
    if ((writing_version == 2) || (writing_version == 3)) {
      // USR version 2 & 3 use 16-bit count
      gbfputint16(NumTrails, file_out);
    } else {
      // All other USR formats use 32-bit count
      gbfputint32(NumTrails, file_out);
    }

    if ((writing_version == 2) || (writing_version == 3)) {
      trail_point_count = 0;
      trail_count = 0;
      /* count the number of total trail points */
      auto lowranceusr_merge_trail_hdr_lambda = [this](const route_head* rte)->void {
        lowranceusr_merge_trail_hdr(rte);
      };
      auto lowranceusr_merge_trail_tlr_lambda = [this](const route_head* rte)->void {
        lowranceusr_merge_trail_tlr(rte);
      };
      track_disp_all(lowranceusr_merge_trail_hdr_lambda, lowranceusr_merge_trail_tlr_lambda, nullptr);
      /* write out the new trail header */
      trail_point_count = 0;
      auto lowranceusr_trail_disp_lambda = [this](const Waypoint* waypointp)->void {
        lowranceusr_trail_disp(waypointp);
      };
      auto lowranceusr_merge_trail_hdr_2_lambda = [this](const route_head* rte)->void {
        lowranceusr_merge_trail_hdr_2(rte);
      };
      track_disp_all(lowranceusr_merge_trail_hdr_2_lambda, nullptr, lowranceusr_trail_disp_lambda);
    } else {
      /* MERGE NEEDS SOME MORE WORK */
      gbFatal("output file USR %d format is not supported with merge option\n", writing_version);
    }

  } else {
    if (global_opts.debug_level >= 1) {
      gbDebug("data_write: Num trails = %d\n", NumTrails);
    }
    if ((writing_version == 2) || (writing_version == 3)) {
      // USR version 2 & 3 use 16-bit count
      gbfputint16(NumTrails, file_out);
      if (NumTrails) {
        trail_count=0;
        merge_new_track = false;
        auto lowranceusr_trail_disp_lambda = [this](const Waypoint* waypointp)->void {
          lowranceusr_trail_disp(waypointp);
        };
        auto lowranceusr_trail_hdr_lambda = [this](const route_head* rte)->void {
          lowranceusr_trail_hdr(rte);
        };
        track_disp_all(lowranceusr_trail_hdr_lambda, nullptr, lowranceusr_trail_disp_lambda);
      }
    } else {
      // All other USR formats use 32-bit count
      gbfputint32(NumTrails, file_out);
      if (NumTrails) {
        trail_count=0;
        auto lowranceusr4_trail_disp_lambda = [this](const Waypoint* waypointp)->void {
          lowranceusr4_trail_disp(waypointp);
        };
        auto lowranceusr4_trail_hdr_lambda = [this](const route_head* rte)->void {
          lowranceusr4_trail_hdr(rte);
        };
        track_disp_all(lowranceusr4_trail_hdr_lambda, nullptr, lowranceusr4_trail_disp_lambda);
      }
    }
  }
}

/*
	Support for Columbus/Visiontac V900 csv format
        This format pads fields with NULL up to a fixed per field length.
        Because of that, and because xcsv does not allow a regex as a field delimiter,
        a special module is required.

	Copyright (C) 2009 Tal Benavidor
  Copyright (C) 2025 Robert Lipe, robertlipe+source@gpsbabel.org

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
#ifndef V900_H_INCLUDED_
#define V900_H_INCLUDED_

#include <string>
#include <unordered_map>
#include <vector>

#include <QString>                // for QString in Format base
#include <vector>                // for std::vector in Format base

#include "defs.h"                 // for ff_cap, ff_type
#include "format.h"               // for Format
#include "option.h"               // for OptionInt
#include "src/core/gbtypes.h"     // for gb::string, gb::Date, gb::Time, gb::DateTime
#include "src/core/textstream.h"  // for TextStream


class V900Format : public Format
{
public:
  using Format::Format;

  std::vector<arglist_t>* get_args() override
  {
    return &v900_args;
  }

  ff_type get_type() const override
  {
    return ff_type_file;
  }

  std::vector<ff_cap> get_cap() const override
  {
    /* Read only format. May only read trackpoints and waypoints. */
    return {ff_cap_read, ff_cap_read, ff_cap_none};
  }

  void rd_init(const QString& fname) override;
  void read() override;
  void rd_deinit() override;

private:
  /* Types */

  enum class field_id_t {
    unknown,index,tag,date,time,latitude,longitude,height,speed,heading,fix,valid,pdop,hdop,vdop,vox,pres,temp
  };

  using V900Map = std::unordered_map<field_id_t, gb::string>;

  /* Member Functions */

  static std::vector<field_id_t> parse_header(const gb::string& line);
  static V900Map parse_line(const std::vector<gb::string>& parts, const std::vector<field_id_t>& ids);
  static bool isDupe(const V900Map& a, const V900Map& b);

  /* Data Members */

  gpsbabel::TextStream* stream{nullptr};
  gb::string fileName;

  OptionInt opt_utc;
  int utc_offset{};

  std::vector<arglist_t> v900_args = {
    {
      "utc",   &opt_utc,   "offset from UTC in hours",
      nullptr, ARGTYPE_INT, "-14", "+14", nullptr
    },
  };
};

#endif // V900_H_INCLUDED_

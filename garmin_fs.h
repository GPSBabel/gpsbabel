/*

    Implementation of special data used by Garmin products.

    Copyright (C) 2006 Olaf Klein, o.b.klein@gpsbabel.org
    Copyright (C) 2006-2014 Robert Lipe, robertlipe@gpsbabel.org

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

#ifndef GARMIN_FS_H
#define GARMIN_FS_H

#include <cstdint>     // for int32_t, int16_t, uint16_t
#include <optional>    // for optional
#include <string_view>
#include <vector>

#include <QString>     // for QString
#include <QStringList> // for QStringList

#include "defs.h"
#include "formspec.h"  // for FormatSpecificData, kFsGmsd, FormatSpecificDataList
#include "src/core/gbtypes.h"

struct garmin_ilink_t {
  double lat;
  double lon;
  double alt;
};

class garmin_fs_t : public FormatSpecificData {
public:
  /* Data Members */

  int protocol{0};		/* ... used by device (-1 is MapSource) */

  std::optional<int32_t> icon;
  std::optional<int> wpt_class;
  std::optional<int32_t> display;
  std::optional<int16_t> category;
  std::optional<gb::string> city;		/* city name */
  std::optional<gb::string> facility;		/* facility name */
  std::optional<gb::string> state;		/* state */
  std::optional<gb::string> cc;			/* country code */
  std::optional<gb::string> cross_road;		/* Intersection road label */
  std::optional<gb::string> addr;		/* address + number */
  std::optional<gb::string> country;		/* country */
  std::optional<gb::string> phone_nr;		/* phone number */
  std::optional<gb::string> phone_nr2;		/* phone number (2) */
  std::optional<gb::string> fax_nr;		/* fax number */
  std::optional<gb::string> postal_code;	/* postal code */
  std::optional<gb::string> email;		/* email address */
  std::optional<unsigned int> duration; /* expected travel time to next route point, in seconds, only when auto-routed */

  std::vector<garmin_ilink_t> ilinks;
#ifdef GMSD_EXPERIMENTAL
  char subclass[22]{};
  bool subclass_set{false};
#endif

  /* Special Member Functions */

  garmin_fs_t() : FormatSpecificData(kFsGmsd) {}
  explicit garmin_fs_t(int p) : garmin_fs_t() { protocol = p; }

  /* Member Functions */

  garmin_fs_t* clone() const override
  {
    return new garmin_fs_t(*this);
  }

  static garmin_fs_t* find(const Waypoint* wpt) {
    return reinterpret_cast<garmin_fs_t*>(wpt->fs.FsChainFind(kFsGmsd));
  }

  static std::optional<uint16_t> convert_category(std::string_view category_name);
  static std::optional<uint16_t> convert_category(const char* category_name);
  static std::optional<uint16_t> convert_category(const QString& category_name);
  static std::vector<gb::string> print_categories_vec(uint16_t categories);
  static QStringList print_categories(uint16_t categories);

private:
  /* Constants */

  static constexpr char kGmsdSectionCategories[] = "Garmin Categories";
};
#endif

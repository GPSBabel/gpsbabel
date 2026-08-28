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
  std::optional<gb::string> city;					/* city name */
  std::optional<gb::string> facility;			/* facility name */
  std::optional<gb::string> state;				/* state */
  std::optional<gb::string> cc;						/* country code */
  std::optional<gb::string> cross_road;		/* Intersection road label */
  std::optional<gb::string> addr;					/* address + number */
  std::optional<gb::string> country;			/* country */
  std::optional<gb::string> phone_nr;			/* phone number */
  std::optional<gb::string> phone_nr2;		/* phone number (2) */
  std::optional<gb::string> fax_nr;				/* fax number */
  std::optional<gb::string> postal_code;	/* postal code */
  std::optional<gb::string> email;				/* email address */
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

  static std::optional<uint16_t> convert_category(const char* category_name);
  static std::optional<uint16_t> convert_category(std::string_view category_name);
  static std::optional<uint16_t> convert_category(const QString& category_name);
  static std::vector<gb::string> print_categories_vec(uint16_t categories);
  static QStringList print_categories(uint16_t categories);

  // Integer field accessors
  static bool has_icon(const garmin_fs_t* gmsd) { return gmsd && gmsd->icon.has_value(); }
  static int32_t get_icon(const garmin_fs_t* gmsd, int32_t p = 0) { return (gmsd && gmsd->icon.has_value()) ? *gmsd->icon : p; }
  static void set_icon(garmin_fs_t* gmsd, int32_t p) { if (gmsd) gmsd->icon = p; }
  static void unset_icon(garmin_fs_t* gmsd) { if (gmsd) gmsd->icon.reset(); }

  static bool has_wpt_class(const garmin_fs_t* gmsd) { return gmsd && gmsd->wpt_class.has_value(); }
  static int get_wpt_class(const garmin_fs_t* gmsd, int p = 0) { return (gmsd && gmsd->wpt_class.has_value()) ? *gmsd->wpt_class : p; }
  static void set_wpt_class(garmin_fs_t* gmsd, int p) { if (gmsd) gmsd->wpt_class = p; }
  static void unset_wpt_class(garmin_fs_t* gmsd) { if (gmsd) gmsd->wpt_class.reset(); }

  static bool has_display(const garmin_fs_t* gmsd) { return gmsd && gmsd->display.has_value(); }
  static int32_t get_display(const garmin_fs_t* gmsd, int32_t p = 0) { return (gmsd && gmsd->display.has_value()) ? *gmsd->display : p; }
  static void set_display(garmin_fs_t* gmsd, int32_t p) { if (gmsd) gmsd->display = p; }
  static void unset_display(garmin_fs_t* gmsd) { if (gmsd) gmsd->display.reset(); }

  static bool has_category(const garmin_fs_t* gmsd) { return gmsd && gmsd->category.has_value(); }
  static int16_t get_category(const garmin_fs_t* gmsd, int16_t p = 0) { return (gmsd && gmsd->category.has_value()) ? *gmsd->category : p; }
  static void set_category(garmin_fs_t* gmsd, int16_t p) { if (gmsd) gmsd->category = p; }
  static void unset_category(garmin_fs_t* gmsd) { if (gmsd) gmsd->category.reset(); }

  static bool has_duration(const garmin_fs_t* gmsd) { return gmsd && gmsd->duration.has_value(); }
  static unsigned int get_duration(const garmin_fs_t* gmsd, unsigned int p = 0) { return (gmsd && gmsd->duration.has_value()) ? *gmsd->duration : p; }
  static void set_duration(garmin_fs_t* gmsd, unsigned int p) { if (gmsd) gmsd->duration = p; }
  static void unset_duration(garmin_fs_t* gmsd) { if (gmsd) gmsd->duration.reset(); }

#ifdef GMSD_EXPERIMENTAL
  static bool has_subclass(const garmin_fs_t* gmsd) { return gmsd && gmsd->subclass_set; }
  static void unset_subclass(garmin_fs_t* gmsd) { if (gmsd) gmsd->subclass_set = false; }
#else
  static bool has_subclass(const garmin_fs_t*) { return false; }
  static void unset_subclass(garmin_fs_t*) {}
#endif

  // String field accessors helper
#define DECLARE_GMSD_STR_ACCESSORS(field) \
  static bool has_##field(const garmin_fs_t* gmsd) { return gmsd && gmsd->field.has_value(); } \
  static const char* get_##field(const garmin_fs_t* gmsd, const char* p = "") { \
    return (gmsd && gmsd->field.has_value()) ? gmsd->field->c_str() : p; \
  } \
  static const gb::string& get_##field(const garmin_fs_t* gmsd, const gb::string& p) { \
    return (gmsd && gmsd->field.has_value()) ? *gmsd->field : p; \
  } \
  static QString get_##field(const garmin_fs_t* gmsd, const QString& p) { \
    return (gmsd && gmsd->field.has_value()) ? QString::fromStdString(*gmsd->field) : p; \
  } \
  static void set_##field(garmin_fs_t* gmsd, const char* p) { \
    if (gmsd && p && *p) gmsd->field = gb::string(p); \
  } \
  static void set_##field(garmin_fs_t* gmsd, std::string_view p) { \
    if (gmsd && !p.empty()) gmsd->field = gb::string(p); \
  } \
  static void set_##field(garmin_fs_t* gmsd, const QString& p) { \
    if (gmsd && !p.isEmpty()) gmsd->field = p.toStdString(); \
  } \
  static void unset_##field(garmin_fs_t* gmsd) { if (gmsd) gmsd->field.reset(); }

  DECLARE_GMSD_STR_ACCESSORS(city)
  DECLARE_GMSD_STR_ACCESSORS(facility)
  DECLARE_GMSD_STR_ACCESSORS(state)
  DECLARE_GMSD_STR_ACCESSORS(cc)
  DECLARE_GMSD_STR_ACCESSORS(cross_road)
  DECLARE_GMSD_STR_ACCESSORS(addr)
  DECLARE_GMSD_STR_ACCESSORS(country)
  DECLARE_GMSD_STR_ACCESSORS(phone_nr)
  DECLARE_GMSD_STR_ACCESSORS(phone_nr2)
  DECLARE_GMSD_STR_ACCESSORS(fax_nr)
  DECLARE_GMSD_STR_ACCESSORS(postal_code)
  DECLARE_GMSD_STR_ACCESSORS(email)

#undef DECLARE_GMSD_STR_ACCESSORS

private:
  /* Constants */

  static constexpr char kGmsdSectionCategories[] = "Garmin Categories";
};
#endif

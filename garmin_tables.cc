/*
    Garmin icon tables
    Based on information provided by Ian Cowley, Sigurd Humerfelt,
	and Garmin MapSource

    Copyright (C) 2003-2007 Robert Lipe, robertlipe+source@gpsbabel.org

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

#include <charconv>
#include <cstdint>               // for int32_t
#include <cstring>               // for strncpy, strchr, strlen, strncmp
#include <format>
#include <vector>               // for std::vector

#include "defs.h"
#include "garmin_tables.h"
#include "jeeps/gpsmath.h"       // for GPS_Lookup_Datum_Index, GPS_Math_Get_Datum_Name
#include "src/core/logging.h"    // for Fatal

// these tables are in an include file so they can be shared with mkicondoc.
#include "garmin_icon_tables.h"  // for garmin_icon_table, garmin_smart_icon_table


#define DEFAULT_ICON_DESCR "Waypoint"
#define DEFAULT_ICON_VALUE 18

/* ICAO country code table */

/* source: https://en.wikipedia.org/wiki/ICAO_airport_code */

struct gt_country_code_t {
  const char* cc;
  const char* country;
};

static const gt_country_code_t gt_country_codes[] = {
  { "ZM,", "Mongolia" },
  { "ZK,", "North Korea" },
  { "Z*,", "China" },
  { "Y*,", "Australia" },
  { "WS,", "Singapore" },
  { "WP,", "Timor-Leste" },
  { "WM,", "Malaysia (Peninsular Malaysia)" },
  { "WB,", "Brunei, Malaysia (East Malaysia)" },
  { "WA,WI,WQ,WR,", "Indonesia" },
  { "VY,", "Myanmar" },
  { "VV,", "Vietnam" },
  { "VT,", "Thailand" },
  { "VR,", "Maldives" },
  { "VQ,", "Bhutan" },
  { "VN,", "Nepal" },
  { "VM,", "Macau" },
  { "VL,", "Laos" },
  { "VH,", "Hong Kong" },
  { "VG,", "Bangladesh" },
  { "VD,", "Cambodia" },
  { "VC,", "Sri Lanka" },
  { "VA,VE,VI,VO,", "India" },
  { "UT,", "Tajikistan, Turkmenistan, Uzbekistan" },
  { "UM,", "Belarus and Russia (Kaliningrad Oblast)" },
  { "UK,", "Ukraine" },
  { "UG,", "Georgia" },
  { "UD,", "Armenia" },
  { "UC,", "Kyrgyzstan" },
  { "UB,", "Azerbaijan" },
  { "UA,", "Kazakhstan" },
  { "U*,", "Russia" },
  { "TX,", "UK (Bermuda)" },
  { "TV,", "Saint Vincent and the Grenadines" },
  { "TU,", "UK (British Virgin Islands)" },
  { "TT,", "Trinidad and Tobago" },
  { "TR,", "UK (Montserrat)" },
  { "TQ,", "UK (Anguilla)" },
  { "TN,", "Caribbean Netherlands, Aruba, Curaçao, Sint Maarten" },
  { "TL,", "Saint Lucia" },
  { "TK,", "Saint Kitts and Nevis" },
  { "TJ,", "USA (Puerto Rico)" },
  { "TI,", "USA (U.S. Virgin Islands)" },
  { "TG,", "Grenada" },
  { "TF,", "France (Guadeloupe, Martinique, Saint Barthélemy, Saint Martin)" },
  { "TD,", "Dominica" },
  { "TB,", "Barbados" },
  { "TA,", "Antigua and Barbuda" },
  { "SY,", "Guyana" },
  { "SV,", "Venezuela" },
  { "SU,", "Uruguay" },
  { "SP,", "Peru" },
  { "SO,", "France (French Guiana)" },
  { "SM,", "Suriname" },
  { "SL,", "Bolivia" },
  { "SK,", "Colombia" },
  { "SH,", "Chile" },
  { "SG,", "Paraguay" },
  { "SF,", "United Kingdom (Falkland Islands)" },
  { "SE,", "Ecuador" },
  { "SC,", "Chile (including Easter Island)" },
  { "SB,SI,SJ,", "Brazil" },
  { "SA,", "Argentina" },
  { "RP,", "Philippines" },
  { "RO,", "Japan (Okinawa)" },
  { "RK,", "South Korea" },
  { "RJ,", "Japan (Mainland)" },
  { "RC,", "Taiwan" },
  { "PW,", "USA (Wake Island)" },
  { "PT,", "Federated States of Micronesia, Palau" },
  { "PM,", "USA (Midway Island)" },
  { "PL,", "Kiribati (Line Islands)" },
  { "PK,", "Marshall Islands" },
  { "PJ,", "USA (Johnston Atoll)" },
  { "PH,", "USA (Hawaii)" },
  { "PG,", "USA (Guam, Northern Mariana Islands)" },
  { "PC,", "Kiribati (Canton Airfield, Phoenix Islands)" },
  { "PB,", "USA (Baker Island)" },
  { "PA,PF,PO,PP,", "USA (Alaska)" },
  { "OY,", "Yemen" },
  { "OT,", "Qatar" },
  { "OS,", "Syria" },
  { "OR,", "Iraq" },
  { "OP,", "Pakistan" },
  { "OO,", "Oman" },
  { "OM,", "United Arab Emirates" },
  { "OL,", "Lebanon" },
  { "OK,", "Kuwait" },
  { "OJ,", "Jordan and the West Bank" },
  { "OI,", "Iran" },
  { "OE,", "Saudi Arabia" },
  { "OB,", "Bahrain" },
  { "OA,", "Afghanistan" },
  { "NZ,", "New Zealand, Antarctica" },
  { "NW,", "France (New Caledonia)" },
  { "NV,", "Vanuatu" },
  { "NT,", "France (French Polynesia)" },
  { "NS,", "Samoa, United States (American Samoa)" },
  { "NL,", "France (Wallis and Futuna)" },
  { "NI,", "Niue" },
  { "NG,", "Kiribati (Gilbert Islands), Tuvalu" },
  { "NF,", "Fiji, Tonga" },
  { "NC,", "Cook Islands" },
  { "MZ,", "Belize" },
  { "MY,", "Bahamas" },
  { "MW,", "Cayman Islands" },
  { "MU,", "Cuba" },
  { "MT,", "Haiti" },
  { "MS,", "El Salvador" },
  { "MR,", "Costa Rica" },
  { "MP,", "Panama" },
  { "MN,", "Nicaragua" },
  { "MM,", "Mexico" },
  { "MK,", "Jamaica" },
  { "MH,", "Honduras" },
  { "MG,", "Guatemala" },
  { "MD,", "Dominican Republic" },
  { "MB,", "Turks and Caicos Islands" },
  { "LZ,", "Slovakia" },
  { "LY,", "Serbia and Montenegro" },
  { "LX,", "Gibraltar" },
  { "LW,", "Macedonia" },
  { "LV,", "Palestinian Territories" },
  { "LU,", "Moldova" },
  { "LT,", "Turkey" },
  { "LS,", "Switzerland" },
  { "LR,", "Romania" },
  { "LQ,", "Bosnia and Herzegovina" },
  { "LP,", "Portugal (including the Azores and Madeira)" },
  { "LO,", "Austria" },
  { "LN,", "Monaco" },
  { "LM,", "Malta" },
  { "LL,", "Israel" },
  { "LK,", "Czech Republic" },
  { "LJ,", "Slovenia" },
  { "LI,", "Italy" },
  { "LH,", "Hungary" },
  { "LG,", "Greece" },
  { "LF,", "France (Metropolitan France; including Saint-Pierre and Miquelon)" },
  { "LE,", "Spain (mainland section and Balearic Islands)" },
  { "LD,", "Croatia" },
  { "LC,", "Cyprus" },
  { "LB,", "Bulgaria" },
  { "LA,", "Albania" },
  { "K*,", "United States of America" },
  { "HU,", "Uganda" },
  { "HT,", "Tanzania" },
  { "HS,", "Sudan and South Sudan" },
  { "HR,", "Rwanda" },
  { "HL,", "Libya" },
  { "HK,", "Kenya" },
  { "HH,", "Eritrea" },
  { "HE,", "Egypt" },
  { "HD,", "Djibouti" },
  { "HC,", "Somalia (including Somaliland)" },
  { "HB,", "Burundi" },
  { "HA,", "Ethiopia" },
  { "GV,", "Cape Verde" },
  { "GU,", "Guinea" },
  { "GS,", "Western Sahara" },
  { "GQ,", "Mauritania" },
  { "GO,", "Senegal" },
  { "GM,", "Morocco" },
  { "GL,", "Liberia" },
  { "GG,", "Guinea-Bissau" },
  { "GF,", "Sierra Leone" },
  { "GE,", "Spain (Ceuta and Melilla)" },
  { "GC,", "Spain (Canary Islands)" },
  { "GB,", "The Gambia" },
  { "GA,", "Mali" },
  { "FZ,", "Democratic Republic of the Congo" },
  { "FY,", "Namibia" },
  { "FX,", "Lesotho" },
  { "FW,", "Malawi" },
  { "FV,", "Zimbabwe" },
  { "FT,", "Chad" },
  { "FS,", "Seychelles" },
  { "FQ,", "Mozambique" },
  { "FP,", "São Tomé and Príncipe" },
  { "FO,", "Gabon" },
  { "FN,", "Angola" },
  { "FM,", "Comoros, France (Mayotte and Réunion), and Madagascar" },
  { "FL,", "Zambia" },
  { "FK,", "Cameroon" },
  { "FJ,", "British Indian Ocean Territory" },
  { "FI,", "Mauritius" },
  { "FH,", "Saint Helena, Ascension and Tristan da Cunha" },
  { "FG,", "Equatorial Guinea" },
  { "FE,", "Central African Republic" },
  { "FD,", "Swaziland" },
  { "FC,", "Republic of the Congo" },
  { "FB,", "Botswana" },
  { "FA,", "South Africa" },
  { "EY,", "Lithuania" },
  { "EV,", "Latvia" },
  { "ET,", "Germany (military)" },
  { "ES,", "Sweden" },
  { "EP,", "Poland" },
  { "EN,", "Norway" },
  { "EL,", "Luxembourg" },
  { "EK,", "Denmark and the Faroe Islands" },
  { "EI,", "Ireland" },
  { "EH,", "Netherlands" },
  { "EG,", "United Kingdom (and Crown dependencies)" },
  { "EF,", "Finland" },
  { "EE,", "Estonia" },
  { "ED,", "Germany (civil)" },
  { "EB,", "Belgium" },
  { "DX,", "Togo" },
  { "DT,", "Tunisia" },
  { "DR,", "Niger" },
  { "DN,", "Nigeria" },
  { "DI,", "Côte d'Ivoire" },
  { "DG,", "Ghana" },
  { "DF,", "Burkina Faso" },
  { "DB,", "Benin" },
  { "DA,", "Algeria" },
  { "C*,", "Canada" },
  { "BK,", "Kosovo" },
  { "BI,", "Iceland" },
  { "BG,", "Greenland" },
  { "AY,", "Papua New Guinea" },
  { "AN,", "Nauru" },
  { "AG,", "Solomon Islands" },
  { nullptr, nullptr }
};

/* gt_waypt_classes: gdb internal order */
const std::vector<const char*> gt_waypt_class_names = {
  "User Waypoint",
  "Airport",
  "Intersection",
  "NDB",
  "VOR",
  "Runway Threshold",
  "Airport Intersection",
  "Airport NDB",
  "Map Point",
  "Map Area",
  "Map Intersection",
  "Map Address",
  "Map Line",
};

/* gt_display_mode_names: this order is used by most devices */
static constexpr const char* const kGtDisplayModeNames[] = {
  "Symbol & Name",
  "Symbol",
  "Symbol & Description"
};
const std::span<const char* const> gt_display_mode_names = kGtDisplayModeNames;

struct grid_mapping_t {
  const char* shortname;
  const char* longname;
  grid_type grid;
};

/* gt_mps_grid_names: !!! degree sign substituted with '*' !!! */

static const std::vector<grid_mapping_t> gt_mps_grid_names = {
  { "ddd",	"Lat/Lon hddd.ddddd*",		grid_lat_lon_ddd },
  { "dmm",	"Lat/Lon hddd*mm.mmm'",		grid_lat_lon_dmm },
  { "dms",	"Lat/Lon hddd*mm'ss.s\"",	grid_lat_lon_dms },
  { "bng",	"British National Grid",	grid_bng },
  { "utm",	"UTM",				grid_utm },
  { "swiss",	"Swiss grid",			grid_swiss },
};

/* gt_mps_datum_names: */

struct datum_mapping_t {
  const char* jeeps_name;
  const char* mps_name;
};

/* will be continued (when requested) */
static const std::vector<datum_mapping_t> gt_mps_datum_names = {
  { "Alaska-NAD27",	"NAD27 Alaska" },
  { "Bahamas NAD27",	"NAD27 Bahamas" },
  { "Canada_Mean(NAD27)",	"NAD27 Canada" },
  { "Canal_Zone_(NAD27)",	"NAD27 Canal Zone" },
  { "Carribean NAD27",	"NAD27 Caribbean" },
  { "Cent America NAD27",	"NAD27 Central" },
  { "Cuba NAD27",		"NAD27 Cuba" },
  { "Geodetic Datum 49",	"Geodetic Datum '49" },
  { "Greenland NAD27",	"NAD27 Greenland" },
  { "Mexico NAD27",	"NAD27 Mexico" },
  { "North America 83",	"NAD83" },
  { "OSGB36",		"Ord Srvy Grt Britn" },
};

struct garmin_color_t {
  const char* name;
  int32_t rgb;
};

static const std::vector<garmin_color_t> gt_colors = {
  { "Unknown",		unknown_color },
  { "Black", 		0x000000 },
  { "DarkRed",		0x00008B },
  { "DarkGreen",		0x006400 },
  { "DarkYellow",		0x008B8B },
  { "DarkBlue",		0x8B0000 },
  { "DarkMagenta",	0x8B008B },
  { "DarkCyan",		0x8B8B00 },
  { "LightGray",		0xD3D3D3 },
  { "DarkGray",		0xA9A9A9 },
  { "Red",		0x0000FF },
  { "Green",		0x008000 },
  { "Yellow",		0x00FFFF },
  { "Blue",		0xFF0000 },
  { "Magenta",		0xFF00FF },
  { "Cyan",		0xFFFF00 },
  { "White",		0xFFFFFF },
  { "Transparent",	unknown_color }, /* Currently not handled */
};

unsigned char
gt_switch_display_mode_value(const unsigned char display_mode, const int protoid, const char device)
{
  if (device) {
    switch (protoid) {

    case 103:
    case 107:
    case 108:
    case 109:
    case 110:
      return display_mode & 3;
      break;
    case 104:
      switch (display_mode) {
      case 0:
      case 1:
        return gt_display_mode_symbol;
      case 3:
        return gt_display_mode_symbol_and_name;
      case 5:
        return gt_display_mode_symbol_and_comment;
      }
    case 155:
      switch (display_mode) {
      case 1:
        return gt_display_mode_symbol;
      case 3:
        return gt_display_mode_symbol_and_name;
      case 5:
        return gt_display_mode_symbol_and_comment;
      }
    }
    return gt_display_mode_symbol_and_name;
  } else {
    switch (protoid) {

    case 103:
    case 107:
    case 108:
    case 109:
    case 110:
      return display_mode & 3;
    case 104:
    case 155:
      switch (display_mode) {
      case gt_display_mode_symbol:
        return 1;
      case gt_display_mode_symbol_and_name:
        return 3;
      case gt_display_mode_symbol_and_comment:
        return 5;
      }
    }
    return 0;
  }
}

gb::string
gt_find_desc_from_icon_number(const int icon, garmin_formats_e garmin_format)
{
  if ((garmin_format == GDB) && (icon >= 500) && (icon <= 563)) {
    return std::format("Custom {}", icon - 500);
  }

  if ((garmin_format == PCX) && (icon >= 7680) && (icon <= 8191)) {
    return std::format("Custom {}", icon - 7680);
  }

  for (const auto& icon_mapping : garmin_icon_table) {
    switch (garmin_format) {
    case MAPSOURCE:
    case GDB:
      if (icon == icon_mapping.mpssymnum) {
        return icon_mapping.icon;
      }
      break;
    case PCX:
    case GARMIN_SERIAL:
      if (icon == icon_mapping.pcxsymnum) {
        return icon_mapping.icon;
      }
      break;
    default:
      gbFatal("unknown garmin format.\n");
    }
  }
  return DEFAULT_ICON_DESCR;
}

int gt_find_icon_number_from_desc(std::string_view desc, garmin_formats_e garmin_format)
{
  static int find_flag = 0;
  int def_icon = DEFAULT_ICON_VALUE;

  if (desc.empty()) {
    return def_icon;
  }

  /*
   * If we were given a numeric icon number as a description
   * (i.e. 8255), just return that.
   */
  int n = 0;
  auto [ptr, ec] = std::from_chars(desc.data(), desc.data() + desc.size(), n);
  if (ec == std::errc() && ptr == desc.data() + desc.size() && n != 0) {
    return n;
  }

  if (gb::case_ignore_starts_with(desc, "Custom ")) {
    int base = 0;
    if (garmin_format == GDB) {
      base = 500;
    }
    if (garmin_format == PCX) {
      base = 7680;
    }
    if (base) {
      std::string_view num_str = desc.substr(7);
      int custom_n = 0;
      std::from_chars(num_str.data(), num_str.data() + num_str.size(), custom_n);
      return custom_n + base;
    }
  }

  if (global_opts.smart_icons) {
    for (const auto& icon_mapping : garmin_smart_icon_table) {
      if (gb::case_ignore_equal(desc, icon_mapping.icon)) {
        switch (garmin_format) {
        case MAPSOURCE:
        case GDB:
          return icon_mapping.mpssymnum;
        case PCX:
        case GARMIN_SERIAL:
          return icon_mapping.pcxsymnum;
        default:
          gbFatal("unknown garmin format.\n");
        }
      }
    }
  }
  for (const auto& icon_mapping : garmin_icon_table) {
    if (gb::case_ignore_equal(desc, icon_mapping.icon)) {
      switch (garmin_format) {
      case MAPSOURCE:
      case GDB:
        return icon_mapping.mpssymnum;
      case PCX:
      case GARMIN_SERIAL:
        return icon_mapping.pcxsymnum;
      default:
        gbFatal("unknown garmin format.\n");
      }
    }
  }

  /*
   *  try to handle some complex icon names: i.e. "Blue Diamond" and "Diamond, Blue"
   *  "find_flag" prevents us from a possible endless loop
   */

  if (find_flag == 0) {
    static constexpr std::string_view prefixes[] = {
      "White ", "Red ", "Green ", "Blue ", "Black ",
    };
    // Rewrite "Green Square" to "Square, Green".
    for (const auto& prefix : prefixes) {
      if (gb::case_ignore_starts_with(desc, prefix)) {
        gb::string buff = std::format("{}, {}", desc.substr(prefix.size()), prefix.substr(0, prefix.size() - 1));

        find_flag = 1;
        int result = gt_find_icon_number_from_desc(buff, garmin_format);
        find_flag = 0;

        return result;
      }
    }
  }
  return def_icon;
}

const char*
gt_get_icao_country(std::string_view cc)
{
  // A country code is two characters.  Anything else can't match, and
  // comparing against cc[1] would read past the end of a shorter string.
  if (cc.size() < 2) {
    return nullptr;
  }

  const gt_country_code_t* x = &gt_country_codes[0];
  while (x->cc != nullptr) {
    // The code list is a comma separated list of two character codes,
    // e.g. "WA,WI,WQ,WR,".  Stop at the end of the string, not just at
    // the end of a comma: after the last comma ccx points at the
    // terminating nul, and reading two characters from there runs off
    // the end of the string literal.
    const char* ccx = x->cc;
    while (*ccx != '\0') {
      if (std::string_view(ccx, 2) == cc) {
        return x->country;
      }
      if ((ccx[0] == cc[0]) && (ccx[1] == '*')) {
        return x->country;
      }
      const char* comma = strchr(ccx, ',');
      if (comma == nullptr) {
        break;
      }
      ccx = comma + 1;
    }
    x++;
  }
  return nullptr;
}

const char*
gt_get_icao_cc(std::string_view country, std::string_view shortname)
{
  static char res[3];
  const gt_country_code_t* x = &gt_country_codes[0];

  if (country.empty()) {
    if (shortname.empty()) {
      return nullptr;
    }
    switch (shortname.length()) {
    case 3:
      res[0] = shortname[0];
      res[1] = '\0';
      break;
    case 4:
      res[0] = shortname[0];
      res[1] = shortname[1];
      res[2] = '\0';
      break;
    default:
      return nullptr;
    }
    const char* test = gt_get_icao_country(res);
    if (test != nullptr) {
      return res;
    } else {
      return nullptr;
    }
  }

  while (x->cc != nullptr) {
    if (!gb::case_ignore_equal(country, x->country)) {
      x++;
      continue;
    }

    if (strlen(x->cc) <= 3) {
      strncpy(res, x->cc, 3);
      if (res[1] == '*') {
        res[1] = '\0';
      } else {
        res[2] = '\0';
      }
      return res;
    }
    if (shortname.length() == 4) {
      const char* ccx = x->cc;

      res[0] = shortname[0];
      res[1] = shortname[1];
      res[2] = '\0';
      // As above, stop at the end of the string, not just at the end of
      // a comma.
      while (*ccx != '\0') {
        if (strncmp(ccx, res, 2) == 0) {
          return res;
        }
        if ((ccx[0] == res[0]) && (ccx[1] == '*')) {
          return res;
        }
        const char* comma = strchr(ccx, ',');
        if (comma == nullptr) {
          break;
        }
        ccx = comma + 1;
      }
    }
    return nullptr;
  }
  return nullptr;
}

grid_type
gt_lookup_grid_type(std::string_view grid_name)
{
  for (const auto& grid_mapping : gt_mps_grid_names) {
    if (gb::case_ignore_equal(grid_name, grid_mapping.shortname) ||
        gb::case_ignore_equal(grid_name, grid_mapping.longname)) {
      return grid_mapping.grid;
    }
  }

  gbFatal(FatalMsg().nospace().noquote() <<
        "Unsupported grid (" << grid_name <<
        "). See GPSBabel help for supported grids.");

  return grid_unknown;	/* (warnings) */
}

const char*
gt_get_mps_grid_longname(const grid_type grid)
{
  if ((grid < GRID_INDEX_MIN) || (grid > GRID_INDEX_MAX)) {
    gbFatal(FatalMsg().nospace().noquote() <<
          "Grid index out of range " << grid <<
          " (" << GRID_INDEX_MIN << ".." << GRID_INDEX_MAX << ")!");
  }
  return gt_mps_grid_names[grid].longname;
}

const char*
gt_get_mps_datum_name(const int datum_index)
{
  auto result = GPS_Math_Get_Datum_Name(datum_index);

  for (const auto& datum_mapping : gt_mps_datum_names) {
    if (gb::case_ignore_equal(result, datum_mapping.jeeps_name)) {
      return datum_mapping.mps_name;
    }
  }

  return result;
}

int
gt_lookup_datum_index(std::string_view datum_str)
{
  std::string name(datum_str);

  for (const auto& datum_mapping : gt_mps_datum_names) {
    if (gb::case_ignore_equal(name, datum_mapping.mps_name)) {
      name = datum_mapping.jeeps_name;
      break;
    }
  }

  int result = GPS_Lookup_Datum_Index(name);

  // Didn't get a hit?  Try again after modifying the lookup.
  if (result < 0) {
    std::string tmp = std::string(datum_str) + " mean";
    result = GPS_Lookup_Datum_Index(tmp);
  }

  if (result < 0) {
    gbFatal(FatalMsg().nospace().noquote() <<
          "Unsupported datum (" << datum_str <<
          "). See GPSBabel help for supported datums.");
  }
  return result;
}

uint32_t
gt_color_value(const unsigned int garmin_index)
{
  if ((garmin_index < gt_colors.size())) {
    return gt_colors[garmin_index].rgb;
  } else {
    return unknown_color;  /* -1 */
  }
}

uint32_t
gt_color_value_by_name(std::string_view name)
{
  for (const auto& gt_color : gt_colors) {
    if (gb::case_ignore_equal(gt_color.name, name)) {
      return gt_color.rgb;
    }
  }

  return gt_colors[0].rgb;
}

int
gt_color_index_by_name(std::string_view name)
{
  for (size_t i = 0; i < gt_colors.size(); ++i) {
    if (gb::case_ignore_equal(gt_colors[i].name, name)) {
      return static_cast<int>(i);
    }
  }

  return 0; /* unknown */
}

int
gt_color_index_by_rgb(const int rgb)
{
  for (size_t i = 0; i < gt_colors.size(); ++i) {
    if (rgb == gt_colors[i].rgb) {
      return static_cast<int>(i);
    }
  }

  return 0; /* unknown */
}

gb::string
gt_color_name(const unsigned int garmin_index)
{
  if ((garmin_index < gt_colors.size())) {
    return gt_colors[garmin_index].name;
  } else {
    return gt_colors[0].name;
  }
}

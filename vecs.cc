/*
    Describe vectors containing file operations.

    Copyright (C) 2002, 2004, 2005, 2006, 2007 Robert Lipe, robertlipe+source@gpsbabel.org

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

#include "vecs.h"

#include <QDir>                // for QDir, QDir::Files, QDir::Name
#include <QFileInfo>           // for QFileInfo
#include <QFileInfoList>       // for QFileInfoList
#include <QString>             // for QString
#include <QStringList>         // for QStringList
#include <QtGlobal>            // for QStringLiteral

#include <algorithm>           // for sort
#include <cassert>             // for assert
#include <cctype>              // for isdigit
#include <cstdio>              // for printf, putchar
#include <optional>            // for optional
#include <string_view>         // for string_view
#include <type_traits>         // for is_base_of
#include <utility>             // for as_const
#include <vector>              // for vector

#include "csv_util.h"          // for csv_linesplit
#include "defs.h"              // for arglist_t, gbFatal, ff_cap, ARGTYPE_TYPEMASK, ff_type, ARGTYPE_BOOL, case_ignore_strcmp, gpsdata_type, gbWarning, ff_cap_array, global_options, global_opts, ARGTYPE_FLOAT, ARGTYPE_HIDDEN, ARGTYPE_INT, ARGTYPE_REQUIRED
#include "dg-100.h"            // for Dg100FileFormat, Dg100SerialFormat, Dg200FileFormat, Dg200SerialFormat
#include "dg-388.h"            // for Dg388Format
#include "exif.h"              // for ExifFormat
#include "format.h"            // for Format
#include "garmin.h"            // for GarminFormat
#include "garmin_fit.h"        // for GarminFitFormat
#include "garmin_gpi.h"        // for GarminGPIFormat
#include "garmin_txt.h"        // for GarminTxtFormat
#include "garmin_xt.h"         // for GarminXTFormat
#include "gbversion.h"         // for WEB_DOC_DIR
#include "gdb.h"               // for GdbFormat
#include "geojson.h"           // for GeoJsonFormat
#include "globalsat_sport.h"   // for GlobalsatSportFormat
#include "geo.h"               // for GeoFormat
#include "gpx.h"               // for GpxFormat
#include "gtm.h"               // for GtmFormat
#include "gtrnctr.h"           // for GtrnctrFormat
#include "html.h"              // for HtmlFormat
#include "humminbird.h"        // for HumminbirdFormat, HumminbirdHTFormat
#include "igc.h"               // for IgcFormat
#include "inifile.h"           // for inifile_readstr
#include "kml.h"               // for KmlFormat
#include "lowranceusr.h"       // for LowranceusrFormat
#include "mtk_logger.h"        // for MtkFormat, MtkM241Format, MtkFileFormat, MtkM241FileFormat
#include "nmea.h"              // for NmeaFormat
#include "option.h"            // for Option, OptionBool
#include "osm.h"               // for OsmFormat
#include "ozi.h"               // for OziFormat
#include "qstarz_bl_1000.h"    // for QstarzBL1000Format
#include "random.h"            // for RandomFormat
#include "seventymai.h"        // for SeventymaiFormat
#include "shape.h"             // for ShapeFormat
#include "skytraq.h"           // for MinihomerFormat, SkytraqFormat, SkytraqfileFormat
#include "src/core/gbtypes.h"  // for gb::string
#include "src/core/logging.h"  // for Warning, FatalMsg, Debug
#include "subrip.h"            // for SubripFormat
#include "text.h"              // for TextFormat
#include "tpg.h"               // for TpgFormat
#include "tpo.h"               // for Tpo2Format, Tpo3Format
#include "unicsv.h"            // for UnicsvFormat
#include "v900.h"              // for V900Format
#include "vcf.h"               // for VcfFormat
#include "xcsv.h"              // for XcsvStyle, XcsvFormat
#include "googletakeout.h"     // for GoogleTakeoutFormat
#include "googletimeline.h"    // for GoogleTimelineFormat


template <typename T>
Format* fmtfactory(const gb::string& filename)
{
  static_assert(std::is_base_of_v<Format, T>, "T must be derived from Format");
  return new T(filename);
}

struct Vecs::Impl {
  /*
   * Having these LegacyFormat instances be non-static data members
   * prevents the static initialization order fiasco because
   * the static vec that is used to construct a legacy format
   * instance is guaranteed to have already constructed when an instance
   * of this class is constructed.
   */
  GpxFormat gpx_fmt;
  GarminFormat garmin_fmt;
  GdbFormat gdb_fmt;
  NmeaFormat nmea_fmt;
  OziFormat ozi_fmt;
  KmlFormat kml_fmt;
  LowranceusrFormat lowranceusr_fmt;
  Tpo2Format tpo2_fmt;
  Tpo3Format tpo3_fmt;
#if SHAPELIB_ENABLED
  ShapeFormat shape_fmt;
#endif
  TextFormat text_fmt;
  HtmlFormat html_fmt;
  IgcFormat igc_fmt;
  MtkFormat mtk_fmt;
  MtkFileFormat mtk_ffmt;
  MtkM241Format mtk_m241_fmt;
  MtkM241FileFormat mtk_m241_ffmt;
  UnicsvFormat unicsv_fmt;
  GtmFormat gtm_fmt;
  GarminTxtFormat garmin_txt_fmt;
  GtrnctrFormat gtc_fmt;
  GarminGPIFormat garmin_gpi_fmt;
  RandomFormat random_fmt;
  Dg100SerialFormat dg100_fmt;
  Dg100FileFormat dg100_ffmt;
  Dg200SerialFormat dg200_fmt;
  Dg200FileFormat dg200_ffmt;
  OsmFormat osm_fmt;
  ExifFormat exif_fmt;
  HumminbirdFormat humminbird_fmt;
  HumminbirdHTFormat humminbird_ht_fmt;
  SkytraqFormat skytraq_fmt;
  SkytraqfileFormat skytraq_ffmt;
  MinihomerFormat miniHomer_fmt;
  SubripFormat subrip_fmt;
  GarminXTFormat format_garmin_xt_fmt;
  GarminFitFormat format_fit_fmt;
  GeoJsonFormat geojson_fmt;
  GlobalsatSportFormat globalsat_sport_fmt;

  const std::vector<vecs_t> vec_list {
    /* XCSV must be the first entry in this table. */
    {
      nullptr,
      "xcsv",
      "Character Separated Values",
      nullptr,
      nullptr,
      &fmtfactory<XcsvFormat>
    },
    {
      nullptr,
      "geo",
      "Geocaching.com .loc",
      "loc",
      nullptr,
      &fmtfactory<GeoFormat>
    },
    {
      &gpx_fmt,
      "gpx",
      "GPX XML",
      "gpx",
      nullptr,
    },
    {
      &garmin_fmt,
      "garmin",
      "Garmin serial/USB protocol",
      nullptr,
      nullptr,
    },
    {
      &gdb_fmt,
      "gdb",
      "Garmin MapSource - gdb",
      "gdb",
      nullptr,
    },
    {
      &nmea_fmt,
      "nmea",
      "NMEA 0183 sentences",
      nullptr,
      nullptr,
    },
    {
      &ozi_fmt,
      "ozi",
      "OziExplorer",
      nullptr,
      nullptr,
    },
    {
      &kml_fmt,
      "kml",
      "Google Earth (Keyhole) Markup Language",
      "kml",
      nullptr,
    },
    {
      &lowranceusr_fmt,
      "lowranceusr",
      "Lowrance USR",
      "usr",
      nullptr,
    },
    {
      nullptr,
      "tpg",
      "National Geographic Topo .tpg (waypoints)",
      "tpg",
      nullptr,
      &fmtfactory<TpgFormat>
    },
    {
      &tpo2_fmt,
      "tpo2",
      "National Geographic Topo 2.x .tpo",
      "tpo",
      nullptr,
    },
    {
      &tpo3_fmt,
      "tpo3",
      "National Geographic Topo 3.x/4.x .tpo",
      "tpo",
      nullptr,
    },
#if SHAPELIB_ENABLED
    {
      &shape_fmt,
      "shape",
      "ESRI shapefile",
      "shp",
      nullptr,
    },
#endif
    {
      &text_fmt,
      "text",
      "Textual Output",
      "txt",
      nullptr,
    },
    {
      &html_fmt,
      "html",
      "HTML Output",
      "html",
      nullptr,
    },
    {
      &igc_fmt,
      "igc",
      "FAI/IGC Flight Recorder Data Format",
      nullptr,
      nullptr,
    },
    {
      &mtk_fmt,
      "mtk",
      "MTK Logger (iBlue 747,Qstarz BT-1000,...) download",
      nullptr,
      nullptr,
    },
    {
      &mtk_ffmt,
      "mtk-bin",
      "MTK Logger (iBlue 747,...) Binary File Format",
      "bin",
      nullptr,
    },
    {
      &mtk_m241_fmt,
      "m241",
      "Holux M-241 (MTK based) download",
      nullptr,
      nullptr,
    },
    {
      &mtk_m241_ffmt,
      "m241-bin",
      "Holux M-241 (MTK based) Binary File Format",
      "bin",
      nullptr,
    },
    {
      nullptr,
      "vcard",
      "Vcard Output (for iPod)",
      "vcf",
      nullptr,
      &fmtfactory<VcfFormat>
    },
    {
      &unicsv_fmt,
      "unicsv",
      "Universal csv with field structure in first line",
      nullptr,
      nullptr,
    },
    {
      &gtm_fmt,
      "gtm",
      "GPS TrackMaker",
      "gtm",
      nullptr,
    },
    {
      &garmin_txt_fmt,
      "garmin_txt",
      "Garmin MapSource - txt (tab delimited)",
      "txt",
      nullptr,
    },
    {
      &gtc_fmt,
      "gtrnctr",
      "Garmin Training Center (.tcx/.crs/.hst/.xml)",
      "tcx/crs/hst/xml",
      nullptr,
    },
    {
      &garmin_gpi_fmt,
      "garmin_gpi",
      "Garmin Points of Interest (.gpi)",
      "gpi",
      nullptr,
    },
    {
      &random_fmt,
      "random",
      "Internal GPS data generator",
      nullptr,
      nullptr,
    },
    {
      &dg100_fmt,
      "dg-100",
      "GlobalSat DG-100/BT-335 Download",
      nullptr,
      nullptr,
    },
    {
      &dg100_ffmt,
      "dg-100-bin",
      "GlobalSat DG-100/BT-335 Binary File",
      nullptr,
      nullptr,
    },
    {
      &dg200_fmt,
      "dg-200",
      "GlobalSat DG-200 Download",
      nullptr,
      nullptr,
    },
    {
      &dg200_ffmt,
      "dg-200-bin",
      "GlobalSat DG-200 Binary File",
      nullptr,
      nullptr,
    },
    {
      nullptr,
      "dg-388",
      "GlobalSat DG-388 Binary File",
      "gpl",
      nullptr,
      &fmtfactory<Dg388Format>
    },
    {
      &osm_fmt,
      "osm",
      "OpenStreetMap data files",
      "osm",
      nullptr,
    },
    {
      &exif_fmt,
      "exif",
      "Embedded Exif-GPS data (.jpg)",
      "jpg",
      nullptr,
    },
    {
      &humminbird_fmt,
      "humminbird",
      "Humminbird waypoints and routes (.hwr)",
      "hwr",
      nullptr,
    },
    {
      &humminbird_ht_fmt,
      "humminbird_ht",
      "Humminbird tracks (.ht)",
      "ht",
      nullptr,
    },
    {
      nullptr,
      "v900",
      "Columbus/Visiontac V900 files (.csv)",
      nullptr,
      nullptr,
      &fmtfactory<V900Format>
    },
    {
      &skytraq_fmt,
      "skytraq",
      "SkyTraq Venus based loggers (download)",
      nullptr,
      nullptr,
    },
    {
      &skytraq_ffmt,
      "skytraq-bin",
      "SkyTraq Venus based loggers Binary File Format",
      "bin",
      nullptr,
    },
    {
      &miniHomer_fmt,
      "miniHomer",
      "MiniHomer, a skyTraq Venus 6 based logger (download tracks, waypoints and get/set POI)",
      nullptr,
      nullptr,
    },
    {
      &subrip_fmt,
      "subrip",
      "SubRip subtitles for video mapping (.srt)",
      "srt",
      nullptr,
    },
    {
      &format_garmin_xt_fmt,
      "garmin_xt",
      "Mobile Garmin XT Track files",
      nullptr,
      nullptr,
    },
    {
      &format_fit_fmt,
      "garmin_fit",
      "Flexible and Interoperable Data Transfer (FIT) Activity file",
      "fit",
      nullptr,
    },
    {
      &geojson_fmt,
      "geojson",
      "GeoJson",
      "json",
      nullptr,
    },
    {
      &globalsat_sport_fmt,
      "globalsat",
      "GlobalSat GH625XT GPS training watch",
      nullptr,
      nullptr,
    },
    {
      nullptr,
      "qstarz_bl-1000",
      "Qstarz BL-1000",
      nullptr,
      nullptr,
      &fmtfactory<QstarzBL1000Format>
    },
    {
      nullptr,
      "googletakeout",
      "Google Takeout Location History",
      "json",
      nullptr,
      &fmtfactory<GoogleTakeoutFormat>
    },
    {
      nullptr,
      "googletimeline",
      "Google Maps Timeline",
      "json",
      nullptr,
      &fmtfactory<GoogleTimelineFormat>
    },
    {
      nullptr,
      "70mai",
      "70mai Dash Cam",
      "txt",
      nullptr,
      &fmtfactory<SeventymaiFormat>
    },
  };
};

Vecs& Vecs::Instance()
{
  static Impl impl;
  static Vecs instance(&impl);
  return instance;
}

/*
 * When we modify an element on the list we need to be careful
 * that we are not modifying a Qt COW copy.
 * Qt has an undocumented but public member function isDetached().
 * If the list is detached it implies it is not shared, then functions
 * that might detach, like the iterator begin which is implicitly used
 * in the range based for loop, won't cause a copy to be created.
 * We can make sure this is true for at least our regression cases
 * with assertions.
 * There is an odd situation that an empty std::vector is not detached,
 * so we have to exclude this from the check.
 * The possibility of detachment is also why the type of element
 * on the list must be default constructable. This is why we have
 * to supply a default for any const members of arglist_t.  Without the
 * default initializer the default constructor would be implicitly deleted.
 */

void Vecs::init_vec(Format* fmt, const gb::string& fmtname)
{
  std::vector<arglist_t>* args = fmt->get_args();
  if (args && !args->empty()) {
    for (auto& arg : *args) {
      if (arg.argval != nullptr) {
        arg.argval->reset();
        gb::string id = gb::string::asprintf("%s(%s)", fmtname.c_str(), arg.argstring);
        arg.argval->init(id);
      }
    }
  }
}

void Vecs::init_vecs()
{
  for (const auto& vec : d_ptr_->vec_list) {
    if (vec.vec != nullptr) {
      init_vec(vec.vec, vec.name);
    }
  }
  style_list = create_style_vec();
}

bool Vecs::is_bool(const gb::string& val)
{
  if (val.empty()) {
    return false;
  }
  char c = val.front();
  return c == 'y' || c == 'Y' || c == 'n' || c == 'N' || std::isdigit(static_cast<unsigned char>(c));
}

void Vecs::free_options(std::vector<arglist_t>* args)
{
  if (args && !args->empty()) {
    for (auto& arg : *args) {
      if (arg.argval != nullptr) {
        arg.argval->reset();
      }
    }
  }
}

void Vecs::exit_vec(Format* fmt)
{
  (fmt->exit)();
  free_options(fmt->get_args());
}

void Vecs::exit_vecs()
{
  for (const auto& vec : d_ptr_->vec_list) {
    if (vec.vec != nullptr) {
      exit_vec(vec.vec);
    }
  }
  style_list.clear();
  style_list.shrink_to_fit();
}

// Assigns a value to a registered module option.
//
// Three-state value semantics:
// 1. val == nullptr : Unset / no value supplied (leaves option in its reset/null state).
// 2. val == ""      : Flag specified on command line without RHS (e.g. "-o unicsv,utc").
//                     Numeric options default to "0", boolean options default to "1".
// 3. val == "xyz"   : Explicit value provided.
void Vecs::assign_option(const gb::string& module, arglist_t& arg, const char* val, bool isDefault)
{
  gb::string id = gb::string::asprintf("%s(%s)", module.c_str(), arg.argstring);

  if (arg.argval == nullptr) {
    gbFatal(FatalMsg() << id << ": Program error - No local variable defined for option.");
  }

  arg.argval->reset();
  arg.argval->setDefaulted(isDefault);

  if (val == nullptr) {
    return;
  }

  gb::string rval(val);

  if (auto* int_option = dynamic_cast<OptionInt*>(arg.argval); int_option != nullptr) {
    if (rval.empty()) {
      rval = "0";
    }
  } else if (auto* double_option = dynamic_cast<OptionDouble*>(arg.argval); double_option != nullptr) {
    if (rval.empty()) {
      rval = "0";
    }
  } else if (auto* bool_option = dynamic_cast<OptionBool*>(arg.argval); bool_option != nullptr) {
    if (rval.empty()) {
      rval = "1";
    } else {
      char c = rval.front();
      if (c == 'y' || c == 'Y') {
        rval = "1";
      } else if (c == 'n' || c == 'N') {
        rval = "0";
      } else if (std::isdigit(static_cast<unsigned char>(c))) {
        rval = (c == '0') ? "0" : "1";
      } else {
        Warning() << id << ": Invalid logical value" << val;
        rval = "0";
      }
    }
  }

  arg.argval->set(rval);
}

void Vecs::disp_vec_options(const gb::string& vecname, const std::vector<arglist_t>* args)
{
  if (args) {
    for (const auto& arg : *args) {
      if ((arg.argval != nullptr) && arg.argval->has_value()) {
        std::string_view val = arg.argval->get_view();
        Debug() << "options: module/option=value: " << vecname << "/" << arg.argstring << "=\"" << val << "\""
                << (arg.defaultvalue && val == arg.defaultvalue ? " (=default)" : "");
      }
    }
  }
}

void Vecs::validate_options(const std::vector<gb::string>& options, const std::vector<arglist_t>* args, const gb::string& name)
{
  for (std::string_view option : options) {
    auto split = option.find('=');
    std::string_view option_name = (split != std::string_view::npos) ? option.substr(0, split) : option;
    bool valid = false;
    if (args) {
      for (const auto& arg : *args) {
        if (arg.argstring && gb::case_ignore_equal(option_name, arg.argstring)) {
          valid = true;
          break;
        }
      }
    }
    if (!valid) {
      Warning() << "'" << option_name << "' is an unknown option to" << name;
    }
  }
}

void Vecs::prepare_format(const fmtinfo_t& fmtdata)
{
  std::vector<arglist_t>* args = fmtdata->get_args();

  validate_options(fmtdata.options, args, fmtdata.fmtname);

  if (args && !args->empty()) {
    for (auto& arg : *args) {
      if (!fmtdata.options.empty()) {
        const auto opt = get_option(fmtdata.options, arg.argstring);
        if (opt.has_value()) {
          assign_option(fmtdata.fmtname, arg, opt->c_str(), false);
          continue;
        }
      }
      QString qopt = inifile_readstr(global_opts.inifile, QString::fromStdString(fmtdata.fmtname), QString(arg.argstring));
      if (qopt.isNull()) {
        qopt = inifile_readstr(global_opts.inifile, QStringLiteral("Common format settings"), QString(arg.argstring));
      }
      if (qopt.isNull()) {
        assign_option(fmtdata.fmtname, arg, arg.defaultvalue, true);
      } else {
        QByteArray qopt_bytes = qopt.toUtf8();
        assign_option(fmtdata.fmtname, arg, qopt_bytes.constData(), true);
      }
    }
  }

  if (global_opts.debug_level >= 1) {
    disp_vec_options(fmtdata.fmtname, args);
  }

  /*
   * For style based formats let xcsv know the style file.  Otherwise,
   * make sure xcsv knows no style file is in use. This covers the case
   * that we are processing xcsv,style= and it was preceded by a xcsv
   * format that utilized an internal style file.
   */
  auto* xcsvfmt = dynamic_cast<XcsvFormat*>(fmtdata.fmt);
  if (xcsvfmt != nullptr) {
    xcsvfmt->xcsv_setup_internal_style(fmtdata.style_filename);
  }
}

Vecs::fmtinfo_t Vecs::find_vec(const gb::string& fmtargstring)
{
  auto options = csv_linesplit(fmtargstring, ",", "", 0);
  if (options.empty()) {
    gbFatal("A format name is required.\n");
  }
  const gb::string fmtname = options.front();
  options.erase(options.begin());

  for (const auto& vec : d_ptr_->vec_list) {
    if (case_ignore_strcmp(fmtname.c_str(), vec.name.c_str()) != 0) {
      continue;
    }

    return {vec.vec, vec.name, "", options, vec.factory};
  }

  /*
   * Didn't find it in the table of "real" file types, so plan B
   * is to search the list of xcsv styles.
   */
  for (const auto& svec : std::as_const(style_list)) {
    if (case_ignore_strcmp(fmtname.c_str(), svec.name.c_str()) != 0) {
      continue;
    }

    return {d_ptr_->vec_list.at(0).vec, svec.name, svec.style_filename, options, d_ptr_->vec_list.at(0).factory};
  }

  /*
   * Not found.
   */
  return {};
}

/*
 * Find and return a specific argument in an arg list.
 * Modelled approximately after getenv.
 */
std::optional<gb::string> Vecs::get_option(const std::vector<gb::string>& options, const gb::string& argname)
{
  for (const auto& option : options) {
    auto split = option.find('=');
    gb::string option_name = (split != gb::string::npos) ? gb::string(option.substr(0, split)) : option;
    if (case_ignore_strcmp(option_name.c_str(), argname.c_str()) == 0) {
      if (split != gb::string::npos) {
        return option.substr(split + 1);
      } else {
        return "";
      }
    }
  }
  return std::nullopt;
}

std::vector<Vecs::style_vec_t> Vecs::create_style_vec()
{
  QString styledir(":/style");
  QDir dir(styledir);
  if (!dir.isReadable()) {
    gbFatal(FatalMsg() << "style directory" << QFileInfo(styledir).absoluteFilePath() << "not readable.");
  }

  dir.setNameFilters(QStringList("*.style"));
  dir.setFilter(QDir::Files);
  dir.setSorting(QDir::Name);
  const QFileInfoList fileinfolist = dir.entryInfoList();
  std::vector<style_vec_t> slist;

  for (const auto& fileinfo : fileinfolist) {
    if (!fileinfo.isReadable()) {
      gbFatal(FatalMsg() << "Cannot open style file" << fileinfo.absoluteFilePath() << ".");
    }

    style_vec_t entry;
    entry.name = fileinfo.baseName().toStdString();
    entry.style_filename = fileinfo.filePath().toStdString();
    slist.push_back(entry);
  }
  return slist;
}

/*
 * Gather information relevant to serialization from the
 * vecs and style lists.  Sort and return the information.
 */
std::vector<Vecs::vecinfo_t> Vecs::sort_and_unify_vecs() const
{
  std::vector<vecinfo_t> svp;
  svp.reserve(d_ptr_->vec_list.size() + style_list.size());

  /* Gather relevant information for normal formats. */
  for (const auto& vec : d_ptr_->vec_list) {
    Format* fmt = (vec.factory != nullptr)? vec.factory("") : vec.vec;
    vecinfo_t info;
    info.name = vec.name;
    info.desc = vec.desc;
    info.extensions = vec.extensions;
    if (vec.parent.empty()) {
      info.parent = vec.name;
    } else {
      info.parent = vec.parent;
    }
    info.type = fmt->get_type();
    info.cap = fmt->get_cap();
    const std::vector<arglist_t>* args = fmt->get_args();
    if (args != nullptr) {
      for (const auto& arg : *args) {
        info.arginfo.push_back(arginfo_t(arg));
      }
    }
    svp.push_back(info);
    if (vec.factory != nullptr) {
      delete fmt;
    }
  }

  /* The style formats are based on the xcsv format,
   * Make sure we know which entry in the vector list that is.
   */
  assert(case_ignore_strcmp(d_ptr_->vec_list.at(0).name.c_str(), "xcsv") == 0);

  Format* xcsvfmt = (d_ptr_->vec_list.at(0).factory != nullptr)? d_ptr_->vec_list.at(0).factory("") : d_ptr_->vec_list.at(0).vec;
  /* The style formats use a modified xcsv argument list that doesn't include
   * the option to set the style file.  Make sure we know which entry in
   * the argument list that is.
   */
  assert(case_ignore_strcmp(xcsvfmt->get_args()->at(0).helpstring,
                            "Full path to XCSV style file") == 0);

  /* Gather the relevant info for the style based formats. */
  for (const auto& svec : style_list) {
    XcsvStyle style = XcsvStyle::xcsv_read_style(svec.style_filename);
    vecinfo_t info;
    info.name = svec.name;
    info.desc = style.description;
    info.extensions = style.extension;
    info.parent = "xcsv";
    info.type = style.type;
    info.cap.assign(3, ff_cap_none);
    switch (style.datatype) {
    case unknown_gpsdata:
    case wptdata:
      info.cap[ff_cap_rw_wpt] = (ff_cap)(ff_cap_read | ff_cap_write);
      break;
    case trkdata:
      info.cap[ff_cap_rw_trk] = (ff_cap)(ff_cap_read | ff_cap_write);
      break;
    case rtedata:
      info.cap[ff_cap_rw_rte] = (ff_cap)(ff_cap_read | ff_cap_write);
      break;
    default:
      ;
    }
    const std::vector<arglist_t>* args = xcsvfmt->get_args();
    if (args != nullptr) {
      bool first = true;
      for (const auto& arg : *args) {
        if (!first) {
          info.arginfo.push_back(arginfo_t(arg));
        }
        first = false;
      }
    }
    svp.push_back(info);
  }
  if (d_ptr_->vec_list.at(0).factory != nullptr) {
    delete xcsvfmt;
  }

  /*
   *  Display the available formats in a format that's easy for humans to
   *  parse for help on available command line options.
   */
  auto alpha = [](const vecinfo_t& a, const vecinfo_t& b)->bool {
    return case_ignore_strcmp(a.desc.c_str(), b.desc.c_str()) < 0;
  };

  /* Now that we have everything in an array, alphabetize them */
  std::sort(svp.begin(), svp.end(), alpha);

  return svp;
}

void Vecs::disp_vec(const gb::string& vecname) const
{
  const auto svp = sort_and_unify_vecs();
  for (const auto& vec : svp) {
    /*
     * Display info for all non-internal formats is vecname is empty,
     * otherwise just display info for the matching format.
     */
    if (vecname.empty()? (vec.type == ff_type_internal) :
        (case_ignore_strcmp(vecname.c_str(), vec.name.c_str()) != 0)) {
      continue;
    }

    printf("	%-20.20s  %-.50s\n", vec.name.c_str(), vec.desc.c_str());
    const std::vector<arginfo_t> args = vec.arginfo;
    for (const auto& arg : args) {
      if (!(arg.argtype & ARGTYPE_HIDDEN)) {
        printf("	  %-18.18s    %s%-.50s%s\n",
               arg.argstring.c_str(),
               (arg.argtype & ARGTYPE_TYPEMASK) ==
               ARGTYPE_BOOL ? "(0/1) " : "",
               arg.helpstring.c_str(),
               (arg.argtype & ARGTYPE_REQUIRED) ? " (required)" : "");
      }
    }
  }
}

/*
 * Additional information for V1.
 * Output format type at front of line.
 */
void Vecs::disp_v1(ff_type t)
{
  const char* tstring;

  switch (t) {
  case ff_type_file:
    tstring = "file";
    break;
  case ff_type_serial:
    tstring = "serial";
    break;
  case ff_type_internal:
    tstring = "internal";
    break;
  default:
    tstring = "unknown";
    break;
  }
  printf("%s\t", tstring);
}

void Vecs::disp_v2(const vecinfo_t& v)
{
  for (const auto& i : v.cap) {
    putchar((i & ff_cap_read) ? 'r' : '-');
    putchar((i & ff_cap_write) ? 'w' : '-');
  }
  putchar('\t');
}

const char* Vecs::name_option(uint32_t type)
{
  const char* at[] = {
    "unknown",
    "integer",
    "float",
    "string",
    "boolean",
    "file",
    "outfile"
  };

  if ((type & ARGTYPE_TYPEMASK) <= 6) {
    return at[type & ARGTYPE_TYPEMASK];
  }
  return at[0];
}

void Vecs::disp_help_url(const vecinfo_t& vec, const gb::string& argstring)
{
  printf("\t" WEB_DOC_DIR "/fmt_%s.html", vec.name.c_str());
  if (!argstring.empty()) {
    printf("#fmt_%s_o_%s", vec.name.c_str(), argstring.c_str());
  }
  printf("\n");
}

void Vecs::disp_v3(const vecinfo_t& vec)
{
  disp_help_url(vec, "");
  const std::vector<arginfo_t> args = vec.arginfo;
  for (const auto& arg : args) {
    if (!(arg.argtype & ARGTYPE_HIDDEN)) {
      printf("option\t%s\t%s\t%s\t%s\t%s\t%s\t%s",
             vec.name.c_str(),
             arg.argstring.c_str(),
             arg.helpstring.c_str(),
             name_option(arg.argtype),
             arg.defaultvalue.c_str(),
             arg.minvalue.c_str(),
             arg.maxvalue.c_str());
    }
    disp_help_url(vec, arg.argstring);
    printf("\n");
  }
}

/*
 *  Display the available formats in a format that's easy to machine
 *  parse.   Typically invoked by programs like graphical wrappers to
 *  determine what formats are supported.
 */
void Vecs::disp_formats(int version) const
{
  const auto svp = sort_and_unify_vecs();
  switch (version) {
  case 0:
  case 1:
  case 2:
  case 3:
    for (const auto& vec : svp) {
      /* Version 1 displays type at front of all types.
       * Version 0 skips internal types.
       */
      if (version > 0) {
        disp_v1(vec.type);
      } else {
        if (vec.type == ff_type_internal) {
          continue;
        }
      }
      if (version >= 2) {
        disp_v2(vec);
      }
      printf("%s\t%s\t%s%s%s\n", vec.name.c_str(),
             !vec.extensions.empty() ? vec.extensions.c_str() : "",
             vec.desc.c_str(),
             version >= 3 ? "\t" : "",
             version >= 3 ? vec.parent.c_str() : "");
      if (version >= 3) {
        disp_v3(vec);
      }
    }
    break;
  default:
    ;
  }
}

bool Vecs::validate_args(const gb::string& name, const std::vector<arglist_t>* args)
{
  bool ok = true;

  if (args != nullptr) {
    for (const auto& arg : *args) {
      if (arg.argval == nullptr) {
        Warning() << name << "option" << arg.argstring << "does not point to an Option instance.";
        ok = false;
      }
      if (const auto* int_option = dynamic_cast<const OptionInt*>(arg.argval); int_option != nullptr) {
        if (int_option->trailing_data_allowed()) {
          // GUI QIntValidator will reject input with trailing data.
          if ((arg.argtype & ARGTYPE_TYPEMASK) != ARGTYPE_STRING) {
            Warning() << name << "OptionInt with trailing data" << arg.argstring << "is not of ARGTYPE_STRING.";
            ok = false;
          }
        } else {
          if ((arg.argtype & ARGTYPE_TYPEMASK) != ARGTYPE_INT) {
            Warning() << name << "OptionInt option without trailing data" << arg.argstring << "is not of ARGTYPE_INT.";
            ok = false;
          }
        }

        if (arg.defaultvalue != nullptr && !int_option->isValid(arg.defaultvalue)) {
          Warning() << name << "Int option" << arg.argstring << "default value" << arg.defaultvalue << "is not an integer.";
          ok = false;
        }
        if (arg.minvalue != nullptr && !int_option->isValid(arg.minvalue)) {
          Warning() << name << "Int option" << arg.argstring << "minimum value" << arg.minvalue << "is not an integer.";
          ok = false;
        }
        if (arg.maxvalue != nullptr && !int_option->isValid(arg.maxvalue)) {
          Warning() << name << "Int option" << arg.argstring << "maximum value" << arg.maxvalue << "is not an integer.";
          ok = false;
        }
      } else if (const auto* double_option = dynamic_cast<const OptionDouble*>(arg.argval); double_option != nullptr) {
        if (double_option->trailing_data_allowed()) {
          // GUI QDoubleValidator will reject input with trailing data.
          if ((arg.argtype & ARGTYPE_TYPEMASK) != ARGTYPE_STRING) {
            Warning() << name << "OptionDouble with trailing data" << arg.argstring << "is not of ARGTYPE_STRING.";
            ok = false;
          }
        } else {
          if ((arg.argtype & ARGTYPE_TYPEMASK) != ARGTYPE_FLOAT) {
            Warning() << name << "OptionDouble without trailing data" << arg.argstring << "is not of ARGTYPE_FLOAT.";
            ok = false;
          }
        }

        if (arg.defaultvalue != nullptr && !double_option->isValid(arg.defaultvalue)) {
          Warning() << name << "Float option" << arg.argstring << "default value" << arg.defaultvalue << "is not an float.";
          ok = false;
        }
        if (arg.minvalue != nullptr && !double_option->isValid(arg.minvalue)) {
          Warning() << name << "Float option" << arg.argstring << "minimum value" << arg.minvalue << "is not an float.";
          ok = false;
        }
        if (arg.maxvalue != nullptr && !double_option->isValid(arg.maxvalue)) {
          Warning() << name << "Float option" << arg.argstring << "maximum value" << arg.maxvalue << "is not an float.";
          ok = false;
        }
      } else if (const auto* bool_option = dynamic_cast<const OptionBool*>(arg.argval); bool_option != nullptr) {
        if ((arg.argtype & ARGTYPE_TYPEMASK) != ARGTYPE_BOOL) {
          Warning() << name << "OptionBool" << arg.argstring << "is not of ARGTYPE_BOOL.";
          ok = false;
        }

        if (arg.defaultvalue != nullptr && !is_bool(arg.defaultvalue)) {
          Warning() << name << "Bool option" << arg.argstring << "default value" << arg.defaultvalue << "is not an bool.";
          ok = false;
        }
        if (arg.minvalue != nullptr && !is_bool(arg.minvalue)) {
          Warning() << name << "Bool option" << arg.argstring << "minimum value" << arg.minvalue << "is not an bool.";
          ok = false;
        }
        if (arg.maxvalue != nullptr && !is_bool(arg.maxvalue)) {
          Warning() << name << "Bool option" << arg.argstring << "maximum value" << arg.maxvalue << "is not an bool.";
          ok = false;
        }
      } else if (const auto* str_option = dynamic_cast<const OptionString*>(arg.argval); str_option != nullptr) {
        if (((arg.argtype & ARGTYPE_TYPEMASK) != ARGTYPE_STRING) &&
            ((arg.argtype & ARGTYPE_TYPEMASK) != ARGTYPE_FILE) &&
            ((arg.argtype & ARGTYPE_TYPEMASK) != ARGTYPE_OUTFILE) &&
            ((arg.argtype & ARGTYPE_TYPEMASK) != ARGTYPE_UNKNOWN)) {
          Warning() << name << "OptionString" << arg.argstring << "is not of ARGTYPE STRING, FILE, OUTFILE or UNKNOWN.";
          ok = false;
        }
      } else {
        Warning() << name << "Unexpected Option type" << arg.argstring << ".";
        ok = false;
      }

      switch (arg.argtype & ARGTYPE_TYPEMASK) {
      case ARGTYPE_INT:
      case ARGTYPE_FLOAT:
      case ARGTYPE_BOOL:
      case ARGTYPE_STRING:
      case ARGTYPE_FILE:
      case ARGTYPE_OUTFILE:
        break;
      case ARGTYPE_UNKNOWN:
      default:
        Warning() << name << "Unknown ARGTYPE for" << arg.argstring;
        ok = false;
        break;
      }
    }
  }

  return ok;
}

bool Vecs::validate_vec(const vecs_t& vec)
{
  Format* fmt = (vec.factory != nullptr)? vec.factory("") : vec.vec;
  bool ok = validate_args(vec.name, fmt->get_args());
  if (vec.factory != nullptr) {
    delete fmt;
  }

  return ok;
}

bool Vecs::validate_formats() const
{
  bool ok = true;

  for (const auto& vec : d_ptr_->vec_list) {
    ok = validate_vec(vec) && ok;
  }

  return ok;
}

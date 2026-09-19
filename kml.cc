/*
	Support for Google Earth & Keyhole "kml" format.

	Copyright (C) 2005-2013 Robert Lipe, robertlipe+source@gpsbabel.org
	Updates by Andrew Kirmse, akirmse at google.com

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

#include "kml.h"

#include <cctype>                      // for isspace
#include <clocale>                     // for newlocale, LC_ALL_MASK
#include <cmath>                       // for fabs
#include <cstdio>                      // for EOF
#include <cstdlib>                     // for strtod_l
#include <filesystem>
#include <format>
#include <optional>                    // for optional
#include <tuple>                       // for tuple, make_tuple
#include <vector>                     // for std::vector

#include <cmath>                       // for lround

#include "defs.h"
#include "igc.h"                       // For igc_fsdata
#include "formspec.h"                  // for FsChainFind, kFsGpxm kFsIGC
#include "geocache.h"                  // for Geocache, Geocache::type_t
#include "grtcirc.h"                   // for RAD, gcdist, radtometers
#include "src/core/file.h"             // for File
#include "src/core/logging.h"          // for Warning, Fatal
#include "src/core/xmlstreamwriter.h"  // for XmlStreamWriter
#include "src/core/xmltag.h"           // for xml_findfirst, xml_tag, fs_xml, xml_attribute, xml_findnext
#include "units.h"                     // for UnitsFormatter, UnitsFormatter...
#include "xmlgeneric.h"                // for cb_cdata, cb_end, cb_start, xg_callback, xg_cb_type, xml_deinit, xml_ignore_tags, xml_init, xml_read, xg_tag_mapping


//  Icons provided and hosted by Google.  Used with permission.
#define ICON_BASE "https://earth.google.com/images/kml-icons/"
#define ICON_NOSAT ICON_BASE "youarehere-warning.png"
#define ICON_WPT "https://maps.google.com/mapfiles/kml/pal4/icon61.png"
#define ICON_TRK ICON_BASE "track-directional/track-none.png"
#define ICON_RTE ICON_BASE "track-directional/track-none.png"
#define ICON_MULTI_TRK ICON_BASE "track-directional/track-0.png"
#define ICON_DIR ICON_BASE "track-directional/track-%1.png" // format string where next arg is rotational degrees.


const std::vector<const char*> KmlFormat::kml_tags_to_ignore = {
  "kml",
  "Document",
  "Folder"
};

const std::vector<const char*> KmlFormat::kml_tags_to_skip = {
  "Camera",
  "LookAt",
  "styleUrl",
  "snippet"
};

const std::vector<KmlFormat::mt_field_t> KmlFormat::mt_fields_def = {
  { wp_field::igc_enl, "igc_enl", "Engine Noise", "double" },
  { wp_field::igc_tas, "igc_tas", "True Airspd", "double" },
  { wp_field::igc_oat, "igc_oat", "Otsd Air Temp", "double" },
  { wp_field::igc_vat, "igc_vat", "Ttl Enrg Vario", "double" },
  { wp_field::igc_gsp, "igc_gsp", "Ground Speed", "double" },
  { wp_field::igc_fxa, "igc_fxa", "Fix Accuracy", "double" },
  { wp_field::igc_gfo, "igc_gfo", "G Force?", "double" },
  { wp_field::igc_acz, "igc_acz", "Z Accel", "double" },
  { wp_field::igc_siu, "igc_siu", "# Of Sats", "double" },
  { wp_field::igc_trt, "igc_trt", "True Track", "double" },
  { wp_field::cadence, "cadence", "Cadence", "int" },
  { wp_field::depth, "depth", "Depth", "float" },
  { wp_field::heartrate, "heartrate", "Heart Rate", "int" },
  { wp_field::temperature, "temperature", "Temperature", "float" },
  { wp_field::power, "power", "Power", "float" },
  { wp_field::sat, "satellites", "Satellites", "int" },
};

void KmlFormat::kml_init_color_sequencer(int steps_per_rev)
{
  if (opt_rotate_colors) {
    float color_step = opt_rotate_colors.get_result();
    if (color_step > 0.0f) {
      // step around circle by given number of degrees for each track(route)
      kml_color_sequencer.step = static_cast<float>(kml_color_limit) * 6.0f * color_step / 360.0f;
    } else {
      // one cycle around circle for all the tracks(routes)
      kml_color_sequencer.step = static_cast<float>(kml_color_limit) * 6.0f / static_cast<float>(steps_per_rev);
    }
    kml_color_sequencer.color.opacity = 255;
    kml_color_sequencer.seq = 0.0f;
  }
}

void KmlFormat::kml_step_color()
{
  // Map kml_color_sequencer.seq to an integer in the range [0, kml_color_limit*6).
  // Note that color_seq may be outside this range if the cast from float to int fails.
  int color_seq = static_cast<int>(kml_color_sequencer.seq) % (kml_color_limit * 6);
  if (global_opts.debug_level >= 1) {
    gbDebug("kml_color_sequencer seq %f %d, step %f\n", kml_color_sequencer.seq, color_seq, kml_color_sequencer.step);
  }
  if ((color_seq >= (0*kml_color_limit)) && (color_seq < (1*kml_color_limit))) {
    kml_color_sequencer.color.bbggrr = kml_bgr_to_color(0, color_seq, kml_color_limit);
  } else if ((color_seq >= (1*kml_color_limit)) && (color_seq < (2*kml_color_limit))) {
    kml_color_sequencer.color.bbggrr = kml_bgr_to_color(0, kml_color_limit, 2*kml_color_limit-color_seq);
  } else if ((color_seq >= (2*kml_color_limit)) && (color_seq < (3*kml_color_limit))) {
    kml_color_sequencer.color.bbggrr = kml_bgr_to_color(color_seq-2*kml_color_limit, kml_color_limit, 0);
  } else if ((color_seq >= (3*kml_color_limit)) && (color_seq < (4*kml_color_limit))) {
    kml_color_sequencer.color.bbggrr = kml_bgr_to_color(kml_color_limit, 4*kml_color_limit-color_seq,0);
  } else if ((color_seq >= (4*kml_color_limit)) && (color_seq < (5*kml_color_limit))) {
    kml_color_sequencer.color.bbggrr = kml_bgr_to_color(kml_color_limit, 0, color_seq-4*kml_color_limit);
  } else if ((color_seq >= (5*kml_color_limit)) && (color_seq < (6*kml_color_limit))) {
    kml_color_sequencer.color.bbggrr = kml_bgr_to_color(6*kml_color_limit-color_seq, 0, kml_color_limit);
  } else { // should not occur, but to be safe generate a legal color.
    gbWarning("Error in color conversion - using default color.\n");
    kml_color_sequencer.color.bbggrr = kml_bgr_to_color(102, 102, 102);
  }
  // compute next color.
  kml_color_sequencer.seq += kml_color_sequencer.step;
}

void KmlFormat::wpt_s([[maybe_unused]] const gb::string& args, [[maybe_unused]] const gpsbabel::XmlStreamAttributes& attrs)
{
  if (wpt_tmp) {
    gbFatal("wpt_s: invalid kml file\n");
  }
  wpt_tmp = new Waypoint;
  wpt_tmp_queued = false;

  /* Invalidate timespan elements for a beginning Placemark,
   * so that each Placemark has its own (or no) TimeSpan. */
  wpt_timespan_begin = gb::DateTime();
  wpt_timespan_end = gb::DateTime();
}

void KmlFormat::wpt_e([[maybe_unused]] const gb::string& args, [[maybe_unused]] const gpsbabel::XmlStreamAttributes& attrs)
{
  if (!wpt_tmp) {
    gbFatal("wpt_e: invalid kml file\n");
  }
  if (wpt_tmp_queued) {
    waypt_add(wpt_tmp);
    wpt_tmp = nullptr;
  } else {
    delete wpt_tmp;
    wpt_tmp = nullptr;
  }
  wpt_tmp_queued = false;
}

void KmlFormat::wpt_name(const gb::string& args, [[maybe_unused]] const gpsbabel::XmlStreamAttributes& attrs)
{
  if (!wpt_tmp) {
    gbFatal("wpt_name: invalid kml file\n");
  }
  wpt_tmp->shortname = args;
}

void KmlFormat::wpt_desc(const gb::string& args, [[maybe_unused]] const gpsbabel::XmlStreamAttributes& attrs)
{
  if (!wpt_tmp) {
    gbFatal("wpt_desc: invalid kml file\n");
  }
  wpt_tmp->description += args.trimmed();
}

void KmlFormat::wpt_time(const gb::string& args, [[maybe_unused]] const gpsbabel::XmlStreamAttributes& attrs)
{
  if (!wpt_tmp) {
    gbFatal("wpt_time: invalid kml file\n");
  }
  wpt_tmp->SetCreationTime(xml_parse_time(args));
}

void KmlFormat::wpt_ts_begin(const gb::string& args, [[maybe_unused]] const gpsbabel::XmlStreamAttributes& attrs)
{
  wpt_timespan_begin = xml_parse_time(args);
}

void KmlFormat::wpt_ts_end(const gb::string& args, [[maybe_unused]] const gpsbabel::XmlStreamAttributes& attrs)
{
  wpt_timespan_end = xml_parse_time(args);
}

namespace {

#ifdef _WIN32
static _locale_t get_c_locale()
{
  static _locale_t loc = _create_locale(LC_ALL, "C");
  return loc;
}
#define gb_strtod_l _strtod_l
#else
static locale_t get_c_locale()
{
  static locale_t loc = newlocale(LC_ALL_MASK, "C", nullptr);
  return loc;
}
#define gb_strtod_l strtod_l
#endif

// Parse KML coordinates "lon,lat[,alt]" using locale-independent strtod_l
int parse_kml_coord_tuple(std::string_view sv, double& lon, double& lat, double& alt)
{
  auto skip_ws = [](const char*& p) {
    while (*p && std::isspace(static_cast<unsigned char>(*p))) {
      ++p;
    }
  };

  std::string s(sv);
  const char* p = s.c_str();
  char* end = nullptr;
  locale_t loc = get_c_locale();

  skip_ws(p);
  lon = gb_strtod_l(p, &end, loc);
  if (end == p) {
    return 0;
  }
  p = end;
  skip_ws(p);
  if (*p != ',') {
    return 0;
  }
  ++p;
  skip_ws(p);
  lat = gb_strtod_l(p, &end, loc);
  if (end == p) {
    return 0;
  }
  p = end;
  skip_ws(p);

  int count = 2;
  if (*p == ',') {
    ++p;
    skip_ws(p);
    alt = gb_strtod_l(p, &end, loc);
    if (end != p) {
      count = 3;
    }
  }
  return count;
}

// Parse gx:coord "lon lat [alt]" using locale-independent strtod_l
int parse_gx_coord_tuple(std::string_view sv, double& lon, double& lat, double& alt)
{
  auto skip_ws = [](const char*& p) {
    while (*p && std::isspace(static_cast<unsigned char>(*p))) {
      ++p;
    }
  };

  std::string s(sv);
  const char* p = s.c_str();
  char* end = nullptr;
  locale_t loc = get_c_locale();

  skip_ws(p);
  if (!*p) {
    return EOF;
  }
  lon = gb_strtod_l(p, &end, loc);
  if (end == p) {
    return 0;
  }
  p = end;
  skip_ws(p);
  lat = gb_strtod_l(p, &end, loc);
  if (end == p) {
    return 1;
  }
  p = end;
  skip_ws(p);

  int count = 2;
  if (*p) {
    alt = gb_strtod_l(p, &end, loc);
    if (end != p) {
      count = 3;
      p = end;
      skip_ws(p);
    }
  }
  if (*p) {
    return 0; // extra unparsed junk
  }
  return count;
}

}  // namespace

void KmlFormat::wpt_coord(const gb::string& args, [[maybe_unused]] const gpsbabel::XmlStreamAttributes& attrs)
{
  double lat = 0.0;
  double lon = 0.0;
  double alt = 0.0;
  if (!wpt_tmp) {
    return;
  }
  // Alt is actually optional.
  int n = parse_kml_coord_tuple(args, lon, lat, alt);
  if (n >= 2) {
    wpt_tmp->latitude = lat;
    wpt_tmp->longitude = lon;
  }
  if (n == 3) {
    wpt_tmp->altitude = alt;
  }
  wpt_tmp_queued = true;
}

void KmlFormat::wpt_icon(const gb::string& args, [[maybe_unused]] const gpsbabel::XmlStreamAttributes& attrs)
{
  if (wpt_tmp)  {
    wpt_tmp->icon_descr = args;
  }
}

void KmlFormat::trk_coord(const gb::string& args, [[maybe_unused]] const gpsbabel::XmlStreamAttributes& attrs)
{
  auto* trk_head = new route_head;
  if (wpt_tmp && !wpt_tmp->shortname.empty()) {
    trk_head->rte_name = wpt_tmp->shortname;
  }
  track_add_head(trk_head);

  const auto vecs = args.simplified().split(' ');
  for (const auto& vec : vecs) {
    double lat = 0.0;
    double lon = 0.0;
    double alt = 0.0;
    int count = parse_kml_coord_tuple(vec, lon, lat, alt);
    if (count >= 2) {
      auto* trkpt = new Waypoint;
      trkpt->latitude = lat;
      trkpt->longitude = lon;
      if (count == 3) {
        trkpt->altitude = alt;
      }
      track_add_wpt(trk_head, trkpt);
    } else {
      Warning() << "malformed coordinates " << vec;
    }
  }

  /* The track coordinates do not have a time associated with them. This is specified by using:
   *
   * <TimeSpan>
   *   <begin>2017-08-21T17:00:05Z</begin>
   *   <end>2017-08-21T17:22:32Z</end>
   * </TimeSpan>
   *
   * If this is specified, then SetCreationDate
   */
  if (wpt_timespan_begin.isValid() && wpt_timespan_end.isValid()) {

    // If there are some Waypoints, then distribute the TimeSpan to all Waypoints
    if (!trk_head->rte_waypt_empty()) {
      auto timespan_ms = wpt_timespan_begin.msecsTo(wpt_timespan_end);
      if (trk_head->rte_waypt_ct() < 2) {
        gbFatal("attempt to interpolate TimeSpan with too few points.\n");
      }
      auto ms_per_waypoint = timespan_ms / (trk_head->rte_waypt_ct() - 1);
      for (Waypoint* trackpoint : trk_head->waypoint_list) {
        trackpoint->SetCreationTime(wpt_timespan_begin);
        wpt_timespan_begin = wpt_timespan_begin.addMSecs(ms_per_waypoint);
      }
    }
  }
}

void KmlFormat::gx_trk_s([[maybe_unused]] const gb::string& args, [[maybe_unused]] const gpsbabel::XmlStreamAttributes& attrs)
{
  gx_trk_head = new route_head;
  if (wpt_tmp && !wpt_tmp->shortname.empty()) {
    gx_trk_head->rte_name  = wpt_tmp->shortname;
  }
  if (wpt_tmp && !wpt_tmp->description.empty()) {
    gx_trk_head->rte_desc  = wpt_tmp->description;
  }
  track_add_head(gx_trk_head);
  delete gx_trk_times;
  gx_trk_times = new std::vector<gb::DateTime>;
  delete gx_trk_coords;
  gx_trk_coords = new std::vector<std::tuple<int, double, double, double>>;
}

void KmlFormat::gx_trk_e([[maybe_unused]] const gb::string& args, [[maybe_unused]] const gpsbabel::XmlStreamAttributes& attrs)
{
  // Check that for every temporal value (kml:when) in a kml:Track there is a position (kml:coord) value.
  // Check that for every temporal value (kml:when) in a gx:Track there is a position (gx:coord) value.
  if (gx_trk_times->size() != gx_trk_coords->size()) {
    gbFatal("There were more coord elements than the number of when elements.\n");
  }

  // In KML 2.3 kml:Track elements kml:coord and kml:when elements are not required to be in any order.
  // In gx:Track elements all kml:when elements are required to precede all gx:coord elements.
  // For both we allow any order.  Many writers using gx:Track elements don't adhere to the schema.
  const size_t count = gx_trk_times->size();
  for (size_t i = 0; i < count; ++i) {
    auto* trkpt = new Waypoint;
    trkpt->SetCreationTime((*gx_trk_times)[i]);
    auto [n, lat, lon, alt] = (*gx_trk_coords)[i];
    // An empty kml:coord element is permitted to indicate missing position data;
    // the estimated position may be determined using some interpolation method.
    // However if we get one we will throw away the time as we don't have a location.
    // It is not clear that coord elements without altitude are allowed, but our
    // writer produces them.
    if (n >= 2) {
      trkpt->latitude = lat;
      trkpt->longitude = lon;
      if (n >= 3) {
        trkpt->altitude = alt;
      }
      track_add_wpt(gx_trk_head, trkpt);
    } else {
      delete trkpt;
    }
  }

  if (!gx_trk_head->rte_waypt_ct()) {
    track_del_head(gx_trk_head);
  }
  delete gx_trk_times;
  gx_trk_times = nullptr;
  delete gx_trk_coords;
  gx_trk_coords = nullptr;
}

void KmlFormat::gx_trk_when(const gb::string& args, [[maybe_unused]] const gpsbabel::XmlStreamAttributes& attrs)
{
  if (! gx_trk_times) {
    gbFatal("gx_trk_when: invalid kml file\n");
  }
  gx_trk_times->push_back(xml_parse_time(args));
}

void KmlFormat::gx_trk_coord(const gb::string& args, [[maybe_unused]] const gpsbabel::XmlStreamAttributes& attrs)
{
  if (! gx_trk_coords) {
    gbFatal("gx_trk_coord: invalid kml file\n");
  }

  double lat = 0.0;
  double lon = 0.0;
  double alt = 0.0;
  int n = parse_gx_coord_tuple(args, lon, lat, alt);
  if (EOF != n && 2 != n && 3 != n) {
    gbFatal(FatalMsg() << "coord field decode failure on \"" << args << "\".");
  }
  gx_trk_coords->emplace_back(n, lat, lon, alt);
}

void KmlFormat::rd_init(std::string_view fname)
{
  xml_reader = new XmlGenericReader;
  xml_reader->xml_init(fname, this, kml_map, nullptr, kml_tags_to_ignore, kml_tags_to_skip);
}

void KmlFormat::read()
{
  xml_reader->xml_read();
}

void KmlFormat::rd_deinit()
{
  delete xml_reader;
  xml_reader = nullptr;
}

void KmlFormat::wr_init(std::string_view fname)
{
  waypt_init_bounds(&kml_bounds);
  kml_time_min = gb::DateTime();
  kml_time_max = gb::DateTime();

  char u = opt_units.empty()? 's' : std::tolower(static_cast<unsigned char>(opt_units.get().front()));

  unitsformatter = new UnitsFormatter();
  switch (u) {
  case 's':
    unitsformatter->setunits(UnitsFormatter::units_t::statute);
    break;
  case 'm':
    unitsformatter->setunits(UnitsFormatter::units_t::metric);
    break;
  case 'n':
    unitsformatter->setunits(UnitsFormatter::units_t::nautical);
    break;
  case 'a':
    unitsformatter->setunits(UnitsFormatter::units_t::aviation);
    break;
  default:
    gbFatal(FatalMsg() << "Units argument '" << opt_units
                       << "' should be 's' for statute units, 'm' for metric, 'n' for nautical or 'a' for aviation.");
    break;
  }
  /*
   * Reduce race conditions with network read link.
   */
  oqfile = new gpsbabel::File(fname);
  oqfile->open_for_write(true);

  writer = new gpsbabel::XmlStreamWriter(oqfile);
  writer->setAutoFormattingIndent(2);
}

/*
 * The magic here is to try to ensure that posnfilename is atomically
 * updated.
 */
void KmlFormat::wr_position_init(std::string_view fname)
{
  posnfilename = fname;
  posnfilenametmp = fname;
  posnfilenametmp += "-";
  realtime_positioning = true;
  max_position_points = opt_max_position_points.get_result();
}

void KmlFormat::wr_deinit()
{
  writer->writeEndDocument();
  delete writer;
  writer = nullptr;
  oqfile->close();
  delete oqfile;
  oqfile = nullptr;
  delete unitsformatter;
  unitsformatter = nullptr;

  if (!posnfilenametmp.empty()) {
    std::error_code ec;
    std::filesystem::rename(posnfilenametmp, posnfilename, ec);
  }

  kml_track_traits.reset();
  kml_track_traits_hash.clear();
}

void KmlFormat::wr_position_deinit()
{
//	kml_wr_deinit();
  posnfilename.clear();
  posnfilenametmp.clear();

  kml_track_traits.reset();
  kml_track_traits_hash.clear();
}


void KmlFormat::kml_output_linestyle(std::string_view color, int width) const
{
  // Style settings for line strings
  writer->writeStartElement("LineStyle");
  writer->writeTextElement("color", color);
  writer->writeTextElement("width", std::to_string(width));
  writer->writeEndElement(); // Close LineStyle tag
}


void KmlFormat::kml_write_bitmap_style_(std::string_view style, std::string_view bitmap,
                                        bool highlighted, bool force_heading) const
{
  bool is_track = style.starts_with("track");
  bool is_multitrack = style.starts_with("multiTrack");

  writer->writeComment(std::format(" {} {} style ", highlighted ? "Highlighted" : "Normal", style));
  writer->writeStartElement("Style");
  writer->writeAttribute("id", std::format("{}{}", style, highlighted ? "_h" : "_n"));

  writer->writeStartElement("IconStyle");
  if (highlighted) {
    writer->writeTextElement("scale", "1.2");
  } else {
    if (is_track) {
      writer->writeTextElement("scale", ".5");
    }
  }
  /* Our icons are pre-rotated, so nail them to the maps. */
  if (force_heading) {
    writer->writeTextElement("heading", "0");
  }
  writer->writeStartElement("Icon");
  writer->writeTextElement("href", bitmap);
  writer->writeEndElement(); // Close Icon tag
  writer->writeEndElement(); // Close IconStyle tag

  if (is_track && !highlighted) {
    writer->writeStartElement("LabelStyle");
    writer->writeTextElement("scale", "0");
    writer->writeEndElement(); //Close LabelStyle tag
  }

  if (is_multitrack) {
    kml_output_linestyle(opt_line_color,
                         highlighted ? line_width + 2 :
                         line_width);
  }

  writer->writeEndElement(); // Close Style tag
}

/* A wrapper for the above function to emit both a highlighted
 * and non-highlighted version of the style to allow the icons
 * to magnify slightly on a rollover.
 */
void KmlFormat::kml_write_bitmap_style(kml_point_type pt_type, std::string_view bitmap,
                                       std::string_view customstyle) const
{
  bool force_heading = false;
  std::string_view style;
  switch (pt_type) {
  case kmlpt_track:
    style = "track";
    break;
  case kmlpt_route:
    style = "route";
    break;
  case kmlpt_waypoint:
    style = "waypoint";
    break;
  case kmlpt_multitrack:
    style = "multiTrack";
    break;
  case kmlpt_other:
    style = customstyle;
    force_heading = true;
    break;
  default:
    gbFatal("kml_output_point: unknown point type\n");
    break;
  }

  kml_write_bitmap_style_(style, bitmap, false, force_heading);
  kml_write_bitmap_style_(style, bitmap, true, force_heading);

  writer->writeStartElement("StyleMap");
  writer->writeAttribute("id", style);
  writer->writeStartElement("Pair");
  writer->writeTextElement("key", "normal");
  writer->writeTextElement("styleUrl", std::format("#{}", style) + "_n");
  writer->writeEndElement(); // Close Pair tag
  writer->writeStartElement("Pair");
  writer->writeTextElement("key", "highlight");
  writer->writeTextElement("styleUrl", std::format("#{}", style) + "_h");
  writer->writeEndElement(); // Close Pair tag
  writer->writeEndElement(); // Close StyleMap tag
}

void KmlFormat::kml_output_timestamp(const Waypoint* waypointp) const
{
  gb::string time_string = waypointp->CreationTimeXML();
  if (!time_string.empty()) {
    writer->writeStartElement("TimeStamp");
    writer->writeTextElement("when", time_string);
    writer->writeEndElement(); // Close TimeStamp tag
  }
}

void KmlFormat::kml_td(gpsbabel::XmlStreamWriter& hwriter, std::string_view boldData, std::string_view data)
{
  hwriter.writeCharacters("\n");
  hwriter.writeStartElement("tr");
  hwriter.writeStartElement("td");
  hwriter.writeTextElement("b", boldData);
  hwriter.writeCharacters(data);
  hwriter.writeEndElement(); // Close td tag
  hwriter.writeEndElement(); // Close tr tag
}

void KmlFormat::kml_td(gpsbabel::XmlStreamWriter& hwriter, std::string_view data)
{
  hwriter.writeCharacters("\n");
  hwriter.writeStartElement("tr");
  hwriter.writeStartElement("td");
  hwriter.writeCharacters(data);
  hwriter.writeEndElement(); // Close td tag
  hwriter.writeEndElement(); // Close tr tag
}

/*
 * Output the track summary.
 */
void KmlFormat::kml_output_trkdescription(const route_head* header, const computed_trkdata* td) const
{
  if (!td || !trackdata) {
    return;
  }

  std::string hstring;
  gpsbabel::XmlStreamWriter hwriter(&hstring);

  writer->writeEmptyElement("snippet");

  writer->writeStartElement("description");

  hwriter.writeStartElement("table");
  if (!header->rte_desc.empty()) {
    kml_td(hwriter, "Description", std::format(" {}", header->rte_desc));
  }
  auto [distance, distance_units] = unitsformatter->fmt_distance(td->distance_meters);
  kml_td(hwriter, "Distance", std::format(" {:.1f} {}", distance, distance_units));
  if (td->min_alt) {
    auto [min_alt, min_alt_units] = unitsformatter->fmt_altitude(*td->min_alt);
    kml_td(hwriter, "Min Alt", std::format(" {:.3f} {}", min_alt, min_alt_units));
  }
  if (td->max_alt) {
    auto [max_alt, max_alt_units] = unitsformatter->fmt_altitude(*td->max_alt);
    kml_td(hwriter, "Max Alt", std::format(" {:.3f} {}", max_alt, max_alt_units));
  }
  if (td->min_spd) {
    auto [spd, spd_units] = unitsformatter->fmt_speed(*td->min_spd);
    kml_td(hwriter, "Min Speed", std::format(" {:.1f} {}", spd, spd_units));
  }
  if (td->max_spd) {
    auto [spd, spd_units] = unitsformatter->fmt_speed(*td->max_spd);
    kml_td(hwriter, "Max Speed", std::format(" {:.1f} {}", spd, spd_units));
  }
  if (td->max_spd && td->start.isValid() && td->end.isValid()) {
    double elapsed = td->start.msecsTo(td->end)/1000.0;
    if (elapsed > 0.0) {
      auto [spd, spd_units] = unitsformatter->fmt_speed(td->distance_meters / elapsed);
      if (spd > 1.0)  {
        kml_td(hwriter, "Avg Speed", std::format(" {:.1f} {}", spd, spd_units));
      }
    }
  }
  if (td->avg_cad) {
    kml_td(hwriter, "Avg Cadence", std::format(" {:.1f} rpm", *td->avg_cad));
  }
  if (td->max_cad) {
    kml_td(hwriter, "Max Cadence", std::format(" {} rpm", *td->max_cad));
  }
  if (td->avg_hrt) {
    kml_td(hwriter, "Avg Heart Rate", std::format(" {:.1f} bpm", *td->avg_hrt));
  }
  if (td->min_hrt) {
    kml_td(hwriter, "Min Heart Rate", std::format(" {} bpm", *td->min_hrt));
  }
  if (td->max_hrt) {
    kml_td(hwriter, "Max Heart Rate", std::format(" {} bpm", *td->max_hrt));
  }
  if (td->avg_pwr) {
    kml_td(hwriter, "Avg Power", std::format(" {:.1f} watts", *td->avg_pwr));
  }
  if (td->max_pwr) {
    kml_td(hwriter, "Max Power", std::format(" {:.1f} watts", *td->max_pwr));
  }
  if (td->start.isValid() && td->end.isValid()) {
    kml_td(hwriter, "Start Time", std::format(" {}", td->start.toPrettyString()));
    kml_td(hwriter, "End Time", std::format(" {}", td->end.toPrettyString()));
  }

  hwriter.writeCharacters("\n");
  hwriter.writeEndElement(); // Close table tag
  hwriter.writeEndDocument();
  writer->writeCharacters("\n");
  writer->writeCDATA(hstring);
  writer->writeCharacters("\n");
  writer->writeEndElement(); // Close description tag

  /* We won't always have times. Garmin saved tracks, for example... */
  if (td->start.isValid() && td->end.isValid()) {
    writer->writeStartElement("TimeSpan");
    writer->writeTextElement("begin", td->start.toPrettyString());
    writer->writeTextElement("end", td->end.toPrettyString());
    writer->writeEndElement(); // Close TimeSpan tag
  }
}


void KmlFormat::kml_output_header(const route_head* header, const computed_trkdata* td) const
{
  writer->writeStartElement("Folder");
  writer->writeOptionalTextElement("name", header->rte_name);
  kml_output_trkdescription(header, td);

  if (export_points && !header->rte_waypt_empty()) {
    // Put the points in a subfolder
    writer->writeStartElement("Folder");
    writer->writeTextElement("name", "Points");
  }
}

bool KmlFormat::kml_altitude_known(const Waypoint* waypoint)
{
  if (waypoint->altitude == unknown_alt) {
    return false;
  }
  // We see way more data that's sourced at 'zero' than is actually
  // precisely at 0 MSL.
  if (fabs(waypoint->altitude) < 0.01) {
    return false;
  }
  return true;
}

void KmlFormat::kml_write_coordinates(const Waypoint* waypointp) const
{
  if (kml_altitude_known(waypointp)) {
    writer->writeTextElement("coordinates", std::format("{:.{}f},{:.{}f},{:.2f}",
      waypointp->longitude, precision, waypointp->latitude, precision, waypointp->altitude));
  } else {
    writer->writeTextElement("coordinates", std::format("{:.{}f},{:.{}f}",
      waypointp->longitude, precision, waypointp->latitude, precision));
  }
}

/* Rather than a default "top down" view, view from the side to highlight
 * topo features.
 */
void KmlFormat::kml_output_lookat(const Waypoint* waypointp) const
{
  writer->writeStartElement("LookAt");
  writer->writeTextElement("longitude", std::format("{:.{}f}", waypointp->longitude, precision));
  writer->writeTextElement("latitude", std::format("{:.{}f}", waypointp->latitude, precision));
  writer->writeTextElement("tilt", "66");
  writer->writeEndElement(); // Close LookAt tag
}

void KmlFormat::kml_output_positioning(bool tessellate) const
{
  // These elements must be output as a sequence, i.e. in order.
  if (extrude) {
    writer->writeTextElement("extrude", "1");
  }

  if (tessellate) {
    writer->writeTextElement("tessellate", "1");
  }

  if (floating) {
    writer->writeTextElement("altitudeMode", "absolute");
  }

}

/* Output something interesting when we can for route and trackpoints */
void KmlFormat::kml_output_description(const Waypoint* pt) const
{
  if (!trackdata) {
    return;
  }

  std::string hstring;
  gpsbabel::XmlStreamWriter hwriter(&hstring);

  writer->writeStartElement("description");
  hwriter.writeCharacters("\n");
  hwriter.writeStartElement("table");

  kml_td(hwriter, std::format("Longitude: {:.{}f}", pt->longitude, precision));
  kml_td(hwriter, std::format("Latitude: {:.{}f}", pt->latitude, precision));

  if (kml_altitude_known(pt)) {
    auto [alt, alt_units] = unitsformatter->fmt_altitude(pt->altitude);
    kml_td(hwriter, std::format("Altitude: {:.3f} {}", alt, alt_units));
  }

  if (pt->cadence) {
    kml_td(hwriter, std::format("Cadence: {}", pt->cadence));
  }

  if (pt->heartrate) {
    kml_td(hwriter, std::format("Heart rate: {}", pt->heartrate));
  }

  if (pt->power) {
    kml_td(hwriter, std::format("Power: {:.1f}", pt->power));
  }

  /* Which unit is this temp in? C? F? K? */
  if (pt->temperature_has_value()) {
    kml_td(hwriter, std::format("Temperature: {:.1f}", pt->temperature_value()));
  }

  if (pt->depth_has_value()) {
    auto [depth, depth_units] = unitsformatter->fmt_distance(pt->depth_value());
    kml_td(hwriter, std::format("Depth: {:.1f} {}", depth, depth_units));
  }

  if (pt->speed_has_value()) {
    auto [spd, spd_units] = unitsformatter->fmt_speed(pt->speed_value());
    kml_td(hwriter, std::format("Speed: {:.1f} {}", spd, spd_units));
  }

  if (pt->course_has_value()) {
    kml_td(hwriter, std::format("Heading: {:.1f}", pt->course_value()));
  }

  /* This really shouldn't be here, but as of this writing,
   * Earth can't edit/display the TimeStamp.
   */
  if (pt->GetCreationTime().isValid()) {
    gb::string time_string = pt->CreationTimeXML();
    if (!time_string.empty()) {
      kml_td(hwriter, std::format("Time: {}", time_string));
    }
  }

  hwriter.writeCharacters("\n");
  hwriter.writeEndElement(); // Close table tag
  hwriter.writeEndDocument();
  writer->writeCDATA(hstring);
  writer->writeEndElement(); // Close description tag
}

void KmlFormat::kml_recompute_time_bounds(const Waypoint* waypointp)
{
  if (waypointp->GetCreationTime().isValid() && waypointp->GetCreationTime().toSecsSinceEpoch() > 0) {
    if (!(kml_time_min.isValid()) ||
        (waypointp->GetCreationTime() < kml_time_min)) {
      kml_time_min = waypointp->GetCreationTime();
    }
    if (!(kml_time_max.isValid()) ||
        (waypointp->GetCreationTime() > kml_time_max)) {
      kml_time_max = waypointp->GetCreationTime();
    }
  }
}

void KmlFormat::kml_add_to_bounds(const Waypoint* waypointp)
{
  waypt_add_to_bounds(&kml_bounds, waypointp);
  kml_recompute_time_bounds(waypointp);
}

void KmlFormat::kml_output_point(const Waypoint* waypointp,
                                  kml_point_type pt_type) const
{
  std::string_view style;

  switch (pt_type) {
  case kmlpt_track:
    style = "#track";
    break;
  case kmlpt_route:
    style = "#route";
    break;
  default:
    gbFatal("kml_output_point: unknown point type\n");
    break;
  }

  if (export_points) {
    writer->writeStartElement("Placemark");
    if (opt_labels) {
      writer->writeOptionalTextElement("name", waypointp->shortname);
    }
    writer->writeEmptyElement("snippet");
    kml_output_description(waypointp);
    kml_output_lookat(waypointp);
    kml_output_timestamp(waypointp);


    if (opt_deficon) {
      writer->writeStartElement("Style");
      writer->writeStartElement("IconStyle");
      writer->writeStartElement("Icon");
      writer->writeTextElement("href", opt_deficon);
      writer->writeEndElement(); // Close Icon tag
      writer->writeEndElement(); // Close IconStyle tag
      writer->writeEndElement(); // Close Style tag
    } else {
      if (trackdirection && (pt_type == kmlpt_track)) {
        std::string value;
        if (!waypointp->speed_has_value() || !waypointp->course_has_value() ||
            (waypointp->speed_value() < 1.0f)) {
          value = std::format("{}-none", style);
        } else {
          value = std::format("{}-{}", style,
                  std::lround(waypointp->course_value() / 22.5) % 16);
        }
        writer->writeTextElement("styleUrl", value);
      } else {
        writer->writeTextElement("styleUrl", style);
      }
    }

    writer->writeStartElement("Point");
    kml_output_positioning(false);
    kml_write_coordinates(waypointp);
    writer->writeEndElement(); // Close Point tag

    writer->writeEndElement(); // Close Placemark tag
  }
}

void KmlFormat::kml_output_tailer(const route_head* header)
{

  if (export_points && !header->rte_waypt_empty()) {
    writer->writeEndElement(); // Close Folder tag
  }

  // Add a linestring for this track?
  if (export_lines && !header->rte_waypt_empty()) {
    bool needs_multigeometry = false;

    for (const Waypoint* tpt : header->waypoint_list) {
      int first_in_trk = tpt == header->waypoint_list.front();
      if (!first_in_trk && tpt->wpt_flags.new_trkseg) {
        needs_multigeometry = true;
        break;
      }
    }
    writer->writeStartElement("Placemark");
    writer->writeTextElement("name", "Path");
    if (!opt_rotate_colors) {
      writer->writeTextElement("styleUrl", "#lineStyle");
    }
    if (header->line_color.bbggrr >= 0 || header->line_width >= 0 || opt_rotate_colors) {
      writer->writeStartElement("Style");
      writer->writeStartElement("LineStyle");
      if (opt_rotate_colors) {
        kml_step_color();
        writer->writeTextElement("color", std::format("{:02x}{:06x}",
                                 kml_color_sequencer.color.opacity, kml_color_sequencer.color.bbggrr));
        writer->writeTextElement("width", opt_line_width);
      } else {
        if (header->line_color.bbggrr >= 0) {
          writer->writeTextElement("color", std::format("{:02x}{:06x}",
                                   header->line_color.opacity, header->line_color.bbggrr));
        }
        if (header->line_width >= 0) {
          writer->writeTextElement("width", std::to_string(header->line_width));
        }
      }
      writer->writeEndElement(); // Close LineStyle tag
      writer->writeEndElement(); // Close Style tag
    }
    if (needs_multigeometry) {
      writer->writeStartElement("MultiGeometry");
    }

    for (const Waypoint* tpt : header->waypoint_list) {
      int first_in_trk = tpt == header->waypoint_list.front();
      if (tpt->wpt_flags.new_trkseg) {
        if (!first_in_trk) {
          writer->writeEndElement(); // Close coordinates tag
          writer->writeEndElement(); // Close LineString tag
        }
        writer->writeStartElement("LineString");
        kml_output_positioning(true);
        writer->writeStartElement("coordinates");
        writer->writeCharacters("\n");
      }
      if (kml_altitude_known(tpt)) {
        writer->writeCharacters(std::format("{:.{}f},{:.{}f},{:.2f}\n",
                                tpt->longitude, precision,
                                tpt->latitude, precision,
                                tpt->altitude));
      } else {
        writer->writeCharacters(std::format("{:.{}f},{:.{}f}\n",
                                tpt->longitude, precision,
                                tpt->latitude, precision));
      }
    }
    writer->writeEndElement(); // Close coordinates tag
    writer->writeEndElement(); // Close LineString tag
    if (needs_multigeometry) {
      writer->writeEndElement(); // Close MultiGeometry tag
    }
    writer->writeEndElement(); // Close Placemark tag
  }

  writer->writeEndElement();  // Close folder tag
}

/*
 * Completely different writer for geocaches.
 */

// Text that's common to all tabs.
void KmlFormat::kml_gc_all_tabs_text(std::string& cdataStr)
{
  // cdataStr.append("<a href=\"http://www.geocaching.com\"><img style=\"float: left; padding: 10px\" src=\"http://www.geocaching.com/images/nav/logo_sub.gif\" /> </a>\n");
  cdataStr.append("<img align=\"right\" src=\"$[gc_icon]\" />\n");
  cdataStr.append("<a href=\"https://www.geocaching.com/seek/cache_details.aspx?wp=$[gc_num]\"><b>$[gc_num]</b></a> <b>$[gc_name]</b> \n");
  cdataStr.append("a $[gc_type],<br />on $[gc_placed] by <a href=\"https://www.geocaching.com/profile?id=$[gc_placer_id\">$[gc_placer]</a><br/>\n");
  cdataStr.append("Difficulty: <img src=\"https://www.geocaching.com/images/stars/$[gc_diff_stars].gif\" alt=\"$[gc_diff]\" width=\"61\" height=\"13\" />\n");
  cdataStr.append("&nbsp;Terrain: <img src=\"https://www.geocaching.com/images/stars/$[gc_terr_stars].gif\" alt=\"$[gc_terr]\" width=\"61\" height=\"13\" /><br />\n");
  cdataStr.append("Size: <img src=\"https://www.geocaching.com/images/icons/container/$[gc_cont_icon].gif\" width=\"45\" height=\"12\" alt=\"$[gc_cont_icon]\"/>&nbsp;($[gc_cont_icon])<br />\n");

}

const gb::string KmlFormat::map_templates[] = {
  R"(<a href="https://www.google.com/maps?q=$[gc_lat],$[gc_lon]" target="_blank">Google Maps</a>)",
  R"(<a href="http://www.geocaching.com/map/default.aspx?lat=$[gc_lat]&lng=$[gc_lon]" target="_blank">Geocaching.com Google Map</a>)",
  R"(<a href="http://www.mytopo.com/maps.cfm?lat=$[gc_lat]&lon=$[gc_lon]&pid=groundspeak" target="_blank">MyTopo Maps</a>)",
  R"(<a href="http://www.mapquest.com/maps/map.adp?searchtype=address&formtype=latlong&latlongtype=decimal&latitude=$[gc_lat]&longitude=$[gc_lon]&zoom=10" target="_blank">MapQuest</a>)",
  R"(<a href="http://www.bing.com/maps/default.aspx?v=2&sp=point.$[gc_lat]$[gc_lon]" target="_blank">Bing Maps</a>)",
  R"(<a href="http://maps.randmcnally.com/#s=screen&lat=$[gc_lat]&lon=$[gc_lon]&zoom=13&loc1=$[gc_lat],$[gc_lon]" target="_blank">Rand McNally</a>)",
  R"(<a href="http://www.opencyclemap.org/?zoom=12&lat=$[gc_lat]&lon=$[gc_lon]" target="_blank">Open Cycle Maps</a>)",
  R"(<a href="http://www.openstreetmap.org/?mlat=$[gc_lat]&mlon=$[gc_lon]&zoom=12" target="_blank">Open Street Maps</a>)",
  nullptr
};

void KmlFormat::kml_gc_make_balloonstyletext() const
{
  std::string cdataStr;

  writer->writeStartElement("BalloonStyle");
  writer->writeStartElement("text");
  cdataStr.append("\n");

  cdataStr.append("<!DOCTYPE html>\n");
  cdataStr.append("<html>\n");
  cdataStr.append("<head>\n");
  cdataStr.append("<link href=\"https://ajax.googleapis.com/ajax/libs/jqueryui/1.12.1/themes/base/jquery-ui.css\" rel=\"stylesheet\" type=\"text/css\"/>\n");
  cdataStr.append("<script src=\"https://ajax.googleapis.com/ajax/libs/jquery/1.12.4/jquery.min.js\"></script>\n");
  cdataStr.append("<script src=\"https://ajax.googleapis.com/ajax/libs/jqueryui/1.12.1/jquery-ui.min.js\"></script>\n");
  cdataStr.append("<script>\n");
  cdataStr.append("$(document).ready(function() {\n");
  cdataStr.append("  $(\"#tabs\").tabs();\n");
  cdataStr.append("});\n");
  cdataStr.append("</script>\n");
  cdataStr.append("</head>\n");

  cdataStr.append("<body>\n");
  cdataStr.append("<div id=\"tabs\">\n");

  // The tabbed menu bar.  Oddly, it has to be on top.
  cdataStr.append("<ul>\n");
  cdataStr.append("  <li><a href=\"#fragment-1\"><span>Description</span></a></li>\n");
  cdataStr.append("  <li><a href=\"#fragment-2\"><span>Logs</span></a></li>\n");
  cdataStr.append("  <li><a href=\"#fragment-3\"><span>Extras</span></a></li>\n");
  cdataStr.append("</ul>\n");
  cdataStr.append("\n");

  cdataStr.append("<div id=\"fragment-1\">\n");
  kml_gc_all_tabs_text(cdataStr);
  cdataStr.append("  <p />$[gc_issues]\n");
  cdataStr.append("  $[gc_short_desc]\n");
  cdataStr.append("  $[gc_long_desc]\n");
  cdataStr.append("</div>\n");

  cdataStr.append("<div id=\"fragment-2\">\n");
  kml_gc_all_tabs_text(cdataStr);
  cdataStr.append("  $[gc_logs]\n");
  cdataStr.append("</div>\n");

  // "Extra" stuff tab.
  cdataStr.append("<div id=\"fragment-3\">\n");
  kml_gc_all_tabs_text(cdataStr);
  cdataStr.append("  <h1>Extra Maps</h1>\n");

  cdataStr.append("  <ul>\n");
  // Fortunately, all the mappy map URLs take lat/longs in the URLs, so
  // the substitution is easy.
  for (int tp = 0; !map_templates[tp].empty(); ++tp) {
    cdataStr.append("    <li>\n");
    cdataStr.append("    ");
    cdataStr.append(map_templates[tp]);
    cdataStr.append("</li>\n");
  }
  cdataStr.append("  <ul>\n");

  cdataStr.append("</div>\n"); //  fragment-3.

  cdataStr.append("</div>\n"); // tabs.
  cdataStr.append("</body>\n");
  cdataStr.append("</html>\n");

  writer->writeCDATA(cdataStr);
  writer->writeEndElement(); // Close text tag
  writer->writeEndElement(); // Close BalloonStyle tag
}

void KmlFormat::kml_gc_make_balloonstyle() const
{
  // For Normal style of gecoaches, scale of label is set to zero
  // to make the label invisible.  On hover (highlight?) enlarge
  // the icon sightly and set the scale of the label to 1 so the
  // label pops.
  // It's unfortunate that we have to repeat so much of the template
  // but KML doesn't have a cascading style-like substance.
  //
  writer->writeStartElement("Style");
  writer->writeAttribute("id", "geocache_n");
  writer->writeStartElement("IconStyle");
  writer->writeTextElement("scale", ".6");
  writer->writeEndElement(); // Close IconStyle tag
  writer->writeStartElement("LabelStyle");
  writer->writeTextElement("scale", "0");
  writer->writeEndElement(); // Close LabelStyle tag
  kml_gc_make_balloonstyletext();
  writer->writeEndElement(); // Close Style tag

  writer->writeStartElement("Style");
  writer->writeAttribute("id", "geocache_h");
  writer->writeStartElement("IconStyle");
  writer->writeTextElement("scale", ".8");
  writer->writeEndElement(); // Close IconStyle tag
  writer->writeStartElement("LabelStyle");
  writer->writeTextElement("scale", "1");
  writer->writeEndElement(); // Close LabelStyle tag
  kml_gc_make_balloonstyletext();
  writer->writeEndElement(); // Close Style tag

  writer->writeStartElement("StyleMap");
  writer->writeAttribute("id", "geocache");

  writer->writeStartElement("Pair");
  writer->writeTextElement("key", "normal");
  writer->writeTextElement("styleUrl", "#geocache_n");
  writer->writeEndElement(); // Close Pair tag

  writer->writeStartElement("Pair");
  writer->writeTextElement("key", "highlight");
  writer->writeTextElement("styleUrl", "#geocache_h");
  writer->writeEndElement(); // Close Pair tag

  writer->writeEndElement(); // Close StyleMap tag
}

std::string KmlFormat::kml_lookup_gc_icon(const Waypoint* waypointp)
{
  const char* icon;
  /* This could be done so much better in C99 with designated
   * initializers...
   */
  switch (waypointp->gc_data->type) {
  case Geocache::type_t::gt_traditional:
    icon = "2.png";
    break;
  case Geocache::type_t::gt_multi:
    icon = "3.png";
    break;
  case Geocache::type_t::gt_virtual:
    icon = "4.png";
    break;
  case Geocache::type_t::gt_letterbox:
    icon = "5.png";
    break;
  case Geocache::type_t::gt_event:
    icon = "6.png";
    break;
  case Geocache::type_t::gt_ape:
    icon = "7.png";
    break;
  case Geocache::type_t::gt_locationless:
    icon = "8.png";
    break; // No unique icon.
  case Geocache::type_t::gt_surprise:
    icon = "8.png";
    break;
  case Geocache::type_t::gt_webcam:
    icon = "11.png";
    break;
  case Geocache::type_t::gt_cito:
    icon = "13.png";
    break;
  case Geocache::type_t::gt_earth:
    icon = "earthcache.png";
    break;
  case Geocache::type_t::gt_mega:
    icon = "453.png";
    break;
  case Geocache::type_t::gt_wherigo:
    icon = "1858.png";
    break;
  default:
    icon = "8.png";
    break;
  }

  return std::format("https://www.geocaching.com/images/kml/{}", icon);
}

const char* KmlFormat::kml_lookup_gc_container(const Waypoint* waypointp)
{
  const char* cont;

  switch (waypointp->gc_data->container) {
  case Geocache::container_t::gc_micro:
    cont="micro";
    break;
  case Geocache::container_t::gc_regular:
    cont="regular";
    break;
  case Geocache::container_t::gc_large:
    cont="large";
    break;
  case Geocache::container_t::gc_small:
    cont="small";
    break;
  case Geocache::container_t::gc_virtual:
    cont="virtual";
    break;
  case Geocache::container_t::gc_other:
    cont="other";
    break;
  default:
    cont="not_chosen";
    break;
  }

  return cont;
}

std::string KmlFormat::kml_gc_mkstar(int rating)
{
  if (rating < 0 || rating > 50 || rating % 5 != 0) {
    gbFatal("Bogus difficulty or terrain rating.\n");
  }

  if (0 == rating % 10) {
    return std::format("stars{}", rating / 10);
  }
  return std::format("stars{}_{}", rating / 10, rating % 10);
}

std::string KmlFormat::kml_geocache_get_logs(const Waypoint* wpt)
{
  std::string r;

  const auto* fs_gpx = reinterpret_cast<fs_xml*>(wpt->fs.FsChainFind(kFsGpx));

  if (!fs_gpx) {
    return r;
  }

  XmlTag* root = fs_gpx->tag;
  XmlTag* curlog = root->xml_findfirst("groundspeak:log");
  while (curlog) {
    // Unless we have a broken GPX input, these logparts
    // branches will always be taken.
    XmlTag* logpart = curlog->xml_findfirst("groundspeak:type");
    if (logpart) {
      r = r + "<p><b>" + logpart->cdata + "</b>";
    }

    logpart = curlog->xml_findfirst("groundspeak:finder");
    if (logpart) {
      r = r + " by " + logpart->cdata;
    }

    logpart = curlog->xml_findfirst("groundspeak:date");
    if (logpart) {
      gb::DateTime t = xml_parse_time(logpart->cdata);
      if (t.isValid()) {
        r += t.date().toString();
      }
    }

    logpart = curlog->xml_findfirst("groundspeak:text");
    if (logpart) {
      r += "<br />";
      r += gb::string(logpart->cdata).toHtmlEscaped();
    }

    r += "</p>";
    curlog = curlog->xml_findnext(root, "groundspeak:log");
  }
  return r;
}

void KmlFormat::kml_write_data_element(const std::string& name, std::string_view value) const
{
  writer->writeStartElement("Data");
  writer->writeAttribute("name", name);
  writer->writeTextElement("value", value);
  writer->writeEndElement(); // Close Data tag
}

void KmlFormat::kml_write_data_element(const std::string& name, const int value) const
{
  writer->writeStartElement("Data");
  writer->writeAttribute("name", name);
  writer->writeTextElement("value", std::to_string(value));
  writer->writeEndElement(); // Close Data tag
}

void KmlFormat::kml_write_data_element(const std::string& name, const double value) const
{
  writer->writeStartElement("Data");
  writer->writeAttribute("name", name);
  writer->writeTextElement("value", std::format("{:.6f}", value));
  writer->writeEndElement(); // Close Data tag
}

void KmlFormat::kml_write_cdata_element(const std::string& name, std::string_view value) const
{
  writer->writeStartElement("Data");
  writer->writeAttribute("name", name);
  writer->writeStartElement("value");
  writer->writeCDATA(value);
  writer->writeEndElement(); // Close value tag
  writer->writeEndElement(); // Close Data tag
}

void KmlFormat::kml_geocache_pr(const Waypoint* waypointp) const
{
  const char* issues = "";

  writer->writeStartElement("Placemark");

  writer->writeStartElement("name");
  if (waypointp->HasUrlLink()) {
    const UrlLink& link = waypointp->GetUrlLink();
    writer->writeCDATA(link.url_link_text_);
  }
  writer->writeEndElement(); // Close name tag

  // Timestamp
  kml_output_timestamp(waypointp);
  std::string date_placed;
  if (waypointp->GetCreationTime().isValid()) {
    date_placed = waypointp->GetCreationTime().toString("%d-%b-%Y");
  }

  writer->writeTextElement("styleUrl", "#geocache");
  writer->writeStartElement("Style");
  writer->writeStartElement("IconStyle");
  writer->writeStartElement("Icon");
  std::string is = kml_lookup_gc_icon(waypointp);
  writer->writeTextElement("href", is);
  writer->writeEndElement(); // Close Icon tag
  writer->writeEndElement(); // Close IconStyle tag
  writer->writeEndElement(); // Close Style tag

  writer->writeStartElement("ExtendedData");
  if (!waypointp->shortname.empty()) {
    kml_write_data_element("gc_num", waypointp->shortname);
  }

  if (waypointp->HasUrlLink()) {
    const UrlLink& link = waypointp->GetUrlLink();
    kml_write_data_element("gc_name", link.url_link_text_);
  }

  if (!waypointp->gc_data->placer.empty()) {
    kml_write_data_element("gc_placer", waypointp->gc_data->placer);
  }

  kml_write_data_element("gc_placer_id", waypointp->gc_data->placer_id);
  kml_write_data_element("gc_placed", date_placed);

  kml_write_data_element("gc_diff_stars", kml_gc_mkstar(waypointp->gc_data->diff));
  kml_write_data_element("gc_terr_stars", kml_gc_mkstar(waypointp->gc_data->terr));

  kml_write_data_element("gc_cont_icon", kml_lookup_gc_container(waypointp));

  // Highlight any issues with the cache, such as temp unavail
  // or archived.
  if (waypointp->gc_data->is_archived == Geocache::status_t::gs_true) {
    issues = "&lt;font color=\"red\"&gt;This cache has been archived.&lt;/font&gt;&lt;br/&gt;\n";
  } else if (waypointp->gc_data->is_available == Geocache::status_t::gs_false) {
    issues = "&lt;font color=\"red\"&gt;This cache is temporarily unavailable.&lt;/font&gt;&lt;br/&gt;\n";
  }
  kml_write_data_element("gc_issues", issues);

  kml_write_data_element("gc_lat", waypointp->latitude);
  kml_write_data_element("gc_lon", waypointp->longitude);

  kml_write_data_element("gc_type", waypointp->gc_data->get_type());
  kml_write_data_element("gc_icon", is);
  kml_write_cdata_element("gc_short_desc", waypointp->gc_data->desc_short.utf_string);
  kml_write_cdata_element("gc_long_desc", waypointp->gc_data->desc_long.utf_string);
  std::string logs = kml_geocache_get_logs(waypointp);
  kml_write_cdata_element("gc_logs", logs);

  writer->writeEndElement(); // Close ExtendedData tag

  // Location
  writer->writeStartElement("Point");
  kml_write_coordinates(waypointp);

  writer->writeEndElement(); // Close Point tag
  writer->writeEndElement(); // Close Placemark tag
}

/*
 * WAYPOINTS
 */

void KmlFormat::kml_waypt_pr(const Waypoint* waypointp) const
{
  std::string_view icon;

  if (waypointp->gc_data->diff && waypointp->gc_data->terr) {
    kml_geocache_pr(waypointp);
    return;
  }

  writer->writeStartElement("Placemark");

  writer->writeOptionalTextElement("name", waypointp->shortname);

  // Description
  if (waypointp->HasUrlLink()) {
    writer->writeEmptyElement("snippet");
    const UrlLink& link = waypointp->GetUrlLink();
    if (!link.url_link_text_.empty()) {
      writer->writeStartElement("description");
      writer->writeCDATA(std::format("<a href=\"{}\">{}</a>", link.url_, link.url_link_text_));
      writer->writeEndElement(); // Close description tag
    } else {
      writer->writeTextElement("description", link.url_);
    }
  } else {
    if (waypointp->shortname != waypointp->description) {
      writer->writeOptionalTextElement("description", waypointp->description);
    }
  }

  // Timestamp
  kml_output_timestamp(waypointp);

  // Icon - but only if it looks like a URL.
  icon = opt_deficon ? opt_deficon.get_view() : std::string_view(waypointp->icon_descr);
  if (icon.find("://") != std::string_view::npos) {
    writer->writeStartElement("Style");
    writer->writeStartElement("IconStyle");
    writer->writeStartElement("Icon");
    writer->writeTextElement("href", icon);
    writer->writeEndElement(); // Close Icon tag
    writer->writeEndElement(); // Close IconStyle tag
    writer->writeEndElement(); // Close Style tag
  } else {
    writer->writeTextElement("styleUrl", "#waypoint");
  }

  // Location
  writer->writeStartElement("Point");
  kml_output_positioning(false);
  kml_write_coordinates(waypointp);
  writer->writeEndElement(); // Close Point tag

  writer->writeEndElement(); // Close Placemark tag
}

/*
 * TRACKPOINTS
 */

void KmlFormat::kml_track_hdr(const route_head* header) const
{
  computed_trkdata td = track_recompute(header);
  if (!header->rte_waypt_empty() && (export_lines || export_points)) {
    kml_output_header(header, &td);
  }
}

void KmlFormat::kml_track_disp(const Waypoint* waypointp) const
{
  kml_output_point(waypointp, kmlpt_track);
}

void KmlFormat::kml_track_tlr(const route_head* header)
{
  if (!header->rte_waypt_empty() && (export_lines || export_points)) {
    kml_output_tailer(header);
  }
}

/*
 * New for 2010, Earth adds "MultiTrack" as an extension.
 * Unlike every other format, we do the bulk of the work in the header
 * callback as we have to make multiple passes over the track queues.
 */

void KmlFormat::kml_mt_simple_array(const route_head* header,
                                    const gb::string& name,
                                    wp_field member) const
{
  writer->writeStartElement("gx:SimpleArrayData");
  writer->writeAttribute("name", name);
  if (global_opts.debug_level >= 3) {
    Debug() << "New KML SimpleArray:" << name;
  }
  for (const Waypoint* wpt : header->waypoint_list) {
    const auto* fs_igc = reinterpret_cast<igc_fsdata*>(wpt->fs.FsChainFind(kFsIGC));
    switch (member) {
    case wp_field::power:
      writer->writeTextElement("gx:value", wpt->power?
                               std::format("{:.1f}", wpt->power) : "");
      break;
    case wp_field::cadence:
      writer->writeTextElement("gx:value", wpt->cadence?
                               std::to_string(wpt->cadence) : "");
      break;
    case wp_field::depth:
      writer->writeTextElement("gx:value", wpt->depth_has_value()?
                               std::format("{:.1f}", wpt->depth_value()) : "");
      break;
    case wp_field::heartrate:
      writer->writeTextElement("gx:value", wpt->heartrate?
                               std::to_string(wpt->heartrate) : "");
      break;
    case wp_field::temperature:
      writer->writeTextElement("gx:value", wpt->temperature_has_value()?
                               std::format("{:.1f}", wpt->temperature_value()) : "");
      break;
    case wp_field::sat:
      writer->writeTextElement("gx:value", wpt->sat >= 0?
                               std::to_string(wpt->sat) : "");
      break;
    case wp_field::igc_enl:
    case wp_field::igc_tas:
    case wp_field::igc_vat:
    case wp_field::igc_oat:
    case wp_field::igc_trt:
    case wp_field::igc_gsp:
    case wp_field::igc_fxa:
    case wp_field::igc_gfo:
    case wp_field::igc_siu:
    case wp_field::igc_acz:
      if (fs_igc && fs_igc->get_value(member).has_value()) {
        double value = fs_igc->get_value(member).value();
        if (global_opts.debug_level >= 6) {
          Debug() << "Writing KML SimpleArray data:" << name << "of" << value;
        }
        writer->writeTextElement("gx:value", std::format("{}", value));
        // No igc_fsdata present, but we still need to write out the SimpleArray.
        // This can happen when merging tracks with different sets of IGC extensions.
      } else {
        if (global_opts.debug_level >= 7) {
          Debug() << "Writing empty KML SimpleArray data for" << name;
        }
        writer->writeTextElement("gx:value", "");
      }
      break;
    default:
      gbFatal("Bad member type\n");
    }
  }
  writer->writeEndElement(); // Close SimpleArrayData tag
}

// True if at least two points in the track have timestamps.
bool KmlFormat::track_has_time(const route_head* header)
{
  int points_with_time = 0;
  for (const Waypoint* tpt : header->waypoint_list) {
    if (tpt->GetCreationTime().isValid()) {
      points_with_time++;
      if (points_with_time >= 2) {
        return true;
      }
    }
  }
  return false;
}

// Simulate a track_disp_all callback sequence for a single track.
void KmlFormat::write_as_linestring(const route_head* header)
{
  kml_track_hdr(header);
  for (const Waypoint* tpt : header->waypoint_list) {
    kml_track_disp(tpt);
  }
  kml_track_tlr(header);

}

void KmlFormat::kml_accumulate_track_traits(const route_head* rte)
{
  track_trait_t track_traits;

  for (const Waypoint* tpt : rte->waypoint_list) {
    const auto* fs_igc = reinterpret_cast<igc_fsdata*>(tpt->fs.FsChainFind(kFsIGC));

    // Capture interesting traits to see if we need to do an ExtendedData
    // section later.
    if (tpt->cadence) {
      track_traits[static_cast<int>(wp_field::cadence)] = true;
    }
    if (tpt->depth_has_value()) {
      track_traits[static_cast<int>(wp_field::depth)] = true;
    }
    if (tpt->heartrate) {
      track_traits[static_cast<int>(wp_field::heartrate)] = true;
    }
    if (tpt->temperature_has_value()) {
      track_traits[static_cast<int>(wp_field::temperature)] = true;
    }
    if (tpt->power) {
      track_traits[static_cast<int>(wp_field::power)] = true;
    }
    // # of satellites can legitimately be zero, so -1 means no data in this case
    if (tpt->sat >= 0) {
      track_traits[static_cast<int>(wp_field::sat)] = true;
    }
    if (fs_igc) {
      if (fs_igc->enl.has_value()) {
        track_traits[static_cast<int>(wp_field::igc_enl)] = true;
      }
      if (fs_igc->tas.has_value()) {
        track_traits[static_cast<int>(wp_field::igc_tas)] = true;
      }
      if (fs_igc->oat.has_value()) {
        track_traits[static_cast<int>(wp_field::igc_oat)] = true;
      }
      if (fs_igc->vat.has_value()) {
        track_traits[static_cast<int>(wp_field::igc_vat)] = true;
      }
      if (fs_igc->gsp.has_value()) {
        track_traits[static_cast<int>(wp_field::igc_gsp)] = true;
      }
      if (fs_igc->fxa.has_value()) {
        track_traits[static_cast<int>(wp_field::igc_fxa)] = true;
      }
      if (fs_igc->gfo.has_value()) {
        track_traits[static_cast<int>(wp_field::igc_gfo)] = true;
      }
      if (fs_igc->acz.has_value()) {
        track_traits[static_cast<int>(wp_field::igc_acz)] = true;
      }
      if (fs_igc->siu.has_value()) {
        track_traits[static_cast<int>(wp_field::igc_siu)] = true;
      }
      if (fs_igc->trt.has_value()) {
        track_traits[static_cast<int>(wp_field::igc_trt)] = true;
      }
    }
  }

  // For dual source fields give priority to igc.
  if (track_traits[static_cast<int>(wp_field::igc_oat)]) {
    track_traits[static_cast<int>(wp_field::temperature)] = false;
  }
  if (track_traits[static_cast<int>(wp_field::igc_siu)]) {
    track_traits[static_cast<int>(wp_field::sat)] = false;
  }

  // When doing real time positioning we may already have been here.
  // If so, replace the previous value corresponding to the key.
  // If not, insert a new key value pair.
  kml_track_traits_hash[rte] = track_traits;
  kml_track_traits |= track_traits;
}

void KmlFormat::kml_mt_hdr(const route_head* header)
{
  // This logic is kind of inside-out for GPSBabel.  If a track doesn't
  // have enough interesting timestamps, just write it as a LineString.
  if (!track_has_time(header)) {
    write_as_linestring(header);
    return;
  }

  writer->writeStartElement("Placemark");
  writer->writeOptionalTextElement("name", header->rte_name);
  writer->writeTextElement("styleUrl", "#multiTrack");
  writer->writeStartElement("gx:Track");
  kml_output_positioning(false);

  for (const Waypoint* tpt : header->waypoint_list) {

    gb::string time_string = tpt->CreationTimeXML();
    if (!time_string.empty()) {
      writer->writeTextElement("when", time_string);
    } else {
      writer->writeStartElement("when");
      writer->writeEndElement(); // Close when tag
    }
  }

  // TODO: How to handle clamped, floating, extruded, etc.?
  for (const Waypoint* tpt : header->waypoint_list) {

    if (kml_altitude_known(tpt)) {
      writer->writeTextElement("gx:coord", std::format("{:.{}f} {:.{}f} {:.2f}",
        tpt->longitude, precision, tpt->latitude, precision, tpt->altitude));
    } else {
      writer->writeTextElement("gx:coord", std::format("{:.{}f} {:.{}f}",
        tpt->longitude, precision, tpt->latitude, precision));
    }
  }


  auto it = kml_track_traits_hash.find(header);
  auto track_traits = (it != kml_track_traits_hash.end()) ? it->second : track_trait_t{};
  if (track_traits.any()) {
    writer->writeStartElement("ExtendedData");
    writer->writeStartElement("SchemaData");
    writer->writeAttribute("schemaUrl", "#schema");

    for (const auto& flddef : mt_fields_def) {
      if (track_traits[static_cast<int>(flddef.id)]) {
        kml_mt_simple_array(header, flddef.name, flddef.id);
      }
    }

    writer->writeEndElement(); // Close SchemaData tag
    writer->writeEndElement(); // Close ExtendedData tag
  }
}

void KmlFormat::kml_mt_tlr(const route_head* header) const
{
  if (track_has_time(header)) {
    writer->writeEndElement(); // Close gx:Track tag
    writer->writeEndElement(); // Close Placemark tag
  }
}

/*
 * ROUTES
 */

void KmlFormat::kml_route_hdr(const route_head* header) const
{
  kml_output_header(header, nullptr);
}

void KmlFormat::kml_route_disp(const Waypoint* waypointp) const
{
  kml_output_point(waypointp, kmlpt_route);
}

void KmlFormat::kml_route_tlr(const route_head* header)
{
  kml_output_tailer(header);
}

// For Earth 5.0 and later, we write a LookAt that encompasses
// the bounding box of our entire data set and set the event times
// to include all our data.
void KmlFormat::kml_write_AbstractView()
{
  // Make a pass through all the points to find the bounds.
  auto kml_add_to_bounds_lambda = [this](const Waypoint* waypointp)->void {
    kml_add_to_bounds(waypointp);
  };
  if (waypt_count()) {
    waypt_disp_all(kml_add_to_bounds_lambda);
  }
  if (track_waypt_count())  {
    track_disp_all(nullptr, nullptr, kml_add_to_bounds_lambda);
  }
  if (route_waypt_count()) {
    route_disp_all(nullptr, nullptr, kml_add_to_bounds_lambda);
  }

  writer->writeStartElement("LookAt");

  if (kml_time_min.isValid() || kml_time_max.isValid()) {
    writer->writeStartElement("gx:TimeSpan");
    if (kml_time_min.isValid()) {
      writer->writeTextElement("begin", kml_time_min.toPrettyString());
    }
    if (kml_time_max.isValid()) {
      // In realtime tracking mode, we fudge the end time by a few minutes
      // to ensure that the freshest data (our current location) is contained
      // within the timespan.   Earth's time may not match the GPS because
      // we may not be running NTP, plus it's polling a file (sigh) to read
      // the network position.  So we shove the end of the timespan out to
      // ensure the right edge of that time slider includes us.
      //
      gb::DateTime time_max = realtime_positioning ? kml_time_max.addSecs(600)
                                    : kml_time_max;
      writer->writeTextElement("end", time_max.toPrettyString());
    }
    writer->writeEndElement(); // Close gx:TimeSpan tag
  }

// If our BB spans the antemeridian, flip sign on one.
// This doesn't make our BB optimal, but it at least prevents us from
// zooming to the wrong hemisphere.
  if (kml_bounds.min_lon * kml_bounds.max_lon < 0) {
    kml_bounds.min_lon = -kml_bounds.max_lon;
  }

  writer->writeTextElement("longitude", std::format("{:.{}f}", (kml_bounds.min_lon + kml_bounds.max_lon) / 2, precision));
  writer->writeTextElement("latitude", std::format("{:.{}f}", (kml_bounds.min_lat + kml_bounds.max_lat) / 2, precision));

  // It turns out the length of the diagonal of the bounding box gives us a
  // reasonable guess for setting the camera altitude.
  double bb_size = gcgeodist(kml_bounds.min_lat, kml_bounds.min_lon,
                             kml_bounds.max_lat, kml_bounds.max_lon);
  // Clamp bottom zoom level.  Otherwise, a single point zooms to grass.
  if (bb_size < 1000) {
    bb_size = 1000;
  }
  writer->writeTextElement("range", std::format("{:.6f}", bb_size * 1.3));

  writer->writeEndElement(); // Close LookAt tag
}


void KmlFormat::kml_mt_array_schema(const gb::string& field_name,
                                    const gb::string& display_name,
                                    const gb::string& type) const
{
  writer->writeStartElement("gx:SimpleArrayField");
  writer->writeAttribute(gb::string("name"), field_name);
  writer->writeAttribute(gb::string("type"), type);
  writer->writeTextElement(gb::string("displayName"), display_name);
  writer->writeEndElement(); // Close gx:SimpleArrayField tag
}

void KmlFormat::write()
{
  // Parse options
  export_lines = opt_export_lines;
  export_points = opt_export_points;
  export_track = opt_export_track;
  floating = opt_floating;
  extrude = opt_extrude;
  trackdata = opt_trackdata;
  trackdirection = opt_trackdirection;
  line_width = opt_line_width.get_result();
  precision = opt_precision.get_result();

  writer->writeStartDocument();

  writer->setAutoFormatting(true);

  writer->writeStartElement("kml");
  writer->writeAttribute("xmlns", "http://www.opengis.net/kml/2.2");
  writer->writeAttribute("xmlns:gx", "http://www.google.com/kml/ext/2.2");

  writer->writeStartElement("Document");

  if (realtime_positioning) {
    writer->writeTextElement("name", "GPS position");
  } else {
    writer->writeTextElement("name", "GPS device");
  }

  if (!gpsbabel_testmode()) {
    writer->writeTextElement("snippet", std::format("Created {}", current_time().toPrettyString()));
  }

  kml_write_AbstractView();

  // Style settings for bitmaps
  if (route_waypt_count()) {
    kml_write_bitmap_style(kmlpt_route, ICON_RTE, "");
  }

  if (track_waypt_count()) {
    if (trackdirection) {
      kml_write_bitmap_style(kmlpt_other, ICON_TRK, "track-none");
      for (int i = 0; i < 16; ++i) {
        kml_write_bitmap_style(kmlpt_other, std::format(ICON_BASE "track-directional/track-{}.png", i), std::format("track-{}", i));
      }
    } else {
      kml_write_bitmap_style(kmlpt_track, ICON_TRK, "");
    }
    if (export_track)
      kml_write_bitmap_style(kmlpt_multitrack, ICON_MULTI_TRK,
                             "track-none");
  }

  kml_write_bitmap_style(kmlpt_waypoint, ICON_WPT, "");

  if (track_waypt_count() || route_waypt_count()) {
    writer->writeStartElement("Style");
    writer->writeAttribute("id", "lineStyle");
    kml_output_linestyle(opt_line_color, line_width);
    writer->writeEndElement(); // Close Style tag
  }

  bool has_geocaches = false;
  auto kml_accumulate_wpt_traits_lambda = [&has_geocaches](const Waypoint* wpt)->void {
    has_geocaches |= (wpt->gc_data->diff && wpt->gc_data->terr);
  };
  waypt_disp_all(kml_accumulate_wpt_traits_lambda);

  if (has_geocaches) {
    kml_gc_make_balloonstyle();
  }

  if (export_track) {
    kml_track_traits.reset();
    kml_track_traits_hash.clear();
    auto kml_accumulate_track_traits_lambda = [this](const route_head* rte)->void {
      kml_accumulate_track_traits(rte);
    };
    track_disp_all(kml_accumulate_track_traits_lambda, nullptr, nullptr);

    if (kml_track_traits.any()) {
      writer->writeStartElement("Schema");
      writer->writeAttribute("id", "schema");

      for (const auto& flddef : mt_fields_def) {
        if (kml_track_traits[static_cast<int>(flddef.id)]) {
          kml_mt_array_schema(flddef.name, flddef.displayName, flddef.type);
        }
      }
      writer->writeEndElement(); // Close Schema tag
    }
  }

  if (waypt_count()) {
    if (!realtime_positioning) {
      writer->writeStartElement("Folder");
      writer->writeTextElement("name", "Waypoints");
    }

    auto kml_waypt_pr_lambda = [this](const Waypoint* waypointp)->void {
      kml_waypt_pr(waypointp);
    };
    waypt_disp_all(kml_waypt_pr_lambda);

    if (!realtime_positioning) {
      writer->writeEndElement(); // Close Folder tag
    }
  }

  // Output trackpoints
  if (track_waypt_count()) {
    if (!realtime_positioning) {
      writer->writeStartElement("Folder");
      writer->writeTextElement("name", "Tracks");
    }

    kml_init_color_sequencer(track_count());
    if (export_track) {
      auto kml_mt_hdr_lambda = [this](const route_head* rte)->void {
        kml_mt_hdr(rte);
      };
      auto kml_mt_tlr_lambda = [this](const route_head* rte)->void {
        kml_mt_tlr(rte);
      };
      track_disp_all(kml_mt_hdr_lambda, kml_mt_tlr_lambda, nullptr);
    }

    auto kml_track_hdr_lambda = [this](const route_head* rte)->void {
      kml_track_hdr(rte);
    };
    auto kml_track_tlr_lambda = [this](const route_head* rte)->void {
      kml_track_tlr(rte);
    };
    auto kml_track_disp_lambda = [this](const Waypoint* waypointp)->void {
      kml_track_disp(waypointp);
    };
    track_disp_all(kml_track_hdr_lambda, kml_track_tlr_lambda,
                   kml_track_disp_lambda);

    if (!realtime_positioning) {
      writer->writeEndElement(); // Close Folder tag
    }
  }

  // Output routes
  if (route_waypt_count()) {
    if (!realtime_positioning) {
      writer->writeStartElement("Folder");
      writer->writeTextElement("name", "Routes");

      kml_init_color_sequencer(route_count());
      auto kml_route_hdr_lambda = [this](const route_head* rte)->void {
        kml_route_hdr(rte);
      };
      auto kml_route_tlr_lambda = [this](const route_head* rte)->void {
        kml_route_tlr(rte);
      };
      auto kml_route_disp_lambda = [this](const Waypoint* waypointp)->void {
        kml_route_disp(waypointp);
      };
      route_disp_all(kml_route_hdr_lambda,
                     kml_route_tlr_lambda, kml_route_disp_lambda);
      writer->writeEndElement(); // Close Folder tag
    }
  }

  writer->writeEndElement(); // Close Document tag.
  writer->writeEndElement(); // Close kml tag.
}

/*
 * This depends on the table being sorted correctly.
 */
gb::string KmlFormat::kml_get_posn_icon(int freshness)
{
  struct kml_tracking_icon {
    int freshness;
    gb::string icon;
  };
  static const std::vector<kml_tracking_icon> kml_tracking_icons = {
    { 60, ICON_BASE "youarehere-60.png" }, // Red
    { 30, ICON_BASE "youarehere-30.png" }, // Yellow
    { 0,  ICON_BASE "youarehere-0.png" }, // Green
  };

  for (const auto& entry : kml_tracking_icons) {
    if (freshness >= entry.freshness) {
      return entry.icon;
    }
  }
  return ICON_NOSAT;
}

void KmlFormat::wr_position(Waypoint* wpt)
{
  static gb::DateTime last_valid_fix;

  wr_init(posnfilenametmp.native());

  if (!posn_trk_head) {
    posn_trk_head = new route_head;
    posn_trk_head->rte_name = "Track";
    track_add_head(posn_trk_head);
  }

  if (!last_valid_fix.isValid()) {
    last_valid_fix = current_time();
  }

  /* We want our waypoint to have a name, but not our trackpoint */
  if (wpt->shortname.empty()) {
    if (wpt->fix == fix_none) {
      wpt->shortname = "ESTIMATED Position";
    } else {
      wpt->shortname = "Position";
    }
  }

  switch (wpt->fix) {
  case fix_none:
    wpt->shortname = "ESTIMATED Position";
    break;
  case fix_unknown:
    break;
  default:
    last_valid_fix = wpt->GetCreationTime();
  }

  wpt->icon_descr = kml_get_posn_icon(last_valid_fix.secsTo(wpt->GetCreationTime()));


  /* In order to avoid clutter while we're sitting still, don't add
     track points if we've not moved a minimum distance from the
     beginning of our accumulated track. */
  if (posn_trk_head->waypoint_list.empty()) {
    track_add_wpt(posn_trk_head, new Waypoint(*wpt));
  } else {
    Waypoint* newest_posn= posn_trk_head->waypoint_list.back();

    if (radtometers(gcdist(wpt->position(), newest_posn->position())) > 50) {
      track_add_wpt(posn_trk_head, new Waypoint(*wpt));
    } else {
      /* If we haven't move more than our threshold, pretend
       * we didn't move at  all to prevent Earth from jittering
       * the zoom levels on us.
       */
      wpt->latitude = newest_posn->latitude;
      wpt->longitude = newest_posn->longitude;
    }
  }

  waypt_add(wpt);
  write();
  waypt_del(wpt);

  /*
   * If we are keeping only a recent subset of the trail, trim the
   * head here.
   */
  while (max_position_points &&
         (posn_trk_head->rte_waypt_ct() >= max_position_points)) {
    Waypoint* tonuke = posn_trk_head->waypoint_list.front();
    track_del_wpt(posn_trk_head, tonuke);
  }

  wr_deinit();
}

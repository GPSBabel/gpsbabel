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
#ifndef KML_H_INCLUDED_
#define KML_H_INCLUDED_

#include <bitset>                      // for bitset
#include <filesystem>
#include <tuple>                       // for tuple, make_tuple, tie
#include <unordered_map>

#include <vector>                     // for std::vector

#include "defs.h"
#include "format.h"
#include "option.h"                    // for OptionBool, OptionString
#include "src/core/file.h"             // for File
#include "src/core/xmlstreamwriter.h"  // for XmlStreamWriter
#include "units.h"                     // for UnitsFormatter
#include "xmlgeneric.h"                // for cb_cdata, cb_end, cb_start, xg_callback, xg_cb_type, xml_deinit, xml_ignore_tags, xml_init, xml_read, xg_tag_mapping


class KmlFormat : public Format
{
public:
  std::vector<arglist_t>* get_args() override
  {
    return &kml_args;
  }

  ff_type get_type() const override
  {
    return ff_type_file;
  }

  std::vector<ff_cap> get_cap() const override
  {
    return FF_CAP_RW_ALL;
  }

  void rd_init(std::string_view fname) override;
  void read() override;
  void rd_deinit() override;
  void wr_init(std::string_view fname) override;
  void write() override;
  void wr_deinit() override;
  void wr_position_init(std::string_view fname) override;
  void wr_position(Waypoint* wpt) override;
  void wr_position_deinit() override;

// Helper to write gx:SimpleList, iterating over a route queue and writing out.

  enum class wp_field {
    cadence = 0,
    depth,
    heartrate,
    temperature,
    power,
    sat,
    igc_enl,  // Engine Noise Level
    igc_tas,  // True Airspeed
    igc_vat,  // Compensated variometer (total energy)
    igc_oat,  // Outside Air Temperature
    igc_trt,  // True Track
    igc_gsp,  // Ground Speed
    igc_fxa,  // Fix Accuracy
    igc_gfo,  // G Force
    igc_siu,  // Satellites In Use
    igc_acz,  // Z Acceleration
  };
  static constexpr int number_wp_fields = static_cast<int>(wp_field::igc_acz) + 1;

private:
  /* Types */

  enum kml_point_type {
    kmlpt_unknown,
    kmlpt_waypoint,
    kmlpt_track,
    kmlpt_route,
    kmlpt_multitrack,
    kmlpt_other
  };

  struct mt_field_t {
    wp_field id;
    const gb::string name;
    const gb::string displayName;
    const gb::string type;
  };

  using track_trait_t = std::bitset<number_wp_fields>;

  /* Constants */
  static constexpr const char* default_precision = "6";
  static constexpr int kml_color_limit = 204;	/* allowed range [0,255] */

  /* Member Functions */

  void kml_init_color_sequencer(int steps_per_rev);
  static constexpr int kml_bgr_to_color(int blue, int green, int red)
  {
    return (blue)<<16 | (green)<<8 | (red);
  }
  void kml_step_color();
  void wpt_s(const gb::string& args, const gpsbabel::XmlStreamAttributes& attrs);
  void wpt_e(const gb::string& args, const gpsbabel::XmlStreamAttributes& attrs);
  void wpt_name(const gb::string& args, const gpsbabel::XmlStreamAttributes& attrs);
  void wpt_desc(const gb::string& args, const gpsbabel::XmlStreamAttributes& attrs);
  void wpt_coord(const gb::string& args, const gpsbabel::XmlStreamAttributes& attrs);
  void wpt_icon(const gb::string& args, const gpsbabel::XmlStreamAttributes& attrs);
  void trk_coord(const gb::string& args, const gpsbabel::XmlStreamAttributes& attrs);
  void wpt_time(const gb::string& args, const gpsbabel::XmlStreamAttributes& attrs);
  void wpt_ts_begin(const gb::string& args, const gpsbabel::XmlStreamAttributes& attrs);
  void wpt_ts_end(const gb::string& args, const gpsbabel::XmlStreamAttributes& attrs);
  void gx_trk_s(const gb::string& args, const gpsbabel::XmlStreamAttributes& attrs);
  void gx_trk_e(const gb::string& args, const gpsbabel::XmlStreamAttributes& attrs);
  void gx_trk_when(const gb::string& args, const gpsbabel::XmlStreamAttributes& attrs);
  void gx_trk_coord(const gb::string& args, const gpsbabel::XmlStreamAttributes& attrs);
  void kml_output_linestyle(std::string_view color, int width) const;
  void kml_write_bitmap_style_(std::string_view style, std::string_view bitmap, bool highlighted, bool force_heading) const;
  void kml_write_bitmap_style(kml_point_type pt_type, std::string_view bitmap, std::string_view customstyle) const;
  void kml_output_timestamp(const Waypoint* waypointp) const;
  static void kml_td(gpsbabel::XmlStreamWriter& hwriter, std::string_view boldData, std::string_view data);
  static void kml_td(gpsbabel::XmlStreamWriter& hwriter, std::string_view data);
  void kml_output_trkdescription(const route_head* header, const computed_trkdata* td) const;
  void kml_output_header(const route_head* header, const computed_trkdata* td) const;
  static bool kml_altitude_known(const Waypoint* waypoint);
  void kml_write_coordinates(const Waypoint* waypointp) const;
  void kml_output_lookat(const Waypoint* waypointp) const;
  void kml_output_positioning(bool tessellate) const;
  void kml_output_description(const Waypoint* pt) const;
  void kml_recompute_time_bounds(const Waypoint* waypointp);
  void kml_add_to_bounds(const Waypoint* waypointp);
  void kml_output_point(const Waypoint* waypointp, kml_point_type pt_type) const;
  void kml_output_tailer(const route_head* header);
  static void kml_gc_all_tabs_text(std::string& cdataStr);
  void kml_gc_make_balloonstyletext() const;
  void kml_gc_make_balloonstyle() const;
  static std::string kml_lookup_gc_icon(const Waypoint* waypointp);
  static const char* kml_lookup_gc_container(const Waypoint* waypointp);
  static std::string kml_gc_mkstar(int rating);
  static std::string kml_geocache_get_logs(const Waypoint* wpt);
  void kml_write_data_element(const std::string& name, std::string_view value) const;
  void kml_write_data_element(const std::string& name, int value) const;
  void kml_write_data_element(const std::string& name, double value) const;
  void kml_write_cdata_element(const std::string& name, std::string_view value) const;
  void kml_geocache_pr(const Waypoint* waypointp) const;
  void kml_waypt_pr(const Waypoint* waypointp) const;
  void kml_track_hdr(const route_head* header) const;
  void kml_track_disp(const Waypoint* waypointp) const;
  void kml_track_tlr(const route_head* header);
  void kml_mt_simple_array(const route_head* header, const gb::string& name, wp_field member) const;
  static bool track_has_time(const route_head* header);
  void write_as_linestring(const route_head* header);
  void kml_accumulate_track_traits(const route_head* rte);
  void kml_mt_hdr(const route_head* header);
  void kml_mt_tlr(const route_head* header) const;
  void kml_route_hdr(const route_head* header) const;
  void kml_route_disp(const Waypoint* waypointp) const;
  void kml_route_tlr(const route_head* header);
  void kml_write_AbstractView();
  void kml_mt_array_schema(const gb::string& field_name, const gb::string& display_name, const gb::string& type) const;
  static gb::string kml_get_posn_icon(int freshness);

  /* Data Members */

  static const std::vector<const char*> kml_tags_to_ignore;
  static const std::vector<const char*> kml_tags_to_skip;
  static const std::vector<mt_field_t> mt_fields_def;
  track_trait_t kml_track_traits;
  std::unordered_map<const route_head*, track_trait_t> kml_track_traits_hash;

  // options
  OptionString opt_deficon;
  OptionBool opt_export_lines;
  OptionBool opt_export_points;
  OptionBool opt_export_track;
  OptionInt opt_line_width;
  OptionString opt_line_color;
  OptionBool opt_floating;
  OptionBool opt_extrude;
  OptionBool opt_trackdata;
  OptionBool opt_trackdirection;
  OptionString opt_units;
  OptionBool opt_labels;
  OptionInt opt_max_position_points;
  OptionDouble opt_rotate_colors;
  OptionInt opt_precision;

  bool export_lines{};
  bool export_points{};
  bool export_track{};
  bool floating{};
  bool extrude{};
  bool trackdata{};
  bool trackdirection{};
  int max_position_points{};
  int line_width{};
  int precision{};

  Waypoint* wpt_tmp{nullptr};
  bool wpt_tmp_queued{false};
  std::filesystem::path posnfilename;
  std::filesystem::path posnfilenametmp;

  route_head* gx_trk_head{nullptr};
  std::vector<gb::DateTime>* gx_trk_times{nullptr};
  std::vector<std::tuple<int, double, double, double>>* gx_trk_coords{nullptr};

  UnitsFormatter* unitsformatter{nullptr};
  gpsbabel::File* oqfile{nullptr};
  gpsbabel::XmlStreamWriter* writer{nullptr};

  bool realtime_positioning{};
  bounds kml_bounds{};
  gb::DateTime kml_time_max;
  gb::DateTime kml_time_min;

  std::vector<arglist_t> kml_args = {
    { .argstring = "deficon", .argval = &opt_deficon, .helpstring = "Default icon name", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "lines", .argval = &opt_export_lines, .helpstring = "Export linestrings for tracks and routes", .defaultvalue = "1", .argtype = ARGTYPE_BOOL },
    { .argstring = "points", .argval = &opt_export_points, .helpstring = "Export placemarks for tracks and routes", .defaultvalue = "1", .argtype = ARGTYPE_BOOL },
    { .argstring = "line_width", .argval = &opt_line_width, .helpstring = "Width of lines, in pixels", .defaultvalue = "6", .argtype = ARGTYPE_INT },
    { .argstring = "line_color", .argval = &opt_line_color, .helpstring = "Line color, specified in hex AABBGGRR", .defaultvalue = "99ffac59", .argtype = ARGTYPE_STRING },
    { .argstring = "floating", .argval = &opt_floating, .helpstring = "Altitudes are absolute and not clamped to ground", .defaultvalue = "0", .argtype = ARGTYPE_BOOL },
    { .argstring = "extrude", .argval = &opt_extrude, .helpstring = "Draw extrusion line from trackpoint to ground", .defaultvalue = "0", .argtype = ARGTYPE_BOOL },
    { .argstring = "track", .argval = &opt_export_track, .helpstring = "Write KML track (default = 0)", .defaultvalue = "0", .argtype = ARGTYPE_BOOL },
    { .argstring = "trackdata", .argval = &opt_trackdata, .helpstring = "Include extended data for trackpoints (default = 1)", .defaultvalue = "1", .argtype = ARGTYPE_BOOL },
    { .argstring = "trackdirection", .argval = &opt_trackdirection, .helpstring = "Indicate direction of travel in track icons (default = 0)", .defaultvalue = "0", .argtype = ARGTYPE_BOOL },
    { .argstring = "units", .argval = &opt_units, .helpstring = "Units used when writing comments ('s'tatute, 'm'etric,' 'n'autical, 'a'viation)", .defaultvalue = "s", .argtype = ARGTYPE_STRING },
    { .argstring = "labels", .argval = &opt_labels, .helpstring = "Display labels on track and routepoints  (default = 1)", .defaultvalue = "1", .argtype = ARGTYPE_BOOL },
    { .argstring = "max_position_points", .argval = &opt_max_position_points, .helpstring = "Retain at most this number of position points  (0 = unlimited)", .defaultvalue = "0", .argtype = ARGTYPE_INT },
    { .argstring = "rotate_colors", .argval = &opt_rotate_colors, .helpstring = "Rotate colors for tracks and routes (default automatic)", .defaultvalue = nullptr, .argtype = ARGTYPE_FLOAT, .minvalue = "0", .maxvalue = "360" },
    { .argstring = "prec", .argval = &opt_precision, .helpstring = "Precision of coordinates, number of decimals", .defaultvalue = default_precision, .argtype = ARGTYPE_INT },
  };

  struct {
    float seq{0.0f};
    float step{0.0f};
    gb_color color;
  } kml_color_sequencer;

  std::vector<XmlGenericReader::xg_fmt_map_entry<KmlFormat>> kml_map = {
    {&KmlFormat::wpt_s, xg_cb_type::cb_start, "/Placemark"},
    {&KmlFormat::wpt_e, xg_cb_type::cb_end, "/Placemark"},
    {&KmlFormat::wpt_name, xg_cb_type::cb_cdata, "/Placemark/name"},
    {&KmlFormat::wpt_desc, xg_cb_type::cb_cdata, "/Placemark/description"},
    {&KmlFormat::wpt_ts_begin, xg_cb_type::cb_cdata,"/Placemark/TimeSpan/begin"},
    {&KmlFormat::wpt_ts_end, xg_cb_type::cb_cdata, "/Placemark/TimeSpan/end"},
    {&KmlFormat::wpt_time, xg_cb_type::cb_cdata, "/Placemark/TimeStamp/when"},
    // Alias for above used in KML 2.0
    {&KmlFormat::wpt_time, xg_cb_type::cb_cdata, "/Placemark/TimeInstant/timePosition"},
    {&KmlFormat::wpt_coord, xg_cb_type::cb_cdata, "/Placemark/(.+/)?Point/coordinates"},
    {&KmlFormat::wpt_icon, xg_cb_type::cb_cdata, "/Placemark/Style/Icon/href"},
    {&KmlFormat::trk_coord, xg_cb_type::cb_cdata, "/Placemark/(.+/)?LineString/coordinates"},
    {&KmlFormat::trk_coord, xg_cb_type::cb_cdata, "/Placemark/(.+)/?LinearRing/coordinates"},
    {&KmlFormat::gx_trk_s, xg_cb_type::cb_start, "/Placemark/(.+/)?gx:Track"},
    {&KmlFormat::gx_trk_e, xg_cb_type::cb_end, "/Placemark/(.+/)?gx:Track"},
    {&KmlFormat::gx_trk_when, xg_cb_type::cb_cdata, "/Placemark/(.+/)?gx:Track/when"},
    {&KmlFormat::gx_trk_coord, xg_cb_type::cb_cdata, "/Placemark/(.+/)?gx:Track/gx:coord"},
    {&KmlFormat::gx_trk_s, xg_cb_type::cb_start, "/Placemark/(.+/)?Track"}, // KML 2.3
    {&KmlFormat::gx_trk_e, xg_cb_type::cb_end, "/Placemark/(.+/)?Track"}, // KML 2.3
    {&KmlFormat::gx_trk_when, xg_cb_type::cb_cdata, "/Placemark/(.+/)?Track/when"}, // KML 2.3
    {&KmlFormat::gx_trk_coord, xg_cb_type::cb_cdata, "/Placemark/(.+/)?Track/coord"}, // KML 2.3
  };
  XmlGenericReader* xml_reader{nullptr};

  // The TimeSpan/begin and TimeSpan/end DateTimes:
  gb::DateTime wpt_timespan_begin, wpt_timespan_end;

  static const gb::string map_templates[];

  route_head* posn_trk_head{nullptr};
};

#endif // KML_H_INCLUDED_

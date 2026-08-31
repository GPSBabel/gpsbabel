/*
	Garmin GPS Database Reader/Writer

	Copyright (C) 2005-2008 Olaf Klein, o.b.klein@gpsbabel.org
	Mainly based on mapsource.c,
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

  A format description obtained from reverse-engineering is at
  https://www.memotech.franken.de/FileFormats/Garmin_MPS_GDB_and_GFI_Format.pdf
*/
#ifndef GDB_H_INCLUDED_
#define GDB_H_INCLUDED_

#include <unordered_map>

#include <QString>          // for QString
#include <QStringView>      // for QStringView
#include <vector>          // for std::vector
#include <QtGlobal>         // for qHash, qHashMulti

#include "defs.h"           // for arglist_t, Waypoint, route_head, ARGTYPE_BOOL, ARGTYPE_INT, ARG_NOMINMAX, bounds, FF_CAP_RW_ALL, ff_cap, ff_type, ff_type_file
#include "format.h"         // for Format
#include "garmin_fs.h"      // for garmin_fs_t
#include "garmin_tables.h"  // for gt_waypt_classes_e
#include "gbfile.h"         // for gbfile
#include "mkshort.h"        // for MakeShort
#include "option.h"         // for OptionBool, OptionString


class GdbFormat : public Format
{
public:
  std::vector<arglist_t>* get_args() override
  {
    return &gdb_args;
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

  /* Types */

  class WptNamePosnKey {
  public:
    WptNamePosnKey(gb::string name, double lt, double ln) : shortname(std::move(name)), lat(lt), lon(ln) {}

    bool operator==(const WptNamePosnKey& rhs) const noexcept
    {
      return (case_ignore_strcmp(shortname, rhs.shortname) == 0) &&
             lat == rhs.lat &&
             lon == rhs.lon;
    }

    gb::string shortname;
    double lat{};
    double lon{};
  };

  struct WptNamePosnKeyHash {
    size_t operator()(const WptNamePosnKey& c) const noexcept
    {
      return qHashMulti(0, QString::fromStdString(c.shortname.toUpper()), c.lat, c.lon);
    }
  };

  using WptNamePosnHash = std::unordered_map<WptNamePosnKey, Waypoint*, WptNamePosnKeyHash>;

  class WptNameKey {
  public:
    WptNameKey(gb::string name) : shortname(std::move(name)) {} /* converting constructor */

    bool operator==(const WptNameKey& rhs) const noexcept
    {
      return case_ignore_strcmp(shortname, rhs.shortname) == 0;
    }

    gb::string shortname;
  };

  struct WptNameKeyHash {
    size_t operator()(const WptNameKey& c) const noexcept
    {
      return qHash(QString::fromStdString(c.shortname.toUpper()), 0);
    }
  };

  using WptNameHash = std::unordered_map<WptNameKey, Waypoint*, WptNameKeyHash>;

private:
  /* Constants */

  static constexpr int kGDBVer1 = 1;
  static constexpr int kGDBVer2 = 2;
  static constexpr int kGDBVer3 = 3;

  static constexpr int kGDBVerUTF8 = kGDBVer3;
  static constexpr int kGDBVerMin = kGDBVer1;
  static constexpr int kGDBVerMax = kGDBVer3;

  static constexpr int kGDBDefIcon = 18;

  static constexpr int kGDBNameBufferLen = 1024;

  /* Member Functions */

  static void gdb_flush_waypt_queue(WptNamePosnHash& Q);
  void disp_summary(const gbfile* f) const;
  QString fread_cstr() const;
  static char* gdb_fread_cstr(gbfile* file_in);
  QString gdb_fread_strlist() const;
  static Waypoint* gdb_find_wayptq(const WptNameHash& Q, const Waypoint* wpt);
  static Waypoint* gdb_find_wayptq(const WptNamePosnHash& Q, const Waypoint* wpt);
  Waypoint* gdb_reader_find_waypt(const Waypoint* wpt, bool exact) const;
  Waypoint* gdb_add_route_waypt(route_head* rte, Waypoint* ref, int wpt_class) const;
  static QString gdb_to_ISO8601_duration(unsigned int seconds);
  void gdb_write_cstr(QStringView a = QStringView()) const;
  void gdb_write_cstr(std::string_view a) const;
  void gdb_write_cstr_list(QStringView str = QStringView()) const;
  void gdb_write_cstr_list(std::string_view str) const;
  void gdb_write_dbl(double value, double def) const;
  void gdb_write_time(int time) const;
  void read_file_header();
  Waypoint* read_waypoint(gt_waypt_classes_e* waypt_class_out);
  route_head* read_route();
  route_head* read_track();
  void reset_short_handle(const char* defname);
  void write_header();
  static void gdb_check_waypt(Waypoint* wpt);
  void write_waypoint(const Waypoint* wpt, const QString& shortname, const garmin_fs_t* gmsd, int icon, int display);
  static void route_compute_bounds(const route_head* rte, bounds* bounds);
  void route_write_bounds(bounds* bounds) const;
  void write_route(const route_head* rte, const QString& rte_name);
  void write_track(const route_head* trk, const QString& trk_name);
  void finalize_item(gbfile* origin, char identifier);
  void write_waypoint_cb(const Waypoint* refpt);
  void write_route_cb(const route_head* rte);
  void write_track_cb(const route_head* trk);

  /* Data Members */

  gbfile* fin{}, *fout{}, *ftmp{};
  int gdb_ver{}, gdb_category{};
  bool gdb_roadbook{};
  bool gdb_hide_wpt{};
  bool gdb_hide_rpt{};

  WptNamePosnHash waypt_nameposn_in_hash;
  WptNameHash waypt_name_in_hash;
  WptNamePosnHash waypt_nameposn_in_hidden_hash;
  WptNameHash waypt_name_in_hidden_hash;
  WptNamePosnHash waypt_nameposn_out_hash;
  MakeShort* short_h{};

  OptionInt gdb_opt_category;
  OptionInt gdb_opt_ver;
  OptionBool gdb_opt_via;
  OptionBool gdb_opt_roadbook;
  OptionInt gdb_opt_bitcategory{false, 0};
  OptionBool gdb_opt_drop_hidden_wpt;

  int waypt_flag{};
  int route_flag{};

  int waypt_ct{};	/* informational: total number of waypoints in/out */
  int waypth_ct{};	/* informational: total number of hidden waypoints in/out */
  int rtept_ct{};	/* informational: total number of route points in/out */
  int trkpt_ct{};	/* informational: total number of track points in/out */
  int rte_ct{};	/* informational: total number of routes in/out */
  int trk_ct{};	/* informational: total number of tracks in/out */

  std::vector<arglist_t> gdb_args = {
    {
      "cat", &gdb_opt_category,
      "Default category on output (1..16)",
      nullptr, ARGTYPE_INT, "1", "16", nullptr
    },
    {
      "bitscategory", &gdb_opt_bitcategory, "Bitmap of categories",
      nullptr, ARGTYPE_INT, "1", "65535", nullptr
    },
    {
      "ver", &gdb_opt_ver,
      "Version of gdb file to generate (1..3)",
      "2", ARGTYPE_INT, "1", "3", nullptr
    },
    {
      "via", &gdb_opt_via,
      "Drop route points that do not have an equivalent waypoint (hidden points)",
      nullptr, ARGTYPE_BOOL, ARG_NOMINMAX, nullptr
    },
    {
      "dropwpt", &gdb_opt_drop_hidden_wpt,
      "Don't create waypoints for non-user points",
      nullptr, ARGTYPE_BOOL, ARG_NOMINMAX, nullptr
    },
    {
      "roadbook", &gdb_opt_roadbook,
      "Include major turn points (with description) from calculated route",
      nullptr, ARGTYPE_BOOL, ARG_NOMINMAX, nullptr
    }
  };
};
#endif // GDB_H_INCLUDED_

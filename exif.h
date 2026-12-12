/*

    Support for embedded (JPEG) Exif-GPS information.

    Copyright (C) 2008 Olaf Klein, o.b.klein@gpsbabel.org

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

/*
 * Exif specifications can be found at
 * 2016, version 2.31: http://www.cipa.jp/std/documents/e/DC-008-Translation-2016-E.pdf
 * 2012, version 2.3: http://www.cipa.jp/std/documents/e/DC-008-2012_E.pdf
 * 2010, version 2.3: http://www.cipa.jp/std/documents/e/DC-008-2010_E.pdf
 * 2002, version 2.2: http://www.exif.org/Exif2-2.PDF
 * 1998, version 2.1: http://www.exif.org/Exif2-1.PDF
 *
 * TIFF specifications can be found at
 * version 6.0: https://www.itu.int/itudoc/itu-t/com16/tiff-fx/docs/tiff6.pdf
 * version 6.0: http://www.npes.org/pdf/TIFF-v6.pdf
 * version 6.0: http://www.alternatiff.com/resources/TIFF6.pdf
 */
#ifndef EXIF_H_INCLUDED_
#define EXIF_H_INCLUDED_

#include <cstdint>     // for uint32_t, uint16_t, uint8_t, int16_t, int32_t
#include <string>      // for string
#include <string_view>
#include <variant>     // for variant
#include <vector>      // for vector

#include "defs.h"      // for arglist_t, ff_cap, Waypoint, ARGTYPE_BOOL, ff_cap_none, ARGTYPE_INT, ARGTYPE_STRING, ff_cap_read, ff_cap_write, ff_type, ff_type_file
#include "format.h"    // for Format
#include "gbfile.h"    // for gbfile, gbsize_t
#include "option.h"    // for OptionString, OptionBool
#include "src/core/gbtypes.h" // for gb::string, gb::Date, gb::Time, gb::DateTime


class ExifFormat : public Format
{
public:
  std::vector<arglist_t>* get_args() override
  {
    return &exif_args;
  }

  ff_type get_type() const override
  {
    return ff_type_file;
  }

  std::vector<ff_cap> get_cap() const override
  {
    return {
      (ff_cap)(ff_cap_read | ff_cap_write)  /* waypoints */,
      ff_cap_none       /* tracks */,
      ff_cap_none       /* routes */
    };
  }

  void rd_init(std::string_view fname) override;
  void read() override;
  void rd_deinit() override;
  void wr_init(std::string_view fname) override;
  void write() override;
  void wr_deinit() override;

private:
  /* Types */

  using ExifValue = std::variant<uint8_t, int8_t, uint16_t, int16_t, uint32_t, int32_t, float, double, std::string>;

  struct ExifTag {
    uint16_t id{0};           // tag that identifies the field.
    uint16_t type{0};         // field type.
    uint32_t count{0};        // number of values. Note that Count is not the total number of bytes.
    uint32_t offset{0};       // byte offset relative to beginning of TIFF file to value (only for values longer than 4 bytes).
    std::vector<ExifValue> data; // value
    uint32_t size{0};         // derived size in bytes of value.

    uint32_t tag_offset {0};  // byte offset relative to beginning of TIFF file of this tag, for debug only.
    uint8_t raw[4] {0,0,0,0}; // raw value/offset data, for debug only.

    bool operator==(const ExifTag& other) const
    {
      return id == other.id;
    }

    // grow data vector, initializing any new elements to type T with value 0.
    template <typename T>
    void grow(const size_t new_size)
    {
      if (new_size > data.size()) {
        data.resize(new_size, T{0});
      }
    }

    template <typename T>
    T get(size_t index) const
    {
      if (index >= data.size()) return T{};
      return std::visit([](auto&& arg) -> T {
        using ArgT = std::decay_t<decltype(arg)>;
        if constexpr (std::is_convertible_v<ArgT, T>) {
          return static_cast<T>(arg);
        }
        return T{};
      }, data[index]);
    }

    std::string get_bytes(size_t index = 0) const
    {
      if (index >= data.size()) return "";
      if (std::holds_alternative<std::string>(data[index])) {
        return std::get<std::string>(data[index]);
      }
      return "";
    }

    // Return data value interpreted as EXIF_TYPE_LONG.
    uint32_t toLong() const
    {
      return get<uint32_t>(0);
    }
  };

  struct ExifIfd {
    uint32_t next_ifd{0};
    uint16_t nr{0};
    uint16_t count{0};
    std::vector<ExifTag> tags;
  };

  struct ExifApp {
    uint16_t marker{0};
    gbsize_t len{0};
    gbfile* fcache{nullptr};
    gbfile* fexif{nullptr};
    std::vector<ExifIfd> ifds;
  };

  template <class T>
  class Rational
  {
  public:
    T num;
    T den;

    Rational() = default;
    Rational(T n, T d) : num{n}, den{d} {}
  };

  /* Constants */

  static constexpr uint8_t writer_gps_tag_version[4] = {2, 0, 0, 0};

  /* Member Functions */

  static void print_buff(const char* buf, int sz, const char* cmt);
  static uint16_t exif_type_size(uint16_t type);
  static gb::string exif_time_str(const gb::DateTime& time);
  static std::string exif_read_str(ExifTag* tag);
  static double exif_read_double(const ExifTag* tag, int index);
  static double exif_read_coord(const ExifTag* tag);
  static gb::Time exif_read_timestamp(const ExifTag* tag);
  static gb::Date exif_read_datestamp(const ExifTag* tag);
  void exif_release_apps();
  static uint32_t exif_ifd_size(ExifIfd* ifd);
  ExifApp* exif_load_apps();
#ifndef NDEBUG
  static void exif_validate_tag_structure(const ExifTag* tag);
#endif
  static ExifIfd* exif_read_ifd(ExifApp* app, uint16_t ifd_nr, gbsize_t offs, uint32_t* exif_ifd_ofs, uint32_t* gps_ifd_ofs, uint32_t* inter_ifd_ofs);
  static void exif_read_app(ExifApp* app);
  static void exif_examine_app(ExifApp* app);
  static ExifIfd* exif_find_ifd(ExifApp* app, uint16_t ifd_nr);
  static ExifTag* exif_find_tag(ExifApp* app, uint16_t ifd_nr, uint16_t tag_id);
  gb::DateTime exif_get_exif_time(ExifApp* app);
  Waypoint* exif_waypt_from_exif_app(ExifApp* app);
  static Rational<int> exif_dec2frac(double val, double tolerance);
  ExifTag* exif_put_value(int ifd_nr, uint16_t tag_id, uint16_t type, int count, int index, const void* data);
  void exif_put_double(int ifd_nr, int tag_id, int index, double val);
  void exif_put_str(int ifd_nr, int tag_id, std::string_view val);
  void exif_put_coord(int ifd_nr, int tag_id, double val);
  void exif_put_long(int ifd_nr, int tag_id, int index, int32_t val);
  void exif_put_short(int ifd_nr, int tag_id, int index, int16_t val);
  void exif_remove_tag(int ifd_nr, int tag_id);
  void exif_find_wpt_by_time(const Waypoint* wpt);
  void exif_find_wpt_by_name(const Waypoint* wpt);
  static bool exif_sort_tags_cb(const ExifTag& A, const ExifTag& B);
  static bool exif_sort_ifds_cb(const ExifIfd& A, const ExifIfd& B);
  static void exif_write_value(ExifTag* tag, gbfile* fout);
  static void exif_write_ifd(ExifIfd* ifd, char next, gbfile* fout);
  void exif_write_apps();

  /* Data Members */

  gbfile* fin_{};
  gbfile* fout_{};
  std::vector<ExifApp*>* exif_apps{};
  ExifApp* exif_app_{};
  const Waypoint* exif_wpt_ref{};
  gb::DateTime exif_time_ref;
  char exif_success{};
  gb::string exif_fout_name;

  OptionBool opt_filename;
  OptionBool opt_overwrite;
  OptionInt opt_frame;
  OptionString opt_name;
  OptionString opt_offsettime;

  std::vector<arglist_t> exif_args = {
    { .argstring = "filename", .argval = &opt_filename, .helpstring = "Set waypoint name to source filename", .defaultvalue = "Y", .argtype = ARGTYPE_BOOL },
    { .argstring = "frame", .argval = &opt_frame, .helpstring = "Time-frame (in seconds)", .defaultvalue = "10", .argtype = ARGTYPE_INT, .minvalue = "0", .maxvalue = nullptr },
    { .argstring = "name", .argval = &opt_name, .helpstring = "Locate waypoint for tagging by this name", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
    { .argstring = "overwrite", .argval = &opt_overwrite, .helpstring = "!OVERWRITE! the original file. Default=N", .defaultvalue = "N", .argtype = ARGTYPE_BOOL },
    { .argstring = "offset", .argval = &opt_offsettime, .helpstring = "Image Offset Time (+HH:MM or -HH:MM)", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING },
  };
};
#endif // EXIF_H_INCLUDED_

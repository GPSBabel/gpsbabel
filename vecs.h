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
#ifndef VECS_H_INCLUDED_
#define VECS_H_INCLUDED_

#include <cstdint>      // for uint32_t
#include <optional>     // for std::optional
#include <string_view>  // for std::string_view
#include <vector>       // for std::vector

#include "defs.h"
#include "format.h"
#include "src/core/gbtypes.h"


class Vecs
{
// Meyers Singleton
public:

  /* Types */

  using FormatFactory = Format* (*)(const gb::string&);

  class fmtinfo_t {
  public:

    bool isDynamic() const {
      return factory != nullptr;
    }
    explicit operator bool() const {
      return ((fmt != nullptr) || (factory != nullptr));
    }
    Format* operator->() const {
      return fmt;
    }

    Format* fmt{nullptr};
    gb::string fmtname;
    gb::string style_filename;
    std::vector<gb::string> options;
    FormatFactory factory{nullptr};
  };

  /* Special Member Functions */

  static Vecs& Instance();
  Vecs(const Vecs&) = delete;
  Vecs& operator= (const Vecs&) = delete;
  Vecs(Vecs&&) = delete;
  Vecs& operator=(Vecs&&) = delete;

  /* Member Functions */

  static void init_vec(Format* fmt, const gb::string& fmtname);
  void init_vecs();
  static void free_options(std::vector<arglist_t>* args);
  static void exit_vec(Format* fmt);
  void exit_vecs();
  static void assign_option(const gb::string& module, arglist_t& arg, std::optional<std::string_view> val, bool isDefault);
  static void disp_vec_options(const gb::string& vecname, const std::vector<arglist_t>* args);
  static void validate_options(const std::vector<gb::string>& options, const std::vector<arglist_t>* args, const gb::string& name);
  static std::optional<gb::string> get_option(const std::vector<gb::string>& options, const gb::string& argname);
  static void prepare_format(const fmtinfo_t& data);
  fmtinfo_t find_vec(const gb::string& fmtargstring);
  void disp_vec(const gb::string& vecname = {}) const;
  static const char* name_option(uint32_t type);
  void disp_formats(int version) const;
  static bool validate_args(const gb::string& name, const std::vector<arglist_t>* args);
  bool validate_formats() const;

private:
  /* Types */

  struct Impl;                   // Not defined here

  struct vecs_t {
    Format* vec;
    gb::string name;
    gb::string desc;
    gb::string extensions; // list of possible extensions separated by '/', first is output default for GUI.
    gb::string parent;
    FormatFactory factory{nullptr};
  };

  struct arginfo_t {
    arginfo_t() = default;
    explicit arginfo_t(const arglist_t& arg) :
      argstring(arg.argstring ? arg.argstring : ""),
      helpstring(arg.helpstring ? arg.helpstring : ""),
      defaultvalue(arg.defaultvalue ? arg.defaultvalue : ""),
      argtype(arg.argtype),
      minvalue(arg.minvalue ? arg.minvalue : ""),
      maxvalue(arg.maxvalue ? arg.maxvalue : "")
    {}

    gb::string argstring;
    gb::string helpstring;
    gb::string defaultvalue;
    uint32_t argtype{ARGTYPE_UNKNOWN};
    gb::string minvalue;
    gb::string maxvalue;
  };

  struct vecinfo_t {
    gb::string name;
    gb::string desc;
    gb::string extensions;
    gb::string parent;
    ff_type type{ff_type_file};
    std::vector<ff_cap> cap;
    std::vector<arginfo_t> arginfo;
  };

  struct style_vec_t {
    gb::string name;
    gb::string style_filename;
  };

  /* Special Member Functions */

  explicit Vecs(Impl* i) : d_ptr_(i) {}
  ~Vecs() = default;

  /* Member Functions */

  static bool is_bool(const gb::string& val);
  static std::vector<style_vec_t> create_style_vec();
  std::vector<vecinfo_t> sort_and_unify_vecs() const;
  static void disp_v1(ff_type t);
  static void disp_v2(const vecinfo_t& v);
  static void disp_help_url(const vecinfo_t& vec, const gb::string& argstring);
  static void disp_v3(const vecinfo_t& vec);
  static bool validate_vec(const vecs_t& vec);

  /* Data Members */

  Impl* d_ptr_;                  // Opaque pointer

  std::vector<style_vec_t> style_list;

};
#endif // VECS_H_INCLUDED_

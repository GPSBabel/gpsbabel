/*
    Header for our common utilities for XML-based formats.

    Copyright (C) 2004-2025 Robert Lipe, robertlipe+source@gpsbabel.org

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

#ifndef XMLGENERIC_H_INCLUDED_
#define XMLGENERIC_H_INCLUDED_

#include <cassert>               // for assert
#include <memory>                // for make_shared, shared_ptr
#include <regex>
#include <string>
#include <string_view>
#include <unordered_map>
#include <vector>

#include "src/core/gbtypes.h"     // for gb::string
#include "src/core/xmlstreamreader.h"


enum class xg_cb_type {
  cb_unknown = 0,
  cb_start,
  cb_cdata,
  cb_end,
};

/*
 *  xml_init will build and own a table of XgFunctor and/or
 *  XgFunctionPtrCallback entries from a list
 *  of non-static member functions and/or function pointers.
 *
 *  QList<XmlGenericReader::xg_fmt_map_entry<SomeFormat>> some_map = {
 *    {&SomeFormat::memberfn, cb_start, "/Placemark"},
 *    {staticfn, cb_cdata, "/Placemark/coord"},
 *  };
 *
 *  The this pointer from the Format instance must be passed if any
 *  of the callbacks are member functions, otherwise nullptr can be passed
 *  as this.
 *
 *  xml_init(fname, this, some_map, encoding, ignorelist, skiplist);
 *
 */
class XmlGenericReader
{
public:
  /* Types */

  // formats pass a list containing member function pointers and/or function pointers.
  template<class MyFormat>
  struct xg_fmt_map_entry {
    // Constructor from a Member Function Pointer
    using XgMfpCb = void (MyFormat::*)(const gb::string&, const gpsbabel::XmlStreamAttributes&);
    xg_fmt_map_entry(XgMfpCb mfp, xg_cb_type ty, const char* tp) : tag_mfp_cb(mfp), cb_type(ty), tag_pattern(tp) {}
    // Constructor from a Function Pointer.
    using XgFpCb = void (const gb::string&, const gpsbabel::XmlStreamAttributes&);
    xg_fmt_map_entry(XgFpCb fp, xg_cb_type ty, const char* tp) : tag_fp_cb(fp), cb_type(ty), tag_pattern(tp) {}

    /* Data Members */

    XgMfpCb tag_mfp_cb{nullptr};
    XgFpCb* tag_fp_cb{nullptr};
    xg_cb_type cb_type{xg_cb_type::cb_unknown};
    const char* tag_pattern{nullptr};
  };

  /* Member Functions */

  template<class MyFormat>
  void xml_init(std::string_view fname, MyFormat* instance, const std::vector<xg_fmt_map_entry<MyFormat>>& tbl,
                const char* encoding = nullptr,
                const std::vector<const char*>& ignorelist = {},
                const std::vector<const char*>& skiplist = {})
  {
    build_xg_tag_map(instance, tbl);

    xml_common_init(fname, encoding, ignorelist, skiplist);
  }

  void xml_read();
  void xml_readstring(const char* str);
  void xml_readprefixstring(const char* str);
  void xml_readunicode(std::string_view str);

private:
  /* Types */

  class XgCallbackBase
  {
  public:
    XgCallbackBase() = default;
    virtual ~XgCallbackBase() = default;
    XgCallbackBase(const XgCallbackBase&) = delete;
    XgCallbackBase& operator=(const XgCallbackBase&) = delete;
    XgCallbackBase(XgCallbackBase&&) = delete;
    XgCallbackBase& operator=(XgCallbackBase&&) = delete;

    virtual void operator()(const gb::string& string, const gpsbabel::XmlStreamAttributes& attrs) const = 0;
  };

  template<class XgFormat>
  class XgFunctor : public XgCallbackBase
  {
  public:
    using XgCb = void (XgFormat::*)(const gb::string&, const gpsbabel::XmlStreamAttributes&);
    XgFunctor(XgFormat* obj, XgCb cb) : that_(obj), cb_(cb) {}
    void operator()(const gb::string& string, const gpsbabel::XmlStreamAttributes& attrs) const override
    {
      (that_->*cb_)(string, attrs);
    }

  private:
    XgFormat* that_;
    XgCb cb_;
  };

  class XgFunctionPtrCallback : public XgCallbackBase
  {
  public:
    using XgCb = void (const gb::string&, const gpsbabel::XmlStreamAttributes&);
    explicit XgFunctionPtrCallback(XgCb cb) : cb_(cb) {}
    void operator()(const gb::string& string, const gpsbabel::XmlStreamAttributes& attrs) const override
    {
      (*cb_)(string, attrs);
    }

  private:
    XgCb* cb_;
  };

  // xml processing uses a list of xg_tag_map_entries.
  struct xg_tag_map_entry {
    std::shared_ptr<XgCallbackBase> tag_cb{nullptr};
    xg_cb_type cb_type{xg_cb_type::cb_unknown};
    std::string exact_pattern;
    std::regex tag_re;
    bool is_regex{false};
  };

  enum class xg_shortcut {
    sc_none = 0,
    sc_skip,
    sc_ignore
  };

  /* Member Functions */

  XgCallbackBase* xml_tbl_lookup(std::string_view tag, xg_cb_type cb_type);
  void xml_common_init(std::string_view fname, const char* encoding,
                       const std::vector<const char*>& ignorelist,
                       const std::vector<const char*>& skiplist);
  xg_shortcut xml_shortcut(std::string_view name);
  void xml_run_parser(gpsbabel::XmlStreamReader& reader);

  // translate xg_fmt_map_entries to xg_tag_map_entries.
  template<class MyFormat>
  void build_xg_tag_map(MyFormat* instance, const std::vector<xg_fmt_map_entry<MyFormat>>& map)
  {
    xg_tag_tbl.clear();
    for (const auto& entry : map) {
      xg_tag_map_entry tme;
      if (entry.tag_mfp_cb != nullptr) {
        tme.tag_cb = std::make_shared<XgFunctor<MyFormat>>(instance, entry.tag_mfp_cb);
      } else {
        tme.tag_cb = std::make_shared<XgFunctionPtrCallback>(entry.tag_fp_cb);
      }
      tme.cb_type = entry.cb_type;
      std::string_view pat(entry.tag_pattern);
      if (pat.find_first_of("()[]?*+^$|\\") == std::string_view::npos) {
        tme.is_regex = false;
        tme.exact_pattern = entry.tag_pattern;
      } else {
        tme.is_regex = true;
        tme.tag_re = std::regex(std::string("^") + entry.tag_pattern + "$");
      }
      xg_tag_tbl.push_back(tme);
    }
  }

  /* Data Members */

  std::vector<xg_tag_map_entry> xg_tag_tbl;
  std::unordered_map<gb::string, xg_shortcut> xg_shortcut_taglist;

  std::string rd_fname;
  gb::string reader_data;

};

#endif  // XMLGENERIC_H_INCLUDED_

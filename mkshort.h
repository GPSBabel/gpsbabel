/*
    Generate unique short names.

    Copyright (C) 2003-2006, 2023 Robert Lipe, robertlipe+source@gpsbabel.org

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

#ifndef MKSHORT_H_INCLUDED_
#define MKSHORT_H_INCLUDED_

#include <cctype>
#include <string_view>
#include <unordered_map>
#include <vector>

#include "defs.h"
#include "src/core/gbtypes.h"


class MakeShort
{
public:

  /* Member Functions */

  void set_length(int l);
  void set_whitespace_ok(bool ok);
  void set_repeating_whitespace_ok(bool ok);
  void set_defname(std::string_view s);
  void set_badchars(std::string_view s);
  void set_badchars(std::nullptr_t);
  void set_goodchars(std::string_view s);
  void set_mustupper(bool must);
  void set_mustuniq(bool must);
  gb::string mkshort(std::string_view istring, bool is_utf8);
  gb::string mkshort(std::string_view istring)
  {
    return mkshort(istring, true);
  }
  gb::string mkshort_from_wpt(const Waypoint* wpt);

private:

  /* Types */

  class ShortNameKey
  {
  public:
    ShortNameKey(const gb::string& name) : shortname(name) {} /* converting constructor */

    bool operator==(const ShortNameKey& other) const
    {
      return gb::case_ignore_equal(shortname, other.shortname);
    }

    [[nodiscard]] const gb::string& get() const { return shortname; }

  private:
    gb::string shortname;
  };

  struct ShortNameKeyHash
  {
    size_t operator()(const ShortNameKey& key) const noexcept
    {
      size_t h = 0;
      for (unsigned char c : key.get()) {
        h = h * 31 + std::toupper(c);
      }
      return h;
    }
  };

  using ShortNameHash = std::unordered_map<ShortNameKey, int, ShortNameKeyHash>;

  struct replacement_t {
    gb::string orig;
    gb::string replacement;
  };

  /* Constants */

  static const gb::string vowels;
  static constexpr int default_target_len = 8;
  static constexpr char default_badchars[] = "\"$.,'!-";
  static const std::vector<replacement_t> replacements;

  /* Member Functions */

  void mkshort_add_to_list(gb::string& name, bool is_utf8);
  static bool delete_last_vowel(int start, gb::string& iostring);
  static void replace_constants(gb::string& s);

  /* Data Members */

  int target_len_{default_target_len};
  gb::string badchars_{default_badchars};
  gb::string goodchars_;
  gb::string defname_{"WPT"};
  ShortNameHash namelist_;

  /* Various internal flags */
  bool mustupper_{false};
  bool whitespaceok_{true};
  bool repeating_whitespaceok_{false};
  bool must_uniq_{true};
};
#endif // MKSHORT_H_INCLUDED_


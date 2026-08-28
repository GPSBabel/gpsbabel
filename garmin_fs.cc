/*

    Implementation of special data used by Garmin products.

    Copyright (C) 2006, 2007, 2008 Olaf Klein, o.b.klein@gpsbabel.org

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

#include "garmin_fs.h"

#include <cctype>
#include <charconv>
#include <cstdio>
#include <string_view>
#include <vector>

#include "defs.h"
#include "inifile.h"  // for inifile_readstr
#include "src/core/gbtypes.h"

std::optional<uint16_t>
garmin_fs_t::convert_category(std::string_view category_name)
{
  std::optional<uint16_t> category;

  // Is the name "Category " followed by a number? Use that number.
  if (category_name.size() >= 9 && case_ignore_strncmp(category_name.data(), "Category ", 9) == 0) {
    std::string_view num_str = category_name.substr(9);
    int i = 0;
    auto [ptr, ec] = std::from_chars(num_str.data(), num_str.data() + num_str.size(), i);
    if (ec == std::errc() && ptr == (num_str.data() + num_str.size()) && (i >= 1) && (i <= 16)) {
      category = (1 << --i);
      return category;
    }
  }
  if (global_opts.inifile != nullptr) {
    // Do we have a gpsbabel.ini that maps category names to category #'s?
    for (int i = 0; i < 16; i++) {
      char key[16];
      snprintf(key, sizeof(key), "%d", i + 1);
      auto c = inifile_readstr(global_opts.inifile, std::string_view(kGmsdSectionCategories), std::string_view(key));
      if (c.has_value() && gb::case_ignore_equal(*c, category_name)) {
        category = (1 << i);
        return category;
      }
    }
  }
  return category;
}

std::optional<uint16_t>
garmin_fs_t::convert_category(const char* category_name)
{
  return convert_category(std::string_view(category_name ? category_name : ""));
}

std::optional<uint16_t>
garmin_fs_t::convert_category(const QString& category_name)
{
  return convert_category(category_name.toStdString());
}

std::vector<gb::string>
garmin_fs_t::print_categories_vec(uint16_t categories)
{
  std::vector<gb::string> categoryList;

  if (categories == 0) {
    return categoryList;
  }

  for (int i = 0; i < 16; i++) {
    if ((categories & 1) != 0) {
      std::optional<gb::string> c;
      if (global_opts.inifile != nullptr) {
        char key[16];
        snprintf(key, sizeof(key), "%d", i + 1);
        c = inifile_readstr(global_opts.inifile, std::string_view(kGmsdSectionCategories), std::string_view(key));
      }

      if (!c.has_value()) {
        char buf[32];
        snprintf(buf, sizeof(buf), "Category %d", i + 1);
        categoryList.emplace_back(buf);
      } else {
        categoryList.push_back(*c);
      }
    }
    categories = categories >> 1;
  }
  return categoryList;
}

QStringList
garmin_fs_t::print_categories(uint16_t categories)
{
  QStringList categoryList;
  for (const auto& cat : print_categories_vec(categories)) {
    categoryList << QString::fromStdString(cat);
  }
  return categoryList;
}

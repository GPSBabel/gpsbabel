/*
    JSON wrapper around nlohmann::json for GPSBabel.

    Copyright (C) 2026 Robert Lipe, gpsbabel.org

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

#include "json_shim.h"

#include <array>
#include <charconv>
#include <cmath>
#include <string>
#include <string_view>

namespace gb {

namespace {

void dump_value(const nlohmann::json& j, std::string& out, int indent_step, int current_indent) {
  if (j.is_object()) {
    if (j.empty()) {
      out += "{}";
      return;
    }
    out += (indent_step >= 0 ? "{\n" : "{");
    bool first = true;
    std::string next_indent = (indent_step >= 0 ? std::string(current_indent + indent_step, ' ') : "");
    for (auto it = j.begin(); it != j.end(); ++it) {
      if (!first) {
        out += (indent_step >= 0 ? ",\n" : ",");
      }
      first = false;
      out += next_indent;
      out += nlohmann::json(it.key()).dump();
      out += (indent_step >= 0 ? ": " : ":");
      dump_value(it.value(), out, indent_step, current_indent + (indent_step >= 0 ? indent_step : 0));
    }
    if (indent_step >= 0) {
      out += "\n";
      out.append(current_indent, ' ');
    }
    out += "}";
  } else if (j.is_array()) {
    if (j.empty()) {
      out += "[]";
      return;
    }
    out += (indent_step >= 0 ? "[\n" : "[");
    bool first = true;
    std::string next_indent = (indent_step >= 0 ? std::string(current_indent + indent_step, ' ') : "");
    for (auto it = j.begin(); it != j.end(); ++it) {
      if (!first) {
        out += (indent_step >= 0 ? ",\n" : ",");
      }
      first = false;
      out += next_indent;
      dump_value(*it, out, indent_step, current_indent + (indent_step >= 0 ? indent_step : 0));
    }
    if (indent_step >= 0) {
      out += "\n";
      out.append(current_indent, ' ');
    }
    out += "]";
  } else if (j.is_number_float()) {
    double v = j.get<double>();
    if (!std::isfinite(v)) {
      out += "null";
    } else {
      std::array<char, 64> buf;
      auto [ptr, ec] = std::to_chars(buf.data(), buf.data() + buf.size(), v);
      if (ec == std::errc()) {
        out.append(buf.data(), ptr - buf.data());
      } else {
        out += j.dump();
      }
    }
  } else {
    out += j.dump();
  }
}

} // namespace

JsonObject parse_json(std::string_view data, std::string& error_msg) {
  try {
    return nlohmann::json::parse(data);
  } catch (const nlohmann::json::parse_error& e) {
    error_msg = e.what();
    // Normalize UTF-8 error description so it contains UTF8 for callers/tests checking for it.
    std::string needle = "UTF-8";
    size_t pos = 0;
    while ((pos = error_msg.find(needle, pos)) != std::string::npos) {
      error_msg.replace(pos, needle.length(), "UTF8");
      pos += 4;
    }
    return JsonObject{};
  }
}

std::string dump_json(const JsonObject& obj, bool compact) {
  std::string result;
  dump_value(obj, result, compact ? -1 : 4, 0);
  if (!compact) {
    result += "\n";
  }
  return result;
}

} // namespace gb

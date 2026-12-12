/*
    Copyright (C) 2021-2026 Robert Lipe, gpsbabel.org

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

#include <iostream>
#include <string>
#include <string_view>

#include "src/core/logging.h"

namespace gpsbabel {

static std::string current_log_context = "main";

void setLogContext(std::string_view context)
{
  if (context.empty()) {
    current_log_context = "main";
  } else {
    current_log_context = context;
  }
}

std::string_view getLogContext()
{
  return current_log_context;
}

int getDebugLevel();

bool is_debug_active(int level)
{
  return getDebugLevel() >= level;
}

void LogStream::flush()
{
  if (!flushed_) {
    flushed_ = true;
    if (!enabled_ || !oss_) {
      return;
    }
    std::string s = oss_->str();
    if (!s.empty()) {
      std::cerr << current_log_context << ": " << s;
      if (s.back() != '\n') {
        std::cerr << '\n';
      }
      std::cerr.flush();
    }
  }
}

}  // namespace gpsbabel

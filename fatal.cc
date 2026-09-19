/*
    Functions to indicate inconsistent or fatal conditions.

    Copyright (C) 2002-2014,2024 Robert Lipe, robertlipe+source@gpsbabel.org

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

#include <cstdarg>             // for va_end, va_list, va_start
#include <cstdio>              // for fprintf, stderr, fflush, vfprintf
#include <cstdlib>             // for exit
#include <iostream>

#include "defs.h"              // for gbFatal, gbDebug, gbInfo, gbVLegacyLog, gbWarning
#include "src/core/logging.h"

namespace gpsbabel {
int getDebugLevel()
{
  return global_opts.debug_level;
}
}

[[noreturn]] void gbFatal(gpsbabel::LogStream& msginstance)
{
  msginstance.flush();
  exit(1);
}

[[noreturn]] void gbFatal(gpsbabel::LogStream&& msginstance)
{
  msginstance.flush();
  exit(1);
}

void gbWarning(gpsbabel::LogStream& msginstance)
{
  msginstance.flush();
}

void gbWarning(gpsbabel::LogStream&& msginstance)
{
  msginstance.flush();
}

void gbInfo(gpsbabel::LogStream& msginstance)
{
  msginstance.flush();
}

void gbInfo(gpsbabel::LogStream&& msginstance)
{
  msginstance.flush();
}

void gbDebug(gpsbabel::LogStream& msginstance)
{
  msginstance.flush();
}

void gbDebug(gpsbabel::LogStream&& msginstance)
{
  msginstance.flush();
}

[[noreturn]] void
gbFatal(const char* fmt, ...)
{
  va_list args;
  va_start(args, fmt);
  gbVLegacyLog(fmt, args);
  va_end(args);
  exit(1);
}

void
gbWarning(const char* fmt, ...)
{
  va_list args;
  va_start(args, fmt);
  gbVLegacyLog(fmt, args);
  va_end(args);
}

void
gbInfo(const char* fmt, ...)
{
  va_list args;
  va_start(args, fmt);
  gbVLegacyLog(fmt, args);
  va_end(args);
}

void
gbDebug(const char* fmt, ...)
{
  va_list args;
  va_start(args, fmt);
  gbVLegacyLog(fmt, args);
  va_end(args);
}

void gbVLegacyLog(const char* fmt, va_list args)
{
  va_list args_copy;
  va_copy(args_copy, args);
  int len = vsnprintf(nullptr, 0, fmt, args_copy);
  va_end(args_copy);

  if (len <= 0) {
    return;
  }

  std::string buf(len, '\0');
  vsnprintf(buf.data(), len + 1, fmt, args);

  static bool line_in_progress = false;
  std::string_view ctx = gpsbabel::getLogContext();
  size_t start = 0;
  while (start < buf.size()) {
    size_t end = buf.find('\n', start);
    bool has_newline = (end != std::string::npos);
    std::string_view line = has_newline
        ? std::string_view(buf.data() + start, end - start + 1)
        : std::string_view(buf.data() + start, buf.size() - start);

    if (!line_in_progress) {
      fprintf(stderr, "%.*s: ", static_cast<int>(ctx.size()), ctx.data());
    }
    fwrite(line.data(), 1, line.size(), stderr);
    line_in_progress = !has_newline;
    if (has_newline) {
      start = end + 1;
    } else {
      break;
    }
  }
  fflush(stderr);
}

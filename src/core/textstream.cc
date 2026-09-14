/*
    Copyright (C) 2019-2026 Robert Lipe, gpsbabel.org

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

#include "src/core/textstream.h"

#include <cstdint>
#include <iomanip>
#include <optional>
#include <sstream>
#include <string>
#include <string_view>

#include "defs.h"
#include "src/core/codec.h"
#include "src/core/file.h"

namespace gpsbabel
{

void TextStream::open(std::string_view fname, int mode, const char* codec_name)
{
  close();

  if (codec_name != nullptr && *codec_name != '\0') {
    codec_ = gb::get_codec(codec_name);
  } else {
    codec_ = gb::get_codec("UTF-8");
  }

  file_ = new gpsbabel::File(fname);
  bool status = file_->open(mode);
  if (!status) {
    gbFatal("Cannot open file %s\n", gbLogCStr(fname));
  }
}

void TextStream::close()
{
  flush();
  if (file_ != nullptr) {
    file_->close();
    delete file_;
    file_ = nullptr;
  }
  codec_ = nullptr;
}

void TextStream::flush()
{
}

std::optional<gb::string> TextStream::readLine()
{
  if (file_ == nullptr || file_->atEnd()) {
    return std::nullopt;
  }
  gb::string line = file_->readLine();
  if (line.empty() && file_->atEnd()) {
    return std::nullopt;
  }

  // Strip trailing newline characters
  while (!line.empty() && (line.back() == '\r' || line.back() == '\n')) {
    line.pop_back();
  }

  if (codec_ != nullptr && codec_->name() != "UTF-8") {
    return codec_->to_utf8(line);
  }
  return line;
}

bool TextStream::readLineInto(gb::string* line)
{
  auto opt = readLine();
  if (!opt.has_value()) {
    return false;
  }
  if (line != nullptr) {
    *line = std::move(opt.value());
  }
  return true;
}

TextStream& TextStream::writeFormatted(std::string_view sv)
{
  if (file_ != nullptr) {
    std::string encoded;
    std::string_view data_to_write = sv;
    if (codec_ != nullptr && codec_->name() != "UTF-8") {
      encoded = codec_->from_utf8(sv);
      data_to_write = encoded;
    }

    if (field_width_ > 0 && static_cast<int>(data_to_write.size()) < field_width_) {
      std::string pad(field_width_ - data_to_write.size(), ' ');
      file_->write(pad.data(), pad.size());
      file_->write(data_to_write.data(), data_to_write.size());
    } else {
      file_->write(data_to_write.data(), data_to_write.size());
    }
  }
  return *this;
}

TextStream& TextStream::operator<<(double v)
{
  std::ostringstream oss;
  if (fixed_notation_) {
    oss << std::fixed;
  }
  oss << std::setprecision(precision_) << v;
  return writeFormatted(oss.str());
}

} // namespace gpsbabel

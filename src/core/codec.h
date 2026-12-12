/*
    Lightweight character codec subsystem for GPSBabel.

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

#ifndef SRC_CORE_CODEC_H_
#define SRC_CORE_CODEC_H_

#include <string>
#include <string_view>
#include <vector>

#include "src/core/gbtypes.h"

namespace gb
{

class Codec
{
public:
  virtual ~Codec() = default;

  [[nodiscard]] virtual std::string_view name() const = 0;
  [[nodiscard]] virtual int mibEnum() const = 0;
  [[nodiscard]] virtual std::vector<std::string_view> aliases() const = 0;

  // Decodes 8-bit encoded bytes to UTF-8
  [[nodiscard]] virtual gb::string to_utf8(std::string_view bytes) const = 0;

  // Encodes UTF-8 string to 8-bit target encoding
  [[nodiscard]] virtual std::string from_utf8(std::string_view utf8) const = 0;
};

// Looks up a codec by name or alias (case-insensitive).
// If name is empty, defaults to UTF-8.
const Codec* get_codec(std::string_view name);

// Lists all registered codecs and aliases to stderr (matches legacy CLI output)
void list_codecs();

} // namespace gb

namespace gpsbabel
{
using Codec = gb::Codec;
using gb::get_codec;
using gb::list_codecs;
} // namespace gpsbabel

#endif // SRC_CORE_CODEC_H_

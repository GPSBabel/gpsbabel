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

#include "src/core/codec.h"

#include <algorithm>
#include <array>
#include <cstdint>
#include <iomanip>
#include <iostream>
#include <memory>
#include <string>
#include <string_view>
#include <unordered_map>
#include <vector>

#include "defs.h"
#include "src/core/logging.h"

namespace gb
{

namespace
{

#include "src/core/codec_tables.inl"

// UTF-8 helper routines
inline void append_utf8(std::string& out, uint32_t cp)
{
  if (cp <= 0x7F) {
    out.push_back(static_cast<char>(cp));
  } else if (cp <= 0x7FF) {
    out.push_back(static_cast<char>(0xC0 | ((cp >> 6) & 0x1F)));
    out.push_back(static_cast<char>(0x80 | (cp & 0x3F)));
  } else if (cp <= 0xFFFF) {
    out.push_back(static_cast<char>(0xE0 | ((cp >> 12) & 0x0F)));
    out.push_back(static_cast<char>(0x80 | ((cp >> 6) & 0x3F)));
    out.push_back(static_cast<char>(0x80 | (cp & 0x3F)));
  } else if (cp <= 0x10FFFF) {
    out.push_back(static_cast<char>(0xF0 | ((cp >> 18) & 0x07)));
    out.push_back(static_cast<char>(0x80 | ((cp >> 12) & 0x3F)));
    out.push_back(static_cast<char>(0x80 | ((cp >> 6) & 0x3F)));
    out.push_back(static_cast<char>(0x80 | (cp & 0x3F)));
  } else {
    // Unicode replacement character U+FFFD (EF BF BD)
    out.append("\xEF\xBF\xBD");
  }
}

inline uint32_t next_utf8(std::string_view sv, size_t& i)
{
  auto c = static_cast<unsigned char>(sv[i++]);
  if (c < 0x80) {
    return c;
  }
  if ((c & 0xE0) == 0xC0) {
    if (i < sv.size()) {
      auto c2 = static_cast<unsigned char>(sv[i]);
      if ((c2 & 0xC0) == 0x80) {
        uint32_t cp = ((c & 0x1F) << 6) | (c2 & 0x3F);
        if (cp >= 0x80) {
          ++i;
          return cp;
        }
      }
    }
  } else if ((c & 0xF0) == 0xE0) {
    if (i + 1 < sv.size()) {
      auto c2 = static_cast<unsigned char>(sv[i]);
      auto c3 = static_cast<unsigned char>(sv[i + 1]);
      if ((c2 & 0xC0) == 0x80 && (c3 & 0xC0) == 0x80) {
        uint32_t cp = ((c & 0x0F) << 12) | ((c2 & 0x3F) << 6) | (c3 & 0x3F);
        if (cp >= 0x800 && (cp < 0xD800 || cp > 0xDFFF)) {
          i += 2;
          return cp;
        }
      }
    }
  } else if ((c & 0xF8) == 0xF0) {
    if (i + 2 < sv.size()) {
      auto c2 = static_cast<unsigned char>(sv[i]);
      auto c3 = static_cast<unsigned char>(sv[i + 1]);
      auto c4 = static_cast<unsigned char>(sv[i + 2]);
      if ((c2 & 0xC0) == 0x80 && (c3 & 0xC0) == 0x80 && (c4 & 0xC0) == 0x80) {
        uint32_t cp = ((c & 0x07) << 18) | ((c2 & 0x3F) << 12) | ((c3 & 0x3F) << 6) | (c4 & 0x3F);
        if (cp >= 0x10000 && cp <= 0x10FFFF) {
          i += 3;
          return cp;
        }
      }
    }
  }
  return 0xFFFD;
}

// --------------------------------------------------------------------------
// UTF-8 Codec
// --------------------------------------------------------------------------
class Utf8Codec : public Codec
{
public:
  std::string_view name() const override { return "UTF-8"; }
  int mibEnum() const override { return 106; }
  std::vector<std::string_view> aliases() const override
  {
    return {"utf-8", "utf8", "UTF8"};
  }

  gb::string to_utf8(std::string_view bytes) const override
  {
    // Validate the byte stream; replace invalid sequences with U+FFFD (EF BF BD).
    // This matches Qt QTextCodec<UTF-8> behaviour, which mkshort relies on when
    // it strips replacement characters before shortening.
    std::string out;
    out.reserve(bytes.size());
    size_t i = 0;
    while (i < bytes.size()) {
      uint32_t cp = next_utf8(bytes, i);
      append_utf8(out, cp);
    }
    return gb::string(out);
  }

  std::string from_utf8(std::string_view utf8) const override
  {
    return std::string(utf8);
  }
};

// --------------------------------------------------------------------------
// US-ASCII Codec
// --------------------------------------------------------------------------
class UsAsciiCodecImpl : public Codec
{
public:
  std::string_view name() const override { return "US-ASCII"; }
  int mibEnum() const override { return 3; }
  std::vector<std::string_view> aliases() const override
  {
    return {
      "iso-ir-6", "ANSI_X3.4-1968", "ANSI_X3.4-1986", "ISO_646.irv:1991",
      "ISO646-US", "us", "IBM367", "cp367", "csASCII", "ascii"
    };
  }

  gb::string to_utf8(std::string_view bytes) const override
  {
    std::string out;
    out.reserve(bytes.size());
    for (char c : bytes) {
      auto uc = static_cast<unsigned char>(c);
      if (uc < 128) {
        out.push_back(c);
      } else {
        out.append("\xEF\xBF\xBD"); // U+FFFD
      }
    }
    return gb::string(out);
  }

  std::string from_utf8(std::string_view utf8) const override
  {
    std::string out;
    out.reserve(utf8.size());
    size_t i = 0;
    while (i < utf8.size()) {
      uint32_t cp = next_utf8(utf8, i);
      if (cp < 128) {
        out.push_back(static_cast<char>(cp));
      } else {
        out.push_back('?');
      }
    }
    return out;
  }
};

// --------------------------------------------------------------------------
// ISO-8859-1 (Latin1) Codec
// --------------------------------------------------------------------------
class Iso8859_1Codec : public Codec
{
public:
  std::string_view name() const override { return "ISO-8859-1"; }
  int mibEnum() const override { return 4; }
  std::vector<std::string_view> aliases() const override
  {
    return {
      "iso-8859-1", "latin1", "latin-1", "ISO_8859-1", "ISO_8859-1:1987",
      "iso-ir-100", "l1", "IBM819", "CP819", "csISOLatin1"
    };
  }

  gb::string to_utf8(std::string_view bytes) const override
  {
    std::string out;
    out.reserve(bytes.size() * 2);
    for (char c : bytes) {
      append_utf8(out, static_cast<unsigned char>(c));
    }
    return gb::string(out);
  }

  std::string from_utf8(std::string_view utf8) const override
  {
    std::string out;
    out.reserve(utf8.size());
    size_t i = 0;
    while (i < utf8.size()) {
      uint32_t cp = next_utf8(utf8, i);
      if (cp <= 0xFF) {
        out.push_back(static_cast<char>(cp));
      } else {
        out.push_back('?');
      }
    }
    return out;
  }
};

// --------------------------------------------------------------------------
// Table-based Windows Code Pages (1250 .. 1257)
// --------------------------------------------------------------------------
class WindowsCpCodec : public Codec
{
public:
  WindowsCpCodec(std::string name, int mib, std::vector<std::string_view> aliases,
                 const uint16_t* to_unicode_table)
    : name_(std::move(name)), mib_(mib), aliases_(std::move(aliases)),
      to_unicode_table_(to_unicode_table)
  {
    for (size_t b = 0; b < 128; ++b) {
      uint16_t u = to_unicode_table_[b];
      if (u != 0xFFFD) {
        from_unicode_map_[u] = static_cast<char>(b + 128);
      }
    }
  }

  std::string_view name() const override { return name_; }
  int mibEnum() const override { return mib_; }
  std::vector<std::string_view> aliases() const override { return aliases_; }

  gb::string to_utf8(std::string_view bytes) const override
  {
    std::string out;
    out.reserve(bytes.size() * 2);
    for (char c : bytes) {
      auto uc = static_cast<unsigned char>(c);
      if (uc < 128) {
        out.push_back(c);
      } else {
        append_utf8(out, to_unicode_table_[uc - 128]);
      }
    }
    return gb::string(out);
  }

  std::string from_utf8(std::string_view utf8) const override
  {
    std::string out;
    out.reserve(utf8.size());
    size_t i = 0;
    while (i < utf8.size()) {
      uint32_t cp = next_utf8(utf8, i);
      if (cp < 128) {
        out.push_back(static_cast<char>(cp));
      } else {
        auto it = from_unicode_map_.find(cp);
        if (it != from_unicode_map_.end()) {
          out.push_back(it->second);
        } else {
          out.push_back('?');
        }
      }
    }
    return out;
  }

private:
  std::string name_;
  int mib_{0};
  std::vector<std::string_view> aliases_;
  const uint16_t* to_unicode_table_{nullptr};
  std::unordered_map<uint32_t, char> from_unicode_map_;
};

class CodecRegistry
{
public:
  CodecRegistry()
  {
    register_codec(std::make_unique<Utf8Codec>());
    register_codec(std::make_unique<UsAsciiCodecImpl>());
    register_codec(std::make_unique<Iso8859_1Codec>());

    register_codec(std::make_unique<WindowsCpCodec>(
      "windows-1250", 2250,
      std::vector<std::string_view>{"cp1250", "CP1250", "1250", "windows1250"},
      kCp1250ToUnicode));

    register_codec(std::make_unique<WindowsCpCodec>(
      "windows-1251", 2251,
      std::vector<std::string_view>{"cp1251", "CP1251", "1251", "windows1251"},
      kCp1251ToUnicode));

    register_codec(std::make_unique<WindowsCpCodec>(
      "windows-1252", 2252,
      std::vector<std::string_view>{"cp1252", "CP1252", "1252", "windows1252"},
      kCp1252ToUnicode));

    register_codec(std::make_unique<WindowsCpCodec>(
      "windows-1253", 2253,
      std::vector<std::string_view>{"cp1253", "CP1253", "1253", "windows1253"},
      kCp1253ToUnicode));

    register_codec(std::make_unique<WindowsCpCodec>(
      "windows-1254", 2254,
      std::vector<std::string_view>{"cp1254", "CP1254", "1254", "windows1254"},
      kCp1254ToUnicode));

    register_codec(std::make_unique<WindowsCpCodec>(
      "windows-1255", 2255,
      std::vector<std::string_view>{"cp1255", "CP1255", "1255", "windows1255"},
      kCp1255ToUnicode));

    register_codec(std::make_unique<WindowsCpCodec>(
      "windows-1256", 2256,
      std::vector<std::string_view>{"cp1256", "CP1256", "1256", "windows1256"},
      kCp1256ToUnicode));

    register_codec(std::make_unique<WindowsCpCodec>(
      "windows-1257", 2257,
      std::vector<std::string_view>{"cp1257", "CP1257", "1257", "windows1257"},
      kCp1257ToUnicode));
  }

  const Codec* get(std::string_view name) const
  {
    if (name.empty()) {
      return codecs_.front().get(); // Default to UTF-8
    }
    std::string key = to_lower(name);
    auto it = lookup_.find(key);
    if (it != lookup_.end()) {
      return it->second;
    }
    return nullptr;
  }

  const std::vector<std::unique_ptr<Codec>>& all() const
  {
    return codecs_;
  }

private:
  static std::string to_lower(std::string_view s)
  {
    std::string out(s);
    for (char& c : out) {
      if (c >= 'A' && c <= 'Z') {
        c = static_cast<char>(c + ('a' - 'A'));
      }
    }
    return out;
  }

  void register_codec(std::unique_ptr<Codec> codec)
  {
    const Codec* ptr = codec.get();
    lookup_[to_lower(ptr->name())] = ptr;
    for (auto alias : ptr->aliases()) {
      lookup_[to_lower(alias)] = ptr;
    }
    codecs_.push_back(std::move(codec));
  }

  std::vector<std::unique_ptr<Codec>> codecs_;
  std::unordered_map<std::string, const Codec*> lookup_;
};

const CodecRegistry& registry()
{
  static const CodecRegistry reg;
  return reg;
}

} // namespace

const Codec* get_codec(std::string_view name)
{
  const Codec* codec = registry().get(name);
  if (codec == nullptr) {
    list_codecs();
    gbFatal(FatalMsg().nospace() << "Unsupported character set " << name << ".");
  }
  return codec;
}

void list_codecs()
{
  const auto& all = registry().all();
  int maxlen = 0;
  for (const auto& codec : all) {
    if (static_cast<int>(codec->name().size()) > maxlen) {
      maxlen = static_cast<int>(codec->name().size());
    }
  }

  std::cerr << "Available Codecs:\n";
  std::cerr << std::left << std::setw(8) << "MIBenum" << std::setw(maxlen + 1) << "Name" << "Aliases\n";
  for (const auto& codec : all) {
    std::cerr << std::left << std::setw(8) << codec->mibEnum()
              << std::setw(maxlen + 1) << codec->name();
    bool first = true;
    for (auto alias : codec->aliases()) {
      if (first) {
        first = false;
      } else {
        std::cerr << ", ";
      }
      std::cerr << alias;
    }
    std::cerr << '\n';
  }
}

} // namespace gb

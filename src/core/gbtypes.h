/*
    Canonical C++20 vocabulary types for GPSBabel.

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

#ifndef GBTYPES_H
#define GBTYPES_H

#include <algorithm>
#include <bit>
#include <cctype>
#include <charconv>
#include <chrono>
#include <cmath>
#include <compare>
#include <cstdarg>
#include <cstdint>
#include <cstdio>
#include <cstring>
#include <filesystem>
#include <format>
#include <functional>
#include <limits>
#include <string>
#include <string_view>
#include <time.h>
#include <type_traits>
#include <utility>
#include <vector>

#ifdef _WIN32
#include "strptime.h"
#endif

namespace gb {

// Convert a UTF-8 byte string to std::filesystem::path without going through
// the Windows ANSI code page (ACP).
inline std::filesystem::path utf8_to_path(std::string_view s)
{
  return std::filesystem::path(
    std::u8string_view(reinterpret_cast<const char8_t*>(s.data()), s.size()));
}

inline std::string path_to_utf8(const std::filesystem::path& p)
{
  auto u8 = p.u8string();
  return std::string(reinterpret_cast<const char*>(u8.data()), u8.size());
}

namespace detail {

// The one definition of ASCII case folding.  See the T3.5 entry in
// BALANCE_SHEET.md: we fold the ASCII letters and leave every other byte
// alone, on purpose, so that the answer does not depend on the locale.
// Doing it here rather than with std::tolower() is what keeps toLower()
// and case_ignore_equal() from disagreeing with each other -- in a locale
// whose LC_CTYPE is not "C", the C library maps 'I' to a dotless i.
inline char ascii_lower(char c) noexcept
{
  return (c >= 'A' && c <= 'Z') ? static_cast<char>(c + ('a' - 'A')) : c;
}

inline char ascii_upper(char c) noexcept
{
  return (c >= 'a' && c <= 'z') ? static_cast<char>(c - ('a' - 'A')) : c;
}

} // namespace detail

class string : public std::string {
public:
  using std::string::string;
  using std::string::operator=;
  string(std::string_view sv) : std::string(sv) {}
  string(const char* c) : std::string(c ? c : "") {}
  string(const std::string& s) : std::string(s) {}
  string(std::string&& s) noexcept : std::string(std::move(s)) {}

private:
  // A value may only be handed to a C variadic function if it has an
  // unambiguous representation in a varargs slot.  std::string_view is the
  // classic trap: it has no c_str(), so it used to reach vsnprintf() as a
  // pointer/length pair and was read back as a bare pointer, which crashed.
  // Reject such types at compile time instead of at run time.
  template <typename T, typename = void>
  struct has_c_str : std::false_type {};
  template <typename T>
  struct has_c_str<T, std::void_t<decltype(std::declval<const T&>().c_str())>>
      : std::true_type {};

  template <typename T>
  static constexpr bool is_printf_arg() {
    if constexpr (std::is_array_v<T>) {
      return std::is_convertible_v<const T&, const char*>;
    } else if constexpr (has_c_str<T>::value) {
      return true;
    } else {
      return std::is_arithmetic_v<T> || std::is_enum_v<T> ||
             std::is_pointer_v<T>;
    }
  }

  template <typename T>
  static decltype(auto) unwrap_arg(const T& val) {
    if constexpr (requires { val.c_str(); }) {
      return val.c_str();
    } else {
      return val;
    }
  }

  static string asprintf_c(const char* fmt, ...) {
    char buf[1024];
    va_list args;
    va_start(args, fmt);
    int n = vsnprintf(buf, sizeof(buf), fmt, args);
    va_end(args);
    if (n < 0) {
      return string();
    }
    if (n < static_cast<int>(sizeof(buf))) {
      return string(buf);
    }
    string result(n, '\0');
    va_start(args, fmt);
    vsnprintf(result.data(), n + 1, fmt, args);
    va_end(args);
    return result;
  }

// Diagnostics for a rejected format string.  This lives here rather than in
  // the logging layer because gbtypes.h must not depend on it.
  static void report_bad_format(std::string_view fmt, const std::string& reason) {
    std::fprintf(stderr, "gpsbabel: refusing to format \"%.*s\": %s.\n",
                 static_cast<int>(fmt.size()), fmt.data(), reason.c_str());
  }

 public:
  // The parts of one conversion specification in a printf-style format
  // string.
  struct printf_spec {
    char conversion{'?'};      // the conversion character
    std::string_view length;   // the length modifier, if any
    int stars{0};              // number of '*' width/precision specifiers
    size_t end{0};             // the offset just past the conversion character
    bool literal_percent{false};  // the specification is exactly "%%"
  };

  // What a printf-style format string asks of its arguments.
  struct printf_format {
    int conversions{0};                  // number of conversion specifications
    int stars{0};                        // number of '*' width/precision specifiers
    bool writes_through_pointer{false};  // '%n'
    bool incomplete_spec{false};         // trailing '%' or length modifier with no conversion
    char bad_conversion{'\0'};           // a conversion we do not allow, if any
  };

  // The conversions we allow in a printf format string.
  //
  // The goal is "allow reasonable printing of data": a number, a
  // string, a character.  A conversion that cannot mean anything here --
  // a pointer, errno, a specifier the C library does not have -- is a
  // mistake in the format string, and we say so rather than print
  // something surprising.  See the T3.9 entry in BALANCE_SHEET.md.
  //
  // Note that this says nothing about the strftime conversions: a
  // format string that is a strftime format is not a printf format, and
  // the two are told apart by the field that uses it, not here.
  static bool printf_conversion_is_sane(char c) {
    switch (c) {
    case 'd': case 'i': case 'u': case 'o': case 'x': case 'X':  // integers
    case 'f': case 'F': case 'e': case 'E': case 'g': case 'G':  // floats
    case 'a': case 'A':                                          // hex float
    case 'c':                                                   // a character
    case 's':                                                   // a string
      return true;
    default:
      return false;
    }
  }

  // Parse the conversion specification that starts at fmt[start], which
  // must be a '%'.
  //
  // This understands the syntax of a conversion -- flags, field width,
  // precision, length modifier -- but says nothing about whether the
  // conversion is one the caller can honor.  That is a question for the
  // dialect: the printf dialect and the ddmm dialect in xcsv.cc allow
  // different sets of conversions.
  //
  // An escaped percent sign ("%%") is reported as a specification with
  // literal_percent set; it consumes no argument.  A '%' that introduces
  // nothing at all -- one at the end of the string, or one followed by a
  // length modifier and no conversion character -- is not a conversion at
  // all, and is reported by returning false.
  static bool parse_printf_spec(std::string_view fmt, size_t start,
                                 printf_spec* spec) {
    size_t i = start + 1;
    if (i >= fmt.size()) {
      return false;  // a '%' at the end of the string
    }
    spec->stars = 0;
    if (fmt[i] == '%') {
      spec->conversion = '%';
      spec->length = std::string_view();
      spec->stars = 0;
      spec->end = i + 1;
      spec->literal_percent = true;
      return true;
    }
    const size_t decorated = i;
    while (i < fmt.size() && (fmt[i] == '-' || fmt[i] == '+' ||
                              fmt[i] == ' ' || fmt[i] == '#' ||
                              fmt[i] == '0')) {
      ++i;
    }
    if (i < fmt.size() && fmt[i] == '*') {
      ++spec->stars;
      ++i;
    } else {
      while (i < fmt.size() &&
             std::isdigit(static_cast<unsigned char>(fmt[i]))) {
        ++i;
      }
    }
    if (i < fmt.size() && fmt[i] == '.') {
      ++i;
      if (i < fmt.size() && fmt[i] == '*') {
        ++spec->stars;
        ++i;
      } else {
        while (i < fmt.size() &&
               std::isdigit(static_cast<unsigned char>(fmt[i]))) {
          ++i;
        }
      }
    }
    const size_t length_start = i;
    while (i < fmt.size() && (fmt[i] == 'h' || fmt[i] == 'l' ||
                              fmt[i] == 'L' || fmt[i] == 'q' ||
                              fmt[i] == 'j' || fmt[i] == 'z' ||
                              fmt[i] == 't')) {
      ++i;
    }
    spec->length = fmt.substr(length_start, i - length_start);
    if (i >= fmt.size()) {
      return false;  // a length modifier with no conversion character
    }
    spec->conversion = fmt[i];
    spec->end = i + 1;
    // The C standard says the complete conversion specification of an
    // escaped percent sign must be "%%".  A percent sign with anything in
    // front of it is not an escape; it is a mistake, and it is reported
    // as a conversion of '%' so the caller can say so.
    spec->literal_percent = (spec->conversion == '%' && i == decorated);
    return true;
  }

  // Scan a printf-style format string.  This understands flags, field width,
  // precision and length modifiers, which is everything the xcsv styles and
  // the format writers in this tree use.
  static printf_format scan_printf_format(std::string_view fmt) noexcept {
    printf_format info;
    size_t i = 0;
    while (i < fmt.size()) {
      const size_t percent = fmt.find('%', i);
      if (percent == std::string_view::npos) {
        break;
      }
      printf_spec spec;
      if (!parse_printf_spec(fmt, percent, &spec)) {
        info.incomplete_spec = true;
        break;
      }
      i = spec.end;
      if (spec.literal_percent) {
        continue;  // an escaped percent sign is not a conversion
      }
      if (spec.conversion == 'n') {
        info.writes_through_pointer = true;
      } else if (!printf_conversion_is_sane(spec.conversion) &&
                 info.bad_conversion == '\0') {
        info.bad_conversion = spec.conversion;
      }
      ++info.conversions;
      info.stars += spec.stars;
    }
    return info;
  }

  // True if fmt can be used with arg_count arguments without reading or
  // writing out of bounds.  Format strings may come from untrusted data
  // files (xcsv style files), so this is not a theoretical concern.
  static bool printf_format_is_safe(std::string_view fmt, size_t arg_count,
                                    std::string* reason = nullptr) {
    const printf_format info = scan_printf_format(fmt);
    if (info.writes_through_pointer) {
      if (reason != nullptr) {
        *reason = "format string contains '%n', which writes through a pointer";
      }
      return false;
    }
    if (info.incomplete_spec) {
      if (reason != nullptr) {
        *reason = "format string contains an incomplete '%' conversion specification";
      }
      return false;
    }
    if (info.bad_conversion != '\0') {
      if (reason != nullptr) {
        *reason = std::string("format string contains the conversion '") +
                  info.bad_conversion +
                  "', which cannot mean anything here";
      }
      return false;
    }
    const size_t required = static_cast<size_t>(info.conversions) +
                            static_cast<size_t>(info.stars);
    if (required > arg_count) {
      if (reason != nullptr) {
        *reason = "format string consumes " + std::to_string(required) +
                  " argument(s) but only " + std::to_string(arg_count) +
                  " were supplied";
      }
      return false;
    }
    return true;
  }

  template <typename... Args>
  static string asprintf(std::string_view fmt, const Args&... args) {
    static_assert(
        (... && is_printf_arg<Args>()),
        "gb::string::asprintf: the argument type is not representable in a C "
        "varargs slot.  Pass a type with c_str(), an arithmetic type, or a "
        "pointer; never std::string_view.");
    std::string reason;
    if (!printf_format_is_safe(fmt, sizeof...(Args), &reason)) {
      report_bad_format(fmt, reason);
      return string();
    }
    std::string fmt_str(fmt);
    return asprintf_c(fmt_str.c_str(), unwrap_arg(args)...);
  }

  template <typename... Args>
  static string asprintf(const char* fmt, const Args&... args) {
    static_assert(
        (... && is_printf_arg<Args>()),
        "gb::string::asprintf: the argument type is not representable in a C "
        "varargs slot.  Pass a type with c_str(), an arithmetic type, or a "
        "pointer; never std::string_view.");
    const std::string_view view =
        fmt == nullptr ? std::string_view() : std::string_view(fmt);
    std::string reason;
    if (!printf_format_is_safe(view, sizeof...(Args), &reason)) {
      report_bad_format(view, reason);
      return string();
    }
    if constexpr (sizeof...(Args) == 0) {
      // A format with no conversions in it still has to be expanded: an
      // escaped percent sign is one percent sign, not two.  The check
      // above guarantees that there is nothing for printf to read.
      return asprintf_c(fmt ? fmt : "");
    } else {
      return asprintf_c(fmt ? fmt : "", unwrap_arg(args)...);
    }
  }



  operator std::string_view() const noexcept { return std::string_view(data(), size()); }
  operator std::filesystem::path() const { return utf8_to_path(std::string_view(data(), size())); }

  // std::string calls this empty(), which reads as a verb as well as an
  // adjective.  isEmpty() is the name the call sites already use, and it
  // says which one is meant.
  [[nodiscard]] bool isEmpty() const noexcept { return empty(); }

  string mid(size_t pos, size_t count = npos) const {
    return (pos < size()) ? string(substr(pos, count)) : string();
  }

  string left(size_t n) const {
    return string(substr(0, n));
  }

  string right(size_t n) const {
    return (n >= size()) ? *this : string(substr(size() - n));
  }

  void chop(size_t n) {
    if (n >= size()) {
      clear();
    } else {
      resize(size() - n);
    }
  }

  string remove(size_t pos, size_t n) const {
    string res = *this;
    if (pos < res.size()) {
      res.erase(pos, n);
    }
    return res;
  }

  static constexpr bool is_ascii_space(unsigned char c) {
    return c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\v' || c == '\f';
  }

  string simplified() const {
    string res;
    bool in_space = false;
    auto start = std::find_if_not(begin(), end(), [](char c) { return is_ascii_space(static_cast<unsigned char>(c)); });
    auto stop = std::find_if_not(rbegin(), rend(), [](char c) { return is_ascii_space(static_cast<unsigned char>(c)); }).base();
    for (auto it = start; it < stop; ++it) {
      if (is_ascii_space(static_cast<unsigned char>(*it))) {
        if (!in_space) {
          res.push_back(' ');
          in_space = true;
        }
      } else {
        res.push_back(*it);
        in_space = false;
      }
    }
    return res;
  }

  string trimmed() const {
    auto start = std::find_if_not(begin(), end(), [](char c) { return is_ascii_space(static_cast<unsigned char>(c)); });
    auto stop = std::find_if_not(rbegin(), rend(), [](char c) { return is_ascii_space(static_cast<unsigned char>(c)); }).base();
    return (start < stop) ? string(std::string(start, stop)) : string();
  }

  // Case conversion is ASCII only, and that is a choice, not an
  // oversight.  We are an ASCII-first program: a byte that is not an
  // ASCII letter is not a letter we know how to fold, so we leave it
  // alone.  Qt's toUpper() and toLower() were Unicode-aware, and this
  // is the place where we gave that up.
  //
  // Doing the folding ourselves, rather than through <cctype>, also
  // makes the answer the same in every locale: the C library's
  // tolower() is not, and in a Turkish locale it maps 'I' to a dotless
  // i.  We would rather be boring than surprising.
  string toLower() const {
    string res = *this;
    std::transform(res.begin(), res.end(), res.begin(), detail::ascii_lower);
    return res;
  }

  string toUpper() const {
    string res = *this;
    std::transform(res.begin(), res.end(), res.begin(), detail::ascii_upper);
    return res;
  }

    long long toLongLong(bool* ok = nullptr, int base = 10) const {
    long long value = 0;
    auto [ptr, ec] = std::from_chars(data(), data() + size(), value, base);
    if (ok) *ok = (ec == std::errc() && ptr == data() + size());
    return value;
  }

  int toInt(bool* ok = nullptr, int base = 10) const {
    int value = 0;
    auto [ptr, ec] = std::from_chars(data(), data() + size(), value, base);
    if (ok) *ok = (ec == std::errc() && ptr == data() + size());
    return value;
  }

  float toFloat(bool* ok = nullptr) const {
    try {
      size_t pos;
      float value = std::stof(*this, &pos);
      if (ok) *ok = (pos == size());
      return value;
    } catch (...) {
      if (ok) *ok = false;
      return 0.0f;
    }
  }

  double toDouble(bool* ok = nullptr) const {
    try {
      size_t pos;
      double value = std::stod(*this, &pos);
      if (ok) *ok = (pos == size());
      return value;
    } catch (...) {
      if (ok) *ok = false;
      return 0.0;
    }
  }
  bool contains(char c) const { return find(c) != npos; }
  bool contains(std::string_view sv) const { return find(sv) != npos; }

  string toHtmlEscaped() const {
    string res;
    res.reserve(size());
    for (char c : *this) {
      switch (c) {
      case '&': res += "&amp;"; break;
      case '<': res += "&lt;"; break;
      case '>': res += "&gt;"; break;
      case '"': res += "&quot;"; break;
      default: res += c; break;
      }
    }
    return res;
  }

  // replace() is the pure, Qt-style "replace every occurrence", which
  // returns a copy and leaves the original alone.  std::string's
  // replace() is the opposite: it mutates in place.  Having both under
  // one name meant a caller could not tell from the call which one they
  // got, so the base class overloads are deliberately not inherited
  // here.  Every replace() below is pure.
  string replace(char old_c, char new_c) const {
    string res = *this;
    std::replace(res.begin(), res.end(), old_c, new_c);
    return res;
  }

  string replace(std::string_view from, std::string_view to) const {
    if (from.empty()) return *this;
    string res;
    size_type last_pos = 0;
    size_type find_pos = 0;
    while ((find_pos = find(from, last_pos)) != npos) {
      res.append(*this, last_pos, find_pos - last_pos);
      res.append(to);
      last_pos = find_pos + from.size();
    }
    res.append(*this, last_pos, size() - last_pos);
    return res;
  }

  // Replace the count characters at pos with s.  Pure, like the other
  // replace() overloads: it returns a copy and leaves the original
  // alone.
  string replace(size_type pos, size_type count, std::string_view s) const {
    string res = *this;
    static_cast<std::string&>(res).replace(pos, count, s);
    return res;
  }

  std::vector<gb::string> split(char separator, bool keepEmpty = true) const {
    std::vector<gb::string> result;
    size_t start = 0;
    size_t end = find(separator);
    while (end != std::string::npos) {
      if (keepEmpty || start != end) {
        result.emplace_back(substr(start, end - start));
      }
      start = end + 1;
      end = find(separator, start);
    }
    if (keepEmpty || start != size()) {
      result.emplace_back(substr(start));
    }
    return result;
  }

  template <typename Container>
  static gb::string join(const Container& items, std::string_view sep) {
    gb::string res;
    bool first = true;
    for (const auto& item : items) {
      if (!first) {
        res.append(sep);
      }
      res.append(item);
      first = false;
    }
    return res;
  }

  static gb::string fromLatin1(std::string_view latin1) {
    gb::string utf8;
    utf8.reserve(latin1.size());
    for (unsigned char c : latin1) {
      if (c < 0x80) {
        utf8.push_back(static_cast<char>(c));
      } else {
        utf8.push_back(static_cast<char>(0xC0 | (c >> 6)));
        utf8.push_back(static_cast<char>(0x80 | (c & 0x3F)));
      }
    }
    return utf8;
  }

  static gb::string fromLatin1(const char* s) {
    return s ? fromLatin1(std::string_view(s)) : gb::string();
  }

  std::string toLatin1(char replacement = '?') const {
    std::string latin1;
    latin1.reserve(size());
    for (size_t i = 0; i < size(); ) {
      unsigned char c = static_cast<unsigned char>((*this)[i]);
      if (c < 0x80) {
        latin1.push_back(static_cast<char>(c));
        ++i;
      } else if ((c & 0xE0) == 0xC0 && (i + 1 < size())) {
        unsigned char c2 = static_cast<unsigned char>((*this)[i + 1]);
        if ((c2 & 0xC0) == 0x80) {
          uint32_t codepoint = ((c & 0x1F) << 6) | (c2 & 0x3F);
          if (codepoint <= 0xFF) {
            latin1.push_back(static_cast<char>(codepoint));
          } else {
            latin1.push_back(replacement);
          }
          i += 2;
        } else {
          latin1.push_back(replacement);
          ++i;
        }
      } else if ((c & 0xF0) == 0xE0 && (i + 2 < size())) {
        latin1.push_back(replacement);
        i += 3;
      } else if ((c & 0xF8) == 0xF0 && (i + 3 < size())) {
        latin1.push_back(replacement);
        i += 4;
      } else {
        latin1.push_back(replacement);
        ++i;
      }
    }
    return latin1;
  }

  static gb::string fromUtf16(const void* data, size_t size_bytes, bool big_endian) {
    gb::string utf8;
    const unsigned char* p = static_cast<const unsigned char*>(data);
    size_t num_units = size_bytes / 2;
    utf8.reserve(num_units);
    size_t i = 0;
    while (i < num_units) {
      uint16_t u = big_endian ? ((p[2 * i] << 8) | p[2 * i + 1])
                              : (p[2 * i] | (p[2 * i + 1] << 8));
      ++i;
      uint32_t cp = u;
      if (u >= 0xD800 && u <= 0xDBFF && i < num_units) {
        uint16_t low = big_endian ? ((p[2 * i] << 8) | p[2 * i + 1])
                                  : (p[2 * i] | (p[2 * i + 1] << 8));
        if (low >= 0xDC00 && low <= 0xDFFF) {
          cp = 0x10000 + (((u - 0xD800) << 10) | (low - 0xDC00));
          ++i;
        }
      }
      if (cp < 0x80) {
        utf8.push_back(static_cast<char>(cp));
      } else if (cp < 0x800) {
        utf8.push_back(static_cast<char>(0xC0 | (cp >> 6)));
        utf8.push_back(static_cast<char>(0x80 | (cp & 0x3F)));
      } else if (cp < 0x10000) {
        utf8.push_back(static_cast<char>(0xE0 | (cp >> 12)));
        utf8.push_back(static_cast<char>(0x80 | ((cp >> 6) & 0x3F)));
        utf8.push_back(static_cast<char>(0x80 | (cp & 0x3F)));
      } else {
        utf8.push_back(static_cast<char>(0xF0 | (cp >> 18)));
        utf8.push_back(static_cast<char>(0x80 | ((cp >> 12) & 0x3F)));
        utf8.push_back(static_cast<char>(0x80 | ((cp >> 6) & 0x3F)));
        utf8.push_back(static_cast<char>(0x80 | (cp & 0x3F)));
      }
    }
    return utf8;
  }

  static gb::string number(double val, char format = 'g', int precision = 6) {
    switch (format) {
      case 'f':
      case 'F': {
        if (precision >= 0 && precision <= 18 && std::isfinite(val)) {
          // std::format uses round-half-to-even.
          // Qt (QString::number / double-conversion) uses round-half-away-from-zero
          // for exact decimal ties.
          // In base 10, val * 10^precision is an exact half (integer + 0.5)
          // iff the reduced denominator of val in base 2 is exactly 2^(precision + 1).
          uint64_t bits;
          std::memcpy(&bits, &val, sizeof(bits));
          uint64_t mantissa = (bits & 0x000FFFFFFFFFFFFFULL);
          int exp = static_cast<int>((bits >> 52) & 0x7FF);

          if (exp != 0 && exp != 0x7FF) {
            mantissa |= (1ULL << 52);
            int unscaled_exp = exp - 1023;
            int tz = std::countr_zero(mantissa);
            int denom_pow = 52 - unscaled_exp - tz;

            if (denom_pow == precision + 1) {
              double target = val > 0 ? 1e300 : -1e300;
              double nudged = std::nextafter(val, target);
              return format == 'f'
                         ? gb::string(std::format("{:.{}f}", nudged, precision))
                         : gb::string(std::format("{:.{}F}", nudged, precision));
            }
          }
        }
        return format == 'f'
                   ? gb::string(std::format("{:.{}f}", val, precision))
                   : gb::string(std::format("{:.{}F}", val, precision));
      }
      case 'e':
        return gb::string(std::format("{:.{}e}", val, precision));
      case 'E':
        return gb::string(std::format("{:.{}E}", val, precision));
      case 'G':
        return gb::string(std::format("{:.{}G}", val, precision));
      case 'g':
      default:
        return gb::string(std::format("{:.{}g}", val, precision));
    }
  }

  static gb::string number(float val, char format = 'g', int precision = 6) {
    return number(static_cast<double>(val), format, precision);
  }

  template <typename T>
  requires (std::is_integral_v<T> && !std::is_same_v<T, bool> && !std::is_same_v<T, char>)
  static gb::string number(T val) {
    return gb::string(std::to_string(val));
  }
};

} // namespace gb

template <>
struct std::formatter<gb::string> : std::formatter<std::string_view> {
  auto format(const gb::string& s, std::format_context& ctx) const {
    return std::formatter<std::string_view>::format(std::string_view(s), ctx);
  }
};

namespace gb {

// The tick of std::chrono::system_clock::time_point is
// implementation-defined: nanoseconds on libstdc++ (Linux), microseconds
// on libc++ (macOS), 100 nanoseconds on MSVC.  That is a factor of a
// thousand in the *range* of instants we can represent between the
// platforms we build for -- with a nanosecond tick an int64 holds about
// 292 years, with a millisecond tick it holds about 292,000 -- and it
// changes silently: a timestamp in the year 3000 is stored correctly on
// macOS and wraps around to a different date on Linux.
//
// Pick the tick here instead of inheriting the platform's.  Milliseconds
// is the resolution gb::Time has anyway, so nothing is lost, and every
// platform then covers the same span.
using TimePoint = std::chrono::time_point<std::chrono::system_clock, std::chrono::milliseconds>;

namespace detail {

// strftime() does not NUL-terminate its output when the result does not fit
// in the buffer it was given, and the only way to notice is to check the
// return value.  Grow the buffer until the result fits.
inline gb::string strftime_safe(const char* fmt, const struct tm& tm_buf) {
  if (fmt == nullptr || fmt[0] == '\0') {
    return gb::string();
  }
  // glibc's strftime("%Y") omits leading zeros for years < 1000 (e.g. "1"
  // instead of "0001"), and MSVC's strftime() rejects the POSIX/GNU "%-d"
  // flag with an invalid-parameter abort. Expand unescaped %Y and %-d
  // ourselves so all platforms agree.
  std::string expanded_fmt;
  const char* active_fmt = fmt;
  if (std::strstr(fmt, "%Y") != nullptr || std::strstr(fmt, "%-d") != nullptr) {
    const std::string yr = std::format("{:04d}", tm_buf.tm_year + 1900);
    const std::string mday = std::to_string(tm_buf.tm_mday);
    expanded_fmt.reserve(std::strlen(fmt) + 8);
    for (const char* p = fmt; *p != '\0'; ++p) {
      if (*p == '%' && p[1] != '\0') {
        if (p[1] == '%') {
          expanded_fmt += "%%";
          ++p;
          continue;
        }
        if (p[1] == 'Y') {
          expanded_fmt += yr;
          ++p;
          continue;
        }
        if (p[1] == '-' && p[2] == 'd') {
          expanded_fmt += mday;
          p += 2;
          continue;
        }
      }
      expanded_fmt += *p;
    }
    active_fmt = expanded_fmt.c_str();
  }
  char stack_buf[128];
  if (const size_t n = strftime(stack_buf, sizeof(stack_buf), active_fmt, &tm_buf); n > 0) {
    return gb::string(stack_buf, n);
  }
  constexpr size_t kMaxBufSize = 64 * 1024;
  for (size_t size = 256; size <= kMaxBufSize; size *= 2) {
    std::vector<char> buf(size);
    const size_t n = strftime(buf.data(), buf.size(), active_fmt, &tm_buf);
    if (n > 0) {
      return gb::string(buf.data(), n);
    }
  }
  return gb::string();
}

} // namespace detail

inline bool case_ignore_equal(std::string_view s1, std::string_view s2)
{
  return std::ranges::equal(s1, s2, [](char a, char b) {
    return detail::ascii_lower(a) == detail::ascii_lower(b);
  });
}

// Where needle first appears in haystack, ignoring ASCII case, or
// std::string_view::npos.  This is the helper the call sites kept
// hand-rolling as haystack.toLower().find(needle.toLower()).
inline size_t case_ignore_find(std::string_view haystack,
                               std::string_view needle) noexcept
{
  if (needle.empty()) {
    return 0;  // as std::string::find() does
  }
  const auto it = std::search(haystack.begin(), haystack.end(),
                              needle.begin(), needle.end(),
                              [](char a, char b) {
                                return detail::ascii_lower(a) ==
                                       detail::ascii_lower(b);
                              });
  return (it == haystack.end()) ? std::string_view::npos
                                : static_cast<size_t>(it - haystack.begin());
}

inline bool case_ignore_starts_with(std::string_view str, std::string_view prefix)
{
  if (str.size() < prefix.size()) return false;
  return case_ignore_equal(str.substr(0, prefix.size()), prefix);
}

inline bool case_ignore_ends_with(std::string_view str, std::string_view suffix)
{
  if (str.size() < suffix.size()) return false;
  return case_ignore_equal(str.substr(str.size() - suffix.size()), suffix);
}

inline int case_ignore_compare(std::string_view s1, std::string_view s2)
{
  auto it1 = s1.begin();
  auto it2 = s2.begin();
  while (it1 != s1.end() && it2 != s2.end()) {
    int c1 = static_cast<unsigned char>(detail::ascii_lower(*it1));
    int c2 = static_cast<unsigned char>(detail::ascii_lower(*it2));
    if (c1 != c2) {
      return c1 - c2;
    }
    ++it1;
    ++it2;
  }
  if (it1 != s1.end()) return 1;
  if (it2 != s2.end()) return -1;
  return 0;
}

class Date {
  int year_{0};
  int month_{0};
  int day_{0};
  bool valid_{false};

public:
  Date() = default;
  Date(int y, int m, int d) : year_(y), month_(m), day_(d) {
    // A date that does not exist is not a date.  2023-02-29 used to be
    // accepted here and rolled over into March, so bad input came out as a
    // plausible looking lie.  An invalid Date says "there is no date here"
    // instead, which is what every reader of a date already knows how to
    // ask about.
    valid_ = (y > 0 && m >= 1 && m <= 12 && d >= 1 && d <= days_in_month(y, m));
  }

  static bool is_leap_year(int y) {
    return (y % 4 == 0 && y % 100 != 0) || (y % 400 == 0);
  }

  static int days_in_month(int y, int m) {
    static constexpr int kMonthDays[] = {31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31};
    if (m < 1 || m > 12) {
      return 0;
    }
    if (m == 2 && is_leap_year(y)) {
      return 29;
    }
    return kMonthDays[m - 1];
  }

  bool isValid() const { return valid_; }
  int year() const { return year_; }
  int month() const { return month_; }
  int day() const { return day_; }
  auto operator<=>(const Date&) const = default;

  int64_t toJulianDay() const {
    if (!isValid()) return 0;
    int a = (14 - month_) / 12;
    int y = year_ + 4800 - a;
    int m = month_ + 12 * a - 3;
    return day_ + (153 * m + 2) / 5 + 365 * y + y / 4 - y / 100 + y / 400 - 32045;
  }

  static Date fromJulianDay(int64_t jd) {
    int64_t a = jd + 32044;
    int64_t b = (4 * a + 3) / 146097;
    int64_t c = a - (146097 * b) / 4;
    int64_t d = (4 * c + 3) / 1461;
    int64_t e = c - (1461 * d) / 4;
    int64_t m = (5 * e + 2) / 153;
    int day = static_cast<int>(e - (153 * m + 2) / 5 + 1);
    int month = static_cast<int>(m + 3 - 12 * (m / 10));
    int year = static_cast<int>(100 * b + d - 4800 + m / 10);
    return Date(year, month, day);
  }

  [[nodiscard]] Date addDays(int64_t days) const {
    if (!isValid()) return Date();
    return fromJulianDay(toJulianDay() + days);
  }

  gb::string toString(std::string_view fmt = "%Y-%m-%d") const {
    if (!isValid()) return "";
    struct tm tm_buf{};
    tm_buf.tm_year = year_ - 1900;
    tm_buf.tm_mon = month_ - 1;
    tm_buf.tm_mday = day_;
    // tm_wday and tm_yday are not implied by the assignments above, but %A,
    // %a, %j, %u, %w, %U, %W, %G and %V all depend on them.  Derive them
    // from the Julian Day so the answer does not depend on the local time
    // zone or on mktime()'s daylight saving handling.
    const int64_t jd = toJulianDay();
    tm_buf.tm_wday = static_cast<int>((jd + 1) % 7);  // 0 == Sunday
    tm_buf.tm_yday = static_cast<int>(jd - Date(year_, 1, 1).toJulianDay());
    std::string fmt_str(fmt);
    return detail::strftime_safe(fmt_str.c_str(), tm_buf);
  }

  static Date fromString(std::string_view str, const char* format) {
    struct tm stm{};
    stm.tm_sec = -1; stm.tm_min = -1; stm.tm_hour = -1;
    stm.tm_mday = -1; stm.tm_mon = -1; stm.tm_year = -1;
    stm.tm_wday = -1; stm.tm_yday = -1; stm.tm_isdst = -1;
    std::string s(str);
    const char* remaining = strptime(s.c_str(), format, &stm);
    if (remaining && stm.tm_year != -1 && stm.tm_mon != -1 && stm.tm_mday != -1) {
      // strptime() already applies the POSIX sliding window to a two digit
      // year (%y: 69-99 -> 1969-1999, 00-68 -> 2000-2068).  A four digit
      // year (%Y) must not be slid, or 1969 would become 2069.
      return Date(stm.tm_year + 1900, stm.tm_mon + 1, stm.tm_mday);
    }
    return Date();
  }
};

class Time {
  int hour_{0};
  int min_{0};
  int sec_{0};
  int msec_{0};
  bool valid_{false};

public:
  Time() = default;
  Time(int h, int m, int s, int ms = 0) : hour_(h), min_(m), sec_(s), msec_(ms) {
    valid_ = (h >= 0 && h < 24 && m >= 0 && m < 60 && s >= 0 && s < 60 && ms >= 0 && ms < 1000);
  }

  bool isValid() const { return valid_; }
  int hour() const { return hour_; }
  int minute() const { return min_; }
  int second() const { return sec_; }
  int msec() const { return msec_; }
  int toSecsSinceStartOfDay() const { return hour_ * 3600 + min_ * 60 + sec_; }
  int toMSecsSinceStartOfDay() const { return toSecsSinceStartOfDay() * 1000 + msec_; }
  static Time fromMSecsSinceStartOfDay(int64_t ms) {
    const int64_t kDayMs = 86400000;
    ms = (ms % kDayMs + kDayMs) % kDayMs;
    int h = ms / 3600000;
    ms %= 3600000;
    int m = ms / 60000;
    ms %= 60000;
    int s = ms / 1000;
    int rem_ms = ms % 1000;
    return Time(h, m, s, rem_ms);
  }
  auto operator<=>(const Time&) const = default;

  static Time fromString(std::string_view str, const char* format) {
    struct tm stm{};
    stm.tm_sec = -1; stm.tm_min = -1; stm.tm_hour = -1;
    stm.tm_mday = -1; stm.tm_mon = -1; stm.tm_year = -1;
    stm.tm_wday = -1; stm.tm_yday = -1; stm.tm_isdst = -1;
    std::string s(str);
    const char* remaining = strptime(s.c_str(), format, &stm);
    if (remaining && stm.tm_hour != -1 && stm.tm_min != -1 && stm.tm_sec != -1) {
      if (*remaining == '.') {
        const char* p = remaining + 1;
        if (*p == '\0') {
          return Time(stm.tm_hour, stm.tm_min, stm.tm_sec, 0);
        }
        double frac = 0.0;
        double div = 10.0;
        while (*p >= '0' && *p <= '9') {
          frac += (*p - '0') / div;
          div *= 10.0;
          ++p;
        }
        if (*p == '\0') {
          int msec = static_cast<int>(std::round(frac * 1000.0));
          if (msec >= 1000) {
            int64_t total_ms = (static_cast<int64_t>(stm.tm_hour) * 3600 +
                                static_cast<int64_t>(stm.tm_min) * 60 +
                                static_cast<int64_t>(stm.tm_sec)) * 1000 + msec;
            return fromMSecsSinceStartOfDay(total_ms);
          }
          return Time(stm.tm_hour, stm.tm_min, stm.tm_sec, msec);
        }
      } else if (*remaining == '\0') {
        return Time(stm.tm_hour, stm.tm_min, stm.tm_sec, 0);
      }
    }
    return Time();
  }

  Time addMSecs(int ms) const {
    if (!valid_) return Time();
    int64_t total_ms = (int64_t(hour_) * 3600 + min_ * 60 + sec_) * 1000 + msec_ + ms;
    const int64_t kDayMs = 86400000;
    total_ms = (total_ms % kDayMs + kDayMs) % kDayMs;
    int h = total_ms / 3600000;
    total_ms %= 3600000;
    int m = total_ms / 60000;
    total_ms %= 60000;
    int s = total_ms / 1000;
    int rem_ms = total_ms % 1000;
    return Time(h, m, s, rem_ms);
  }
};

class DateTime {
  TimePoint tp_;
  bool valid_ = false;
  bool is_utc_ = true;

  // Seconds to milliseconds, clamped to what the millisecond tick can
  // hold.  secs * 1000 overflows an int64 for |secs| beyond 9.2e15,
  // which is the same bound as the range of instants we can represent,
  // so clamp rather than overflow.
  [[nodiscard]] static int64_t secs_to_msecs(int64_t secs) {
    constexpr int64_t kMaxSecs = std::numeric_limits<int64_t>::max() / 1000;
    constexpr int64_t kMinSecs = std::numeric_limits<int64_t>::min() / 1000;
    if (secs > kMaxSecs) {
      return kMaxSecs * 1000;
    }
    if (secs < kMinSecs) {
      return kMinSecs * 1000;
    }
    return secs * 1000;
  }

public:
  DateTime() = default;

  auto operator<=>(const DateTime& other) const {
    if (!valid_ && !other.valid_) return std::strong_ordering::equal;
    if (!valid_) return std::strong_ordering::less;
    if (!other.valid_) return std::strong_ordering::greater;
    return tp_ <=> other.tp_;
  }
  bool operator==(const DateTime& other) const {
    if (!valid_ && !other.valid_) return true;
    if (!valid_ || !other.valid_) return false;
    return tp_ == other.tp_;
  }

  DateTime(const Date& d, const Time& t) {
    if (!d.isValid() || !t.isValid()) {
      valid_ = false;
      return;
    }
    // Unix epoch 1970-01-01 is Julian Day 2440588
    int64_t days_since_epoch = d.toJulianDay() - 2440588LL;
    int64_t ms = days_since_epoch * 86400000LL
               + t.hour() * 3600000LL
               + t.minute() * 60000LL
               + t.second() * 1000LL
               + t.msec();
    tp_ = TimePoint(std::chrono::milliseconds(ms));
    valid_ = true;
    is_utc_ = true;
  }


  // Build an instant from a date and a time of day.  A date is required:
  // a time of day with no date is not an instant, and inventing a date
  // for it (the epoch used to be invented here) makes the invention
  // visible in the output.  A caller that has a time of day and no date
  // keeps the two apart; see Waypoint::creation_time_of_day.
  static DateTime make_datetime(const Date& date, const Time& time, bool is_localtime, bool force_utc, int utc_offset) {
    if (!date.isValid()) {
      return {};
    }
    Time t = time.isValid() ? time : Time(0, 0, 0, 0);

    DateTime dt(date, t);
    if (!dt.isValid()) return {};

    if (is_localtime) {
      if (force_utc) {
        dt = dt.addSecs(-utc_offset);
      } else {
        // convert local time to utc via system tz offset
        struct tm stm{};
        stm.tm_year = date.year() - 1900;
        stm.tm_mon = date.month() - 1;
        stm.tm_mday = date.day();
        stm.tm_hour = t.hour();
        stm.tm_min = t.minute();
        stm.tm_sec = t.second();
        stm.tm_isdst = -1;
        time_t local_sec = mktime(&stm);
        if (local_sec != -1) {
          dt.tp_ = TimePoint(std::chrono::milliseconds(local_sec * 1000LL + t.msec()));
        }
      }
    }
    return dt;
  }

  // Floor division.  Writing it as (a - b + 1) / b is the usual trick,
  // but that underflows at the bottom of the int64 range, which is
  // reachable now that the representable span is +/- 292,000 years.
  [[nodiscard]] static int64_t floor_div(int64_t a, int64_t b) {
    int64_t q = a / b;
    if ((a % b != 0) && ((a < 0) != (b < 0))) {
      --q;
    }
    return q;
  }

  [[nodiscard]] std::pair<int64_t, int> get_time_parts() const {
    int64_t ms = std::chrono::duration_cast<std::chrono::milliseconds>(tp_.time_since_epoch()).count();
    int64_t secs = floor_div(ms, 1000);
    int msec = ms >= 0 ? static_cast<int>(ms % 1000) : static_cast<int>((ms % 1000 + 1000) % 1000);
    return {secs, msec};
  }

  // The date and the time of day in the zone this value is to be
  // displayed in, which is what toString() shows and what QDateTime's
  // date() and time() returned.  The date of an instant is not the same
  // thing in every zone: the same moment can be on two different dates
  // in two different zones, and a caller that has asked for local time
  // wants the local date.
  //
  // A DateTime is an instant plus the zone it is to be shown in.  The
  // instant alone does not have a date until somebody says which zone
  // they are reading it in, and the zone is exactly what is_utc_ says.
  Date date() const {
    if (!valid_) return Date();
    if (is_utc_) {
      // The UTC date is arithmetic, and it is right over the whole range
      // we can hold a time in.
      const int64_t ms =
          std::chrono::duration_cast<std::chrono::milliseconds>(tp_.time_since_epoch()).count();
      const int64_t days_since_epoch = floor_div(ms, 86400000LL);
      return Date::fromJulianDay(days_since_epoch + 2440588LL);
    }
    // A local date is a question about the zone, and the zone is not
    // something arithmetic can answer.
    struct tm tm_buf{};
    if (!broken_down_time(static_cast<time_t>(get_time_parts().first), false, tm_buf)) return Date();
    return Date(tm_buf.tm_year + 1900, tm_buf.tm_mon + 1, tm_buf.tm_mday);
  }

  Time time() const {
    if (!valid_) return Time();
    const auto [secs, msec] = get_time_parts();
    if (is_utc_) {
      int64_t day_ms = secs % 86400;
      if (day_ms < 0) day_ms += 86400;
      const int hour = static_cast<int>(day_ms / 3600);
      day_ms %= 3600;
      const int min = static_cast<int>(day_ms / 60);
      day_ms %= 60;
      const int sec = static_cast<int>(day_ms);
      return Time(hour, min, sec, msec);
    }
    struct tm tm_buf{};
    if (!broken_down_time(static_cast<time_t>(secs), false, tm_buf)) return Time();
    return Time(tm_buf.tm_hour, tm_buf.tm_min, tm_buf.tm_sec, msec);
  }


  // Simple copy of current time
  static DateTime current() {
    DateTime dt;
    dt.tp_ = TimePoint(std::chrono::duration_cast<std::chrono::milliseconds>(
                            std::chrono::system_clock::now().time_since_epoch()));
    dt.valid_ = true;
    dt.is_utc_ = true;
    return dt;
  }

  bool isValid() const {
    return valid_;
  }

  int64_t toMSecsSinceEpoch() const {
    if (!valid_) return 0;
    return std::chrono::duration_cast<std::chrono::milliseconds>(tp_.time_since_epoch()).count();
  }

  int64_t toSecsSinceEpoch() const {
    if (!valid_) return 0;
    auto [secs, msec] = get_time_parts();
    return secs;
  }

  void setMSecsSinceEpoch(int64_t msecs) {
    if (msecs == 0) {
      valid_ = false;
      return;
    }
    tp_ = TimePoint(std::chrono::milliseconds(msecs));
    valid_ = true;
    is_utc_ = true;
  }

  void setSecsSinceEpoch(int64_t secs) {
    setMSecsSinceEpoch(secs_to_msecs(secs));
  }

  static DateTime fromMSecsSinceEpoch(int64_t msecs) {
    DateTime dt;
    if (msecs == 0) { // Legacy crutch: time_t == 0 is invalid
      dt.valid_ = false;
      return dt;
    }
    dt.tp_ = TimePoint(std::chrono::milliseconds(msecs));
    dt.valid_ = true;
    return dt;
  }

  static DateTime fromSecsSinceEpoch(int64_t secs) {
    return fromMSecsSinceEpoch(secs_to_msecs(secs));
  }

  DateTime toUTC() const {
    DateTime dt = *this;
    dt.is_utc_ = true;
    return dt;
  }

  DateTime toLocalTime() const {
    DateTime dt = *this;
    dt.is_utc_ = false;
    return dt;
  }

  DateTime addMSecs(int64_t msecs) const {
    if (!valid_) return *this;
    DateTime dt = *this;
    dt.tp_ += std::chrono::milliseconds(msecs);
    return dt;
  }

  DateTime addSecs(int64_t secs) const {
    return addMSecs(secs_to_msecs(secs));
  }

  DateTime addDays(int64_t days) const {
    constexpr int64_t kSecsPerDay = 86400;
    constexpr int64_t kMaxDays = std::numeric_limits<int64_t>::max() / (kSecsPerDay * 1000);
    constexpr int64_t kMinDays = std::numeric_limits<int64_t>::min() / (kSecsPerDay * 1000);
    if (days > kMaxDays) {
      return addMSecs(std::numeric_limits<int64_t>::max());
    }
    if (days < kMinDays) {
      return addMSecs(std::numeric_limits<int64_t>::min());
    }
    return addMSecs(days * kSecsPerDay * 1000);
  }
  // Mimic QDateTime's toPrettyString with trailing .000 stripped

  // Break a time down into the zone it is to be displayed in.
  // For UTC, compute fields arithmetically so pre-1970 and post-3000 dates
  // work on Windows (where MSVC gmtime_s fails for time_t < 0).
  [[nodiscard]] bool fill_tm(struct tm& tm_buf) const {
    if (is_utc_) {
      Date d = date();
      Time t = time();
      if (!d.isValid() || !t.isValid()) {
        return false;
      }
      const int64_t jdn = d.toJulianDay();
      const int64_t jan1_jdn = Date(d.year(), 1, 1).toJulianDay();
      tm_buf = {};
      tm_buf.tm_year = d.year() - 1900;
      tm_buf.tm_mon = d.month() - 1;
      tm_buf.tm_mday = d.day();
      tm_buf.tm_hour = t.hour();
      tm_buf.tm_min = t.minute();
      tm_buf.tm_sec = t.second();
      tm_buf.tm_wday = static_cast<int>(((jdn + 1) % 7 + 7) % 7);
      tm_buf.tm_yday = static_cast<int>(jdn - jan1_jdn);
      tm_buf.tm_isdst = 0;
      return true;
    }
    const int64_t secs = get_time_parts().first;
    return broken_down_time(static_cast<time_t>(secs), false, tm_buf);
  }

  // gmtime_r() and friends are C APIs that insist on a time_t.
  [[nodiscard]] static bool broken_down_time(time_t t, bool is_utc, struct tm& tm_buf) {
#ifdef _WIN32
    if (is_utc) { if (gmtime_s(&tm_buf, &t) != 0) return false; }
    else { if (localtime_s(&tm_buf, &t) != 0) return false; }
#else
    if (is_utc) { if (gmtime_r(&t, &tm_buf) == nullptr) return false; }
    else { if (localtime_r(&t, &tm_buf) == nullptr) return false; }
#endif
    return true;
  }

  // A literal 'Z' in a format string is the ISO 8601 Zulu designator, and
  // it is only true of a value that is in UTC.  Drop it from a local time
  // rather than claim a zone we are not in.  A 'Z' that is part of a
  // conversion specification (%Z, the zone name) is left alone.
  [[nodiscard]] std::string zulu_designator(std::string_view fmt) const {
    if (is_utc_) {
      return std::string(fmt);
    }
    std::string out;
    out.reserve(fmt.size());
    for (size_t i = 0; i < fmt.size(); ++i) {
      if (fmt[i] == '%' && i + 1 < fmt.size()) {
        out += fmt[i];
        out += fmt[++i];  // a conversion specification, or an escaped '%'
        continue;
      }
      if (fmt[i] != 'Z') {
        out += fmt[i];
      }
    }
    return out;
  }

  gb::string toString(std::string_view fmt = "%Y-%m-%dT%H:%M:%SZ") const {
    if (!valid_) return "";
    const int msec = get_time_parts().second;
    struct tm tm_buf{};
    if (!fill_tm(tm_buf)) return "";
    std::string fmt_str = zulu_designator(fmt);
    if (fmt.find(".zzz") != std::string_view::npos || fmt.find("%f") != std::string_view::npos) {
      std::string ms_str = std::format("{:03d}", msec);
      gb::string s = fmt_str;
      s = s.replace(".zzz", "." + ms_str);
      // Replace unescaped %f without corrupting %%f.
      std::string out;
      out.reserve(s.size() + 8);
      for (size_t i = 0; i < s.size(); ++i) {
        if (s[i] == '%' && i + 1 < s.size()) {
          if (s[i + 1] == '%') {
            out += "%%";
            ++i;
            continue;
          }
          if (s[i + 1] == 'f') {
            out += ms_str;
            ++i;
            continue;
          }
        }
        out += s[i];
      }
      return detail::strftime_safe(out.c_str(), tm_buf);
    }
    return detail::strftime_safe(fmt_str.c_str(), tm_buf);
  }

  gb::string toPrettyString() const {
    if (!valid_) return "";
    const int msec = get_time_parts().second;
    struct tm tm_buf{};
    if (!fill_tm(tm_buf)) return "";

    const char* zulu = is_utc_ ? "Z" : "";
    if (msec != 0) {
      return gb::string(std::format("{:04d}-{:02d}-{:02d}T{:02d}:{:02d}:{:02d}.{:03d}{}",
               tm_buf.tm_year + 1900, tm_buf.tm_mon + 1, tm_buf.tm_mday,
               tm_buf.tm_hour, tm_buf.tm_min, tm_buf.tm_sec, msec, zulu));
    }
    return gb::string(std::format("{:04d}-{:02d}-{:02d}T{:02d}:{:02d}:{:02d}{}",
             tm_buf.tm_year + 1900, tm_buf.tm_mon + 1, tm_buf.tm_mday,
             tm_buf.tm_hour, tm_buf.tm_min, tm_buf.tm_sec, zulu));
  }

  DateTime(TimePoint tp, bool valid = true, bool is_utc = true)
    : tp_(tp), valid_(valid), is_utc_(is_utc) {}

  std::chrono::milliseconds operator-(const DateTime& other) const {
    if (!valid_ || !other.valid_) return std::chrono::milliseconds::zero();
    return std::chrono::duration_cast<std::chrono::milliseconds>(tp_ - other.tp_);
  }

  int64_t msecsTo(const DateTime& other) const {
    if (!valid_ || !other.valid_) return 0;
    return std::chrono::duration_cast<std::chrono::milliseconds>(other.tp_ - tp_).count();
  }

  int64_t secsTo(const DateTime& other) const {
    if (!valid_ || !other.valid_) return 0;
    return std::chrono::duration_cast<std::chrono::seconds>(other.tp_ - tp_).count();
  }

  TimePoint time_point() const {
    return tp_;
  }

  // Parse an ISO-8601 date and time.
  //
  // A string with no zone is read as UTC, not as local time.  ISO-8601
  // says a zone-less time is local time, but GPX -- by far our largest
  // consumer and producer of ISO-8601 date times -- says they are Zulu,
  // and reading them as local time would silently shift every GPX
  // timestamp by the offset of the machine doing the conversion.
  static DateTime fromISOString(std::string_view dateTimeString) {
    if (dateTimeString.empty()) return {};

    // Fast path for standard ISO-8601: YYYY-MM-DDTHH:MM:SS[.sss][Z|+-HH:MM]
    if (dateTimeString.size() >= 19 &&
        dateTimeString[4] == '-' && dateTimeString[7] == '-' &&
        (dateTimeString[10] == 'T' || dateTimeString[10] == ' ') &&
        dateTimeString[13] == ':' && dateTimeString[16] == ':') {
      int yr = 0, mo = 0, dy = 0, hr = 0, mn = 0, sc = 0;
      const char* p = dateTimeString.data();
      auto [p1, e1] = std::from_chars(p, p + 4, yr);
      auto [p2, e2] = std::from_chars(p + 5, p + 7, mo);
      auto [p3, e3] = std::from_chars(p + 8, p + 10, dy);
      auto [p4, e4] = std::from_chars(p + 11, p + 13, hr);
      auto [p5, e5] = std::from_chars(p + 14, p + 16, mn);
      auto [p6, e6] = std::from_chars(p + 17, p + 19, sc);
      if (e1 == std::errc() && p1 == p + 4 &&
          e2 == std::errc() && p2 == p + 7 &&
          e3 == std::errc() && p3 == p + 10 &&
          e4 == std::errc() && p4 == p + 13 &&
          e5 == std::errc() && p5 == p + 16 &&
          e6 == std::errc() && p6 == p + 19) {
        double fsec = 0.0;
        size_t idx = 19;
        if (idx < dateTimeString.size() && dateTimeString[idx] == '.') {
          size_t end_frac = idx + 1;
          while (end_frac < dateTimeString.size() && std::isdigit(static_cast<unsigned char>(dateTimeString[end_frac]))) {
            end_frac++;
          }
          double div = 10.0;
          for (size_t k = idx + 1; k < end_frac; ++k) {
            fsec += (dateTimeString[k] - '0') / div;
            div *= 10.0;
          }
          idx = end_frac;
        }
        int off_sec = 0;
        if (idx < dateTimeString.size()) {
          if (dateTimeString[idx] == 'Z') {
            // UTC
          } else if (dateTimeString[idx] == '+' || dateTimeString[idx] == '-') {
            int sign = (dateTimeString[idx] == '+') ? 1 : -1;
            int o_hr = 0, o_mn = 0;
            auto [op1, oe1] = std::from_chars(p + idx + 1, p + std::min(idx + 3, dateTimeString.size()), o_hr);
            if (oe1 == std::errc()) {
              size_t colon_pos = idx + 3;
              if (colon_pos < dateTimeString.size() && dateTimeString[colon_pos] == ':') colon_pos++;
              std::from_chars(p + colon_pos, p + std::min(colon_pos + 2, dateTimeString.size()), o_mn);
              off_sec = sign * (o_hr * 3600 + o_mn * 60);
            }
          }
        }
        Date date(yr, mo, dy);
        Time time(hr, mn, sc);
        DateTime dt(date, time);
        if (fsec > 0.0) {
          dt = dt.addMSecs(std::lround(fsec * 1000.0));
        }
        if (off_sec != 0) {
          dt = dt.addSecs(-off_sec);
        }
        return dt;
      }
    }

    int off_hr = 0;
    int off_min = 0;
    int off_sign = 1;

    std::string timestr(dateTimeString);

    size_t z_pos = timestr.find('Z');
    if (z_pos != std::string::npos) {
      timestr.resize(z_pos);
    } else {
      size_t plus_pos = timestr.find('+');
      if (plus_pos != std::string::npos) {
        std::string offset = timestr.substr(plus_pos + 1);
        timestr.resize(plus_pos);
        sscanf(offset.c_str(), "%d:%d", &off_hr, &off_min);
      } else {
        size_t t_pos = timestr.find('T');
        if (t_pos == std::string::npos) {
          t_pos = timestr.find(' ');
        }
        if (t_pos != std::string::npos) {
          size_t minus_pos = timestr.find('-', t_pos);
          if (minus_pos != std::string::npos) {
            std::string offset = timestr.substr(minus_pos + 1);
            timestr.resize(minus_pos);
            sscanf(offset.c_str(), "%d:%d", &off_hr, &off_min);
            off_sign = -1;
          }
        }
      }
    }

    double fsec = 0;
    size_t dot_pos = timestr.find('.');
    if (dot_pos != std::string::npos) {
      double div = 10.0;
      for (size_t k = dot_pos + 1; k < timestr.size() && timestr[k] >= '0' && timestr[k] <= '9'; ++k) {
        fsec += (timestr[k] - '0') / div;
        div *= 10.0;
      }
      timestr.resize(dot_pos);
    }

    int year = 0, mon = 1, mday = 1, hour = 0, min = 0, sec = 0;
    int res = sscanf(timestr.c_str(), "%d-%d-%dT%d:%d:%d", &year, &mon, &mday, &hour, &min, &sec);
    if (res < 6) {
      // Try space delimiter instead of 'T'
      int res_space = sscanf(timestr.c_str(), "%d-%d-%d %d:%d:%d", &year, &mon, &mday, &hour, &min, &sec);
      if (res_space > res) {
        res = res_space;
      }
    }
    if (res < 3) {
      // Try YYYY-MM or YYYY
      res = sscanf(timestr.c_str(), "%d-%d-%d", &year, &mon, &mday);
      if (res < 3) {
        mday = 1;
        res = sscanf(timestr.c_str(), "%d-%d", &year, &mon);
        if (res < 2) {
          mon = 1;
          res = sscanf(timestr.c_str(), "%d", &year);
        }
      }
    }
    if (res >= 1 && year != 0) {
      Date date(year, mon, mday);
      Time time(hour, min, sec);
      DateTime dt(date, time);
      if (fsec > 0.0) {
        dt = dt.addMSecs(std::lround(fsec * 1000.0));
      }
      if (off_hr != 0 || off_min != 0) {
        dt = dt.addSecs(-off_sign * off_hr * 3600 - off_sign * off_min * 60);
      }
      return dt;
    }
    return {};
  }

  // Parse using strptime
  static DateTime fromString(const gb::string& s, const gb::string& format = "%Y-%m-%dT%H:%M:%SZ") {
    DateTime dt;
    struct tm stm{};
    stm.tm_sec = -1;
    stm.tm_min = -1;
    stm.tm_hour = -1;
    stm.tm_mday = -1;
    stm.tm_mon = -1;
    stm.tm_year = -1;
    stm.tm_wday = -1;
    stm.tm_yday = -1;
    stm.tm_isdst = -1;

    // Use POSIX strptime.
    const char* remaining = strptime(s.c_str(), format.c_str(), &stm);
    if (remaining) {
      // strptime() already applies the POSIX sliding window to a two digit
      // year (%y: 69-99 -> 1969-1999, 00-68 -> 2000-2068).  Sliding again
      // would turn 1969 into 2069.
      if (stm.tm_year == -1) {
        stm.tm_year = 70; // fallback to 1970
      }
      if (stm.tm_mon == -1) stm.tm_mon = 0;
      if (stm.tm_mday == -1) stm.tm_mday = 1;
      if (stm.tm_hour == -1) stm.tm_hour = 0;
      if (stm.tm_min == -1) stm.tm_min = 0;
      if (stm.tm_sec == -1) stm.tm_sec = 0;

      // Construct arithmetically rather than via timegm/_mkgmtime so
      // 1969-12-31T23:59:59Z and all pre-1970 UTC dates work on Windows too.
      dt = DateTime(Date(stm.tm_year + 1900, stm.tm_mon + 1, stm.tm_mday),
                    Time(stm.tm_hour, stm.tm_min, stm.tm_sec));
    }
    return dt;
  }
};

} // namespace gb

template <>
struct std::hash<gb::string> {
  std::size_t operator()(const gb::string& s) const noexcept {
    return std::hash<std::string_view>{}(std::string_view(s.data(), s.size()));
  }
};

#endif // GBTYPES_H

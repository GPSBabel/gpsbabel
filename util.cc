/*
    Misc utilities.

    Copyright (C) 2002-2014 Robert Lipe, robertlipe+source@gpsbabel.org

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

#include <algorithm>                    // for sort
#include <bit>                          // for endian
#include <cassert>                      // for assert
#include <cerrno>                       // for errno
#include <climits>                      // for INT_MAX, INT_MIN
#include <cmath>                        // for fabs, floor
#include <cstdio>                       // for size_t, vsnprintf, FILE, fopen, printf, sprintf, stderr, stdin, stdout
#include <cstdlib>                      // for abs, calloc, free, malloc, realloc
#include <cstring>                      // for strlen, strcat, strstr, memcpy, strcmp, strcpy, strdup, strchr, strerror
#include <filesystem>
#include <iomanip>
#include <iostream>
#include <regex>
#include <utility>                      // for as_const

#include "defs.h"
#include "src/core/codec.h"
#include "src/core/logging.h"           // for Warning


static constexpr bool i_am_little_endian = (std::endian::native == std::endian::little);
static_assert(std::endian::native == std::endian::little || std::endian::native == std::endian::big,
              "Unhandled Endianness");

#if defined(_MSC_VER)
#include <cstdlib>
#define gb_bswap16 _byteswap_ushort
#define gb_bswap32 _byteswap_ulong
#define gb_bswap64 _byteswap_uint64
#elif defined(__GNUC__) || defined(__clang__)
#define gb_bswap16 __builtin_bswap16
#define gb_bswap32 __builtin_bswap32
#define gb_bswap64 __builtin_bswap64
#endif

template <typename T>
constexpr T byteswap(T val) noexcept
{
#if defined(gb_bswap16)
  if constexpr (sizeof(T) == 2) {
    return gb_bswap16(static_cast<uint16_t>(val));
  } else if constexpr (sizeof(T) == 4) {
    return gb_bswap32(static_cast<uint32_t>(val));
  } else if constexpr (sizeof(T) == 8) {
    return gb_bswap64(static_cast<uint64_t>(val));
  }
#else
  if constexpr (sizeof(T) == 2) {
    auto u = static_cast<uint16_t>(val);
    return static_cast<T>((u << 8) | (u >> 8));
  } else if constexpr (sizeof(T) == 4) {
    auto u = static_cast<uint32_t>(val);
    return static_cast<T>(((u & 0xff000000U) >> 24) |
                          ((u & 0x00ff0000U) >> 8) |
                          ((u & 0x0000ff00U) << 8) |
                          ((u & 0x000000ffU) << 24));
  } else if constexpr (sizeof(T) == 8) {
    auto u = static_cast<uint64_t>(val);
    return static_cast<T>(((u & 0xff00000000000000ULL) >> 56) |
                          ((u & 0x00ff000000000000ULL) >> 40) |
                          ((u & 0x0000ff0000000000ULL) >> 24) |
                          ((u & 0x000000ff00000000ULL) >> 8) |
                          ((u & 0x00000000ff000000ULL) << 8) |
                          ((u & 0x0000000000ff0000ULL) << 24) |
                          ((u & 0x000000000000ff00ULL) << 40) |
                          ((u & 0x00000000000000ffULL) << 56));
  }
#endif
}

void*
xmalloc(size_t size)
{
  void* obj = malloc(size);

  if (!obj) {
    gbFatal("gpsbabel: Unable to allocate %zu bytes of memory.\n", size);
  }

  return obj;
}

void*
xcalloc(size_t nmemb, size_t size)
{
  void* obj = calloc(nmemb, size);

  if (!obj) {
    gbFatal("gpsbabel: Unable to allocate %zu units of %zu bytes of memory.\n", nmemb, size);
  }

  return obj;
}

void
xfree(const void* mem)
{
  free(const_cast<void*>(mem));
}

void*
xrealloc(void* p, size_t s)
{
  char* o = (char*) realloc(p, s);

  if (!o) {
    gbFatal("gpsbabel: Unable to realloc %zu bytes of memory.\n", s);
  }

  return o;
}

/*
 * Wrapper for open that honours - for stdin, stdout, unifies error text.
 */
FILE*
xfopen(std::string_view fname, const char* type)
{
  bool am_writing = strchr(type, 'w') != nullptr;

  if (fname.empty()) {
    gbFatal("must have a filename specified for %s.\n",
          am_writing ? "write" : "read");
  }

  if (fname == "-") {
    return am_writing ? stdout : stdin;
  }
  FILE* f = ufopen(fname, type);
  if (nullptr == f) {
    gbFatal(FatalMsg() << "cannot open '" << std::filesystem::absolute(fname).string()
                       << "' for" << (am_writing ? "write." : "read.")
                       << "Error was '" << strerror(errno) << "'.");
  }
  return f;
}

/*
 * Thin wrapper around fopen() that supports UTF-8 fname on all platforms.
 */
FILE*
ufopen(std::string_view fname, const char* mode)
{
#ifdef _WIN32
  std::filesystem::path p = gb::utf8_to_path(fname);
  std::filesystem::path m = gb::utf8_to_path(mode);
  return _wfopen(p.c_str(), m.c_str());
#else
  std::string s(fname);
  return fopen(s.c_str(), mode);
#endif
}

void
printposn(const double c, bool is_lat)
{
  char d;
  if (is_lat) {
    if (c < 0) {
      d = 'S';
    } else {
      d = 'N';
    }
  } else {
    if (c < 0) {
      d = 'W';
    } else {
      d = 'E';
    }
  }
  printf("%f%c ", fabs(c), d);
}

/*
 * Read 4 bytes in big-endian. Return as "int" in native endianness.
 */
signed int
be_read32(const void* ptr)
{
  uint32_t val;
  std::memcpy(&val, ptr, sizeof(val));
  if constexpr (i_am_little_endian) {
    val = byteswap(val);
  }
  return static_cast<signed int>(val);
}

signed int
be_read16(const void* ptr)
{
  return be_readu16(ptr);
}

unsigned int
be_readu16(const void* ptr)
{
  uint16_t val;
  std::memcpy(&val, ptr, sizeof(val));
  if constexpr (i_am_little_endian) {
    val = byteswap(val);
  }
  return val;
}

void
be_write16(void* ptr, const unsigned value)
{
  uint16_t val = static_cast<uint16_t>(value);
  if constexpr (i_am_little_endian) {
    val = byteswap(val);
  }
  std::memcpy(ptr, &val, sizeof(val));
}

void
be_write32(void* ptr, const unsigned value)
{
  uint32_t val = static_cast<uint32_t>(value);
  if constexpr (i_am_little_endian) {
    val = byteswap(val);
  }
  std::memcpy(ptr, &val, sizeof(val));
}

signed int
le_read16(const void* ptr)
{
  return le_readu16(ptr);
}

unsigned int
le_readu16(const void* ptr)
{
  uint16_t val;
  std::memcpy(&val, ptr, sizeof(val));
  if constexpr (!i_am_little_endian) {
    val = byteswap(val);
  }
  return val;
}

signed int
le_read32(const void* ptr)
{
  return static_cast<signed int>(le_readu32(ptr));
}

unsigned int
le_readu32(const void* ptr)
{
  uint32_t val;
  std::memcpy(&val, ptr, sizeof(val));
  if constexpr (!i_am_little_endian) {
    val = byteswap(val);
  }
  return val;
}

void
le_write16(void* ptr, const unsigned value)
{
  uint16_t val = static_cast<uint16_t>(value);
  if constexpr (!i_am_little_endian) {
    val = byteswap(val);
  }
  std::memcpy(ptr, &val, sizeof(val));
}

void
le_write32(void* ptr, const unsigned value)
{
  uint32_t val = static_cast<uint32_t>(value);
  if constexpr (!i_am_little_endian) {
    val = byteswap(val);
  }
  std::memcpy(ptr, &val, sizeof(val));
}



bool
gpsbabel_testmode()
{
  static bool testmode = (std::getenv("GPSBABEL_FREEZE_TIME") != nullptr);
  return testmode;
}

/*
 * Historically, when we were C, this was A wrapper for time(2) that
 * allowed us to "freeze" time for testing. The UNIX epoch
 * (1970-1-1-00:00:00UTC) was a convenient value for that.  Now in the
 * world of Qt, sub-second time is convenient, but regenerating all the
 * reference files would be tedious, so we uphold that convention.
 */
gb::DateTime
current_time()
{
  if (gpsbabel_testmode()) {
    return gb::DateTime(gb::Date(1970, 1, 1), gb::Time(0, 0, 0));
  }

  return gb::DateTime::current();
}

/*
 * Microsoft dot net's time format is the number of 100 nanosecond intervals
 * since midnight Jan 1, 0001.   We have time_t deeply ingrained into our
 * internals and since we're in the GPS biz, timestamps before 1/1/1970 aren't
 * that interesting to us anyway.
 */
gb::DateTime dotnet_time_to_datetime(long long dotnet)
{
  gb::DateTime epoch(gb::Date(1, 1, 1), gb::Time(0, 0, 0));
  int64_t millisecs = (dotnet + 5000)/ 10000;
  return epoch.addMSecs(millisecs);
}

long long datetime_to_dotnet_time(const gb::DateTime& dt)
{
  gb::DateTime epoch(gb::Date(1, 1, 1), gb::Time(0, 0, 0));
  int64_t millisecs = epoch.msecsTo(dt);
  return millisecs * 10000;
}

double
endian_read_double(const void* ptr, int read_le)
{
  uint64_t val;
  std::memcpy(&val, ptr, sizeof(val));
  if (i_am_little_endian != (read_le != 0)) {
    val = byteswap(val);
  }
  return std::bit_cast<double>(val);
}

float
endian_read_float(const void* ptr, int read_le)
{
  uint32_t val;
  std::memcpy(&val, ptr, sizeof(val));
  if (i_am_little_endian != (read_le != 0)) {
    val = byteswap(val);
  }
  return std::bit_cast<float>(val);
}

void
endian_write_double(void* ptr, double value, int write_le)
{
  auto val = std::bit_cast<uint64_t>(value);
  if (i_am_little_endian != (write_le != 0)) {
    val = byteswap(val);
  }
  std::memcpy(ptr, &val, sizeof(val));
}

void
endian_write_float(void* ptr, float value, int write_le)
{
  auto val = std::bit_cast<uint32_t>(value);
  if (i_am_little_endian != (write_le != 0)) {
    val = byteswap(val);
  }
  std::memcpy(ptr, &val, sizeof(val));
}

float
le_read_float(const void* ptr)
{
  return endian_read_float(ptr, 1);
}

double
le_read_double(const void* ptr)
{
  return endian_read_double(ptr, 1);
}

void
le_write_double(void* ptr, double value)
{
  endian_write_double(ptr, value, 1);
}

double
be_read_double(const void* ptr)
{
  return endian_read_double(ptr, 0);
}

void
be_write_double(void* ptr, double value)
{
  endian_write_double(ptr, value, 0);
}


/* Magellan and PCX formats use this DDMM.mm format */
double ddmm2degrees(double pcx_val)
{
  auto deg = (signed int)(pcx_val / 100.0);
  double minutes = (((pcx_val / 100.0) - deg) * 100.0) / 60.0;
  return (double) deg + minutes;
}

double degrees2ddmm(double deg_val)
{
  auto deg = (signed int) deg_val;
  return (deg * 100.0) + ((deg_val - deg) * 60.0);
}

gb::string
rot13(std::string_view s)
{
  gb::string r(s);
  for (char& c : r) {
    if (c >= 'A' && c <= 'M') {
      c += 13;
    } else if (c >= 'N' && c <= 'Z') {
      c -= 13;
    } else if (c >= 'a' && c <= 'm') {
      c += 13;
    } else if (c >= 'n' && c <= 'z') {
      c -= 13;
    }
  }
  return r;
}

/*
 * Convert a human readable date format (i.e. "YYYY/MM/DD") into
 * a format usable for strftime and others
 */

gb::string
convert_human_date_format(std::string_view human_datef)
{
  gb::string result;
  char prev = '\0';
  int ylen = 0;

  for (char cin : human_datef) {
    bool okay = true;

    if (std::toupper(static_cast<unsigned char>(cin)) != 'Y') {
      ylen = 0;
    }
    if (std::isalpha(static_cast<unsigned char>(cin))) {
      switch (cin) {
      case 'y':
      case 'Y':
        if (prev != 'Y') {
          result.append("%y");
          prev = 'Y';
        }
        ylen++;
        if (ylen > 2) {
          result.back() = 'Y';
        }
        break;
      case 'm':
      case 'M':
        if (prev != 'M') {
          result.append("%m");
          prev = 'M';
        }
        break;
      case 'd':
      case 'D':
        if (prev != 'D') {
          result.append("%d");
          prev = 'D';
        }
        break;
      default:
        okay = false;
      }
    } else if (std::ispunct(static_cast<unsigned char>(cin))) {
      result.push_back(cin);
      prev = '\0';
    } else {
      okay = false;
    }

    if (!okay) {
      gbFatal(FatalMsg().nospace() << "Invalid character " << cin << " in date format " << human_datef << "!");
    }
  }
  return result;
}

/*
 * Convert a human readable time format (i.e. "HH:mm:ss") into
 * a format usable for strftime and others
 */

gb::string
convert_human_time_format(std::string_view human_timef)
{
  gb::string result;
  char prev = '\0';

  for (char cin : human_timef) {
    bool okay = true;

    if (std::isalpha(static_cast<unsigned char>(cin))) {
      switch (cin) {
      case 'S':
      case 's':
        if (prev != 'S') {
          result.append("%S");
          prev = 'S';
        }
        break;

      case 'M':
      case 'm':
        if (prev != 'M') {
          result.append("%M");
          prev = 'M';
        }
        break;

      case 'h':				/* 12-hour-clock */
        if (prev != 'H') {
          result.append("%l");	/* 1 .. 12 */
          prev = 'H';
        } else {
          result.back() = 'I';  /* 01 .. 12 */
        }
        break;

      case 'H':				/* 24-hour-clock */
        if (prev != 'H') {
          result.append("%k");
          prev = 'H';
        } else {
          result.back() = 'H';
        }
        break;

      case 'x':
        if (prev != 'X') {
          result.append("%P");
          prev = 'X';
        } else {
          result.back() = 'P';
        }
        break;

      case 'X':
        if (prev != 'X') {
          result.append("%p");
          prev = 'X';
        } else {
          result.back() = 'p';
        }
        break;

      default:
        okay = false;
      }
    } else if (std::ispunct(static_cast<unsigned char>(cin)) || std::isspace(static_cast<unsigned char>(cin))) {
      result.push_back(cin);
      prev = '\0';
    } else {
      okay = false;
    }

    if (!okay) {
      gbFatal(FatalMsg().nospace() << "Invalid character " << cin << " in time format " << human_timef << "!");
    }
  }
  return result;
}


/*
 * Return a decimal degree pair as
 * DD.DDDDD  DD MM.MMM or DD MM SS.S
 * fmt = ['d', 'm', 's']
 * sep = string between lat and lon (separator)
 * html = 1 for html output otherwise text
 */
gb::string
pretty_deg_format(double lat, double lon, char fmt, const char* sep, bool html)
{
  char latsig = lat < 0 ? 'S':'N';
  char lonsig = lon < 0 ? 'W':'E';
  if (sep == nullptr) {
    sep = " ";  /* default " " */
  }
  const char* deg = html ? "&deg;" : "";
  const char* deg_sep = html ? "&deg;" : " ";
  if (fmt == 'd') { /* ddd */
    return std::format("{}{:.5f}{}{}{}{:.5f}{}",
                       latsig, fabs(lat), deg, sep,
                       lonsig, fabs(lon), deg);
  } else if (fmt == 's') { /* dms */
    // Round to the printed tenth of a second first, so that 59.96" carries
    // into the minutes instead of being printed as 60.0".
    long lattenths = std::lround(fabs(lat) * 36000.0);
    long lontenths = std::lround(fabs(lon) * 36000.0);
    return std::format("{}{}{}{:02d}'{:04.1f}\"{}{}{}{}{:02d}'{:04.1f}\"",
                       latsig, lattenths / 36000, deg_sep, lattenths / 600 % 60, lattenths % 600 / 10.0, sep,
                       lonsig, lontenths / 36000, deg_sep, lontenths / 600 % 60, lontenths % 600 / 10.0);
  } else { /* default dmm */
    // Round to the printed thousandth of a minute first, so that 59.9996'
    // carries into the degrees instead of being printed as 60.000.
    long latthousandths = std::lround(fabs(lat) * 60000.0);
    long lonthousandths = std::lround(fabs(lon) * 60000.0);
    return std::format("{}{}{}{:06.3f}{}{}{}{}{:06.3f}",
                       latsig, latthousandths / 60000, deg_sep, latthousandths % 60000 / 1000.0, sep,
                       lonsig, lonthousandths / 60000, deg_sep, lonthousandths % 60000 / 1000.0);
  }
}



/*
 * Get rid of potentially nasty HTML that would influence another record
 * that includes;
 * <body> - to stop backgrounds/background colors from being loaded
 * </body> and </html>- stop processing altogether
 * <style> </style> - stop overriding styles for everything
 */
gb::string
strip_nastyhtml(std::string_view in)
{
  static const std::regex htmlre(R"(<html[\s\S]*?>)", std::regex::icase);
  static const std::regex bodyre(R"(<body[\s\S]*?>)", std::regex::icase);
  static const std::regex stylere(R"(<style[\s\S]*?>[\s\S]*?</style>)", std::regex::icase);
  static const std::regex endbodyre(R"(</body>)", std::regex::icase);
  static const std::regex endhtmlre(R"(</html>)", std::regex::icase);
  static const std::regex imagere(R"(<image)", std::regex::icase);

  std::string out(in);
  out = std::regex_replace(out, bodyre, "");
  out = std::regex_replace(out, htmlre, "");
  out = std::regex_replace(out, stylere, "");
  out = std::regex_replace(out, endbodyre, "");
  out = std::regex_replace(out, endhtmlre, "");
  out = std::regex_replace(out, imagere, "<img");

  return out;
}

/*
 *  Without getting into all the complexity of technically legal HTML,
 *  this function tries to strip "ugly" parts of it to make it more
 *  pleasant for a human reader.   Yes, this falls down in all kinds of
 *  ways such as spaces within the tags, etc.
 */
gb::string strip_html(std::string_view utfstring)
{
  static const std::regex re(R"((?:<([^ >]*)(?:[\s\S]*?)>)|(?:&([\s\S]*?);)|([^<&]+)|([\s\S]+))");
  static const std::regex newlinespace_re(R"(\s*\n\s*)");
  gb::string out;
  std::string s_utf(utfstring);

  std::sregex_iterator it(s_utf.begin(), s_utf.end(), re);
  std::sregex_iterator end;
  while (it != end) {
    auto match = *it;
    ++it;
    if (match.length(1) > 0) {
      std::string tag = match[1].str();
      if (gb::case_ignore_equal(tag, "p") ||
          gb::case_ignore_equal(tag, "br") ||
          gb::case_ignore_equal(tag, "/tr")) {
        out.push_back('\n');
      } else if (gb::case_ignore_equal(tag, "/td")) {
        out.push_back(' ');
      } else if (gb::case_ignore_equal(tag.substr(0, 3), "img")) {
        out.append("[IMG]");
      }
    } else if (match.length(2) > 0) {
      std::string entity = match[2].str();
      if (entity == "amp") out.push_back('&');
      else if (entity == "lt") out.push_back('<');
      else if (entity == "gt") out.push_back('>');
      else if (entity == "quot") out.push_back('"');
      else if (entity == "nbsp") out.push_back(' ');
      else if (entity == "deg") out.append("deg");
    } else if (match.length(3) > 0) {
      std::string other = std::regex_replace(match[3].str(), newlinespace_re, " ");
      out.append(other);
    }
  }
  return out;
}

const gb::Codec* get_codec(std::string_view cs_name)
{
  return gb::get_codec(cs_name);
}

void list_codecs()
{
  gb::list_codecs();
}


static inline bool is_grapheme_extend(uint32_t cp)
{
  return (cp >= 0x0300 && cp <= 0x036F) ||  // Combining Diacritical Marks
         (cp >= 0x1AB0 && cp <= 0x1AFF) ||  // Combining Diacritical Marks Extended
         (cp >= 0x1DC0 && cp <= 0x1DFF) ||  // Combining Diacritical Marks Supplement
         (cp >= 0x20D0 && cp <= 0x20FF) ||  // Combining Diacritical Marks for Symbols
         (cp >= 0xFE20 && cp <= 0xFE2F) ||  // Combining Half Marks
         (cp >= 0xE0100 && cp <= 0xE01EF) || // Variation Selectors Supplement
         (cp >= 0xFE00 && cp <= 0xFE0F) ||  // Variation Selectors
         cp == 0x200D;                      // Zero Width Joiner
}

gb::string grapheme_truncate(std::string_view input, unsigned int count)
{
  if (count == 0 || input.empty()) {
    return gb::string();
  }

  size_t i = 0;
  unsigned int graphemes = 0;
  size_t last_boundary = 0;

  while (i < input.size()) {
    size_t char_start = i;
    unsigned char c = static_cast<unsigned char>(input[i]);
    uint32_t cp = 0;
    size_t len = 0;

    if (c < 0x80) {
      cp = c;
      len = 1;
    } else if ((c & 0xE0) == 0xC0) {
      len = 2;
      if (i + 1 < input.size()) {
        cp = ((c & 0x1F) << 6) | (static_cast<unsigned char>(input[i + 1]) & 0x3F);
      }
    } else if ((c & 0xF0) == 0xE0) {
      len = 3;
      if (i + 2 < input.size()) {
        cp = ((c & 0x0F) << 12) |
             ((static_cast<unsigned char>(input[i + 1]) & 0x3F) << 6) |
             (static_cast<unsigned char>(input[i + 2]) & 0x3F);
      }
    } else if ((c & 0xF8) == 0xF0) {
      len = 4;
      if (i + 3 < input.size()) {
        cp = ((c & 0x07) << 18) |
             ((static_cast<unsigned char>(input[i + 1]) & 0x3F) << 12) |
             ((static_cast<unsigned char>(input[i + 2]) & 0x3F) << 6) |
             (static_cast<unsigned char>(input[i + 3]) & 0x3F);
      }
    } else {
      // Invalid UTF-8 lead byte; advance 1 byte
      len = 1;
      cp = 0xFFFD;
    }

    if (i + len > input.size()) {
      len = input.size() - i;
    }
    i += len;

    if (char_start > 0 && is_grapheme_extend(cp)) {
      // Continuation of current grapheme cluster; do not advance grapheme count
      if (graphemes <= count) {
        last_boundary = i;
      }
    } else {
      // New grapheme cluster boundary
      if (graphemes == count) {
        break;
      }
      ++graphemes;
      last_boundary = i;
    }
  }

  return gb::string(input.substr(0, last_boundary));
}

int xstrtoi(const char* str, char** str_end, int base)
{

  long value = strtol(str, str_end, base);
  if (value > INT_MAX) {
    errno = ERANGE;
    return INT_MAX;
  }
  if (value < INT_MIN) {
    errno = ERANGE;
    return INT_MIN;
  }
  return value;
}

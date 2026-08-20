#ifndef GBTYPES_H
#define GBTYPES_H

#include <string>
#include <string_view>
#include <vector>
#include <algorithm>
#include <cctype>
#include <charconv>
#include <time.h>

namespace gb {

class string : public std::string {
public:
  using std::string::string;
  string(std::string_view sv) : std::string(sv) {}
  string(const char* c) : std::string(c) {}

  string trimmed() const {
    auto start = std::find_if_not(begin(), end(), [](unsigned char c) { return std::isspace(c); });
    auto stop = std::find_if_not(rbegin(), rend(), [](unsigned char c) { return std::isspace(c); }).base();
    return (start < stop) ? string(std::string(start, stop)) : string();
  }

  string toLower() const {
    string res = *this;
    std::transform(res.begin(), res.end(), res.begin(),
                   [](unsigned char c){ return std::tolower(c); });
    return res;
  }

  string toUpper() const {
    string res = *this;
    std::transform(res.begin(), res.end(), res.begin(),
                   [](unsigned char c){ return std::toupper(c); });
    return res;
  }

  int toInt(bool* ok = nullptr, int base = 10) const {
    int value = 0;
    auto [ptr, ec] = std::from_chars(data(), data() + size(), value, base);
    if (ok) *ok = (ec == std::errc());
    return value;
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
};

class DateTime {
  std::chrono::system_clock::time_point tp_;
  bool valid_ = false;
  bool is_utc_ = true;

public:
  DateTime() = default;

  // Simple copy of current time
  static DateTime current() {
    DateTime dt;
    dt.tp_ = std::chrono::system_clock::now();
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
    return toMSecsSinceEpoch() / 1000;
  }

  static DateTime fromMSecsSinceEpoch(int64_t msecs) {
    DateTime dt;
    if (msecs == 0) { // Legacy crutch: time_t == 0 is invalid
      dt.valid_ = false;
      return dt;
    }
    dt.tp_ = std::chrono::system_clock::time_point(std::chrono::milliseconds(msecs));
    dt.valid_ = true;
    return dt;
  }

  static DateTime fromSecsSinceEpoch(int64_t secs) {
    return fromMSecsSinceEpoch(secs * 1000);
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
    return addMSecs(secs * 1000);
  }

  DateTime addDays(int64_t days) const {
    return addMSecs(days * 24 * 60 * 60 * 1000);
  }
  // Mimic QDateTime's toPrettyString with trailing .000 stripped
  gb::string toPrettyString() const {
    if (!valid_) return "";
    auto ms = std::chrono::duration_cast<std::chrono::milliseconds>(tp_.time_since_epoch()).count();
    time_t secs = ms / 1000;
    int msec = ms % 1000;

    struct tm tm_buf;
#ifdef _WIN32
    gmtime_s(&tm_buf, &secs);
#else
    gmtime_r(&secs, &tm_buf);
#endif

    char buf[64];
    if (msec != 0) {
      snprintf(buf, sizeof(buf), "%04d-%02d-%02dT%02d:%02d:%02d.%03dZ",
               tm_buf.tm_year + 1900, tm_buf.tm_mon + 1, tm_buf.tm_mday,
               tm_buf.tm_hour, tm_buf.tm_min, tm_buf.tm_sec, msec);
    } else {
      snprintf(buf, sizeof(buf), "%04d-%02d-%02dT%02d:%02d:%02dZ",
               tm_buf.tm_year + 1900, tm_buf.tm_mon + 1, tm_buf.tm_mday,
               tm_buf.tm_hour, tm_buf.tm_min, tm_buf.tm_sec);
    }
    return gb::string(buf);
  }

  // Parse using strptime
  static DateTime fromString(const gb::string& s, const gb::string& format) {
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
      // Y2K sliding window from xcsv.cc
      if (stm.tm_year != -1) {
        if (stm.tm_year < 70 && stm.tm_year >= 0) {
          stm.tm_year += 100; // year + 2000 -> tm_year is years since 1900, so +100 = 2000+
        }
      } else {
        stm.tm_year = 70; // fallback to 1970
      }
      if (stm.tm_mon == -1) stm.tm_mon = 0;
      if (stm.tm_mday == -1) stm.tm_mday = 1;
      if (stm.tm_hour == -1) stm.tm_hour = 0;
      if (stm.tm_min == -1) stm.tm_min = 0;
      if (stm.tm_sec == -1) stm.tm_sec = 0;

#ifdef _WIN32
      time_t t = _mkgmtime(&stm);
#else
      time_t t = timegm(&stm);
#endif
      if (t != -1) {
        dt = fromSecsSinceEpoch(t);
      }
    }
    return dt;
  }
};

} // namespace gb

#endif // GBTYPES_H

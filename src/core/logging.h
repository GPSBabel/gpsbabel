/*
    Copyright (C) 2014-2026 Robert Lipe, gpsbabel.org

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
#ifndef SRC_CORE_LOGGING_H_
#define SRC_CORE_LOGGING_H_

#include <optional>
#include <ostream>
#include <sstream>
#include <string>
#include <string_view>
#include <utility>

namespace gpsbabel {

void setLogContext(std::string_view context);
std::string_view getLogContext();
bool is_debug_active(int level);

enum class LogLevel {
  Debug,
  Info,
  Warning,
  Fatal,
};

class LogStream {
public:
  explicit LogStream(LogLevel level, bool enabled = true)
      : level_(level), enabled_(enabled) {
    if (enabled_) {
      oss_.emplace();
    }
  }

  ~LogStream() {
    try {
      flush();
    } catch (...) {
    }
  }

  LogStream(const LogStream&) = delete;
  LogStream& operator=(const LogStream&) = delete;

  LogStream(LogStream&& other) noexcept
      : oss_(std::move(other.oss_)),
        level_(other.level_),
        space_(other.space_),
        flushed_(other.flushed_),
        enabled_(other.enabled_) {
    other.flushed_ = true;
  }

  LogStream& operator=(LogStream&& other) noexcept {
    if (this != &other) {
      try {
        flush();
      } catch (...) {
      }
      oss_ = std::move(other.oss_);
      level_ = other.level_;
      space_ = other.space_;
      flushed_ = other.flushed_;
      enabled_ = other.enabled_;
      other.flushed_ = true;
    }
    return *this;
  }

  void swap(LogStream& other) noexcept {
    std::swap(level_, other.level_);
    std::swap(space_, other.space_);
    std::swap(flushed_, other.flushed_);
    std::swap(enabled_, other.enabled_);
    oss_.swap(other.oss_);
  }

  LogStream& nospace() {
    space_ = false;
    return *this;
  }

  LogStream& noquote() {
    return *this;
  }

  LogStream& quote() {
    return *this;
  }

  LogStream& maybeSpace() {
    if (space_ && oss_ && oss_->tellp() > 0) {
      *oss_ << ' ';
    }
    return *this;
  }

  template <typename T>
  requires (requires(std::ostream& os, const T& t) { os << t; })
  LogStream& operator<<(const T& val) {
    if (enabled_ && oss_) {
      maybeSpace();
      *oss_ << val;
    }
    return *this;
  }

  LogStream& operator<<(std::string_view sv) {
    if (enabled_ && oss_) {
      maybeSpace();
      *oss_ << sv;
    }
    return *this;
  }

  LogStream& operator<<(std::ios_base& (*manip)(std::ios_base&)) {
    if (enabled_ && oss_) {
      manip(*oss_);
    }
    return *this;
  }

  LogStream& operator<<(std::ostream& (*manip)(std::ostream&)) {
    if (enabled_ && oss_) {
      manip(*oss_);
    }
    return *this;
  }

  std::string str() const {
    return oss_ ? oss_->str() : std::string();
  }

  void flush();

private:
  std::optional<std::ostringstream> oss_;
  LogLevel level_;
  bool space_{true};
  bool flushed_{false};
  bool enabled_{true};
};

}  // namespace gpsbabel

class Warning : public gpsbabel::LogStream {
public:
  Warning() : gpsbabel::LogStream(gpsbabel::LogLevel::Warning) {}
};

class Info : public gpsbabel::LogStream {
public:
  Info() : gpsbabel::LogStream(gpsbabel::LogLevel::Info) {}
};

class FatalMsg : public gpsbabel::LogStream {
public:
  FatalMsg() : gpsbabel::LogStream(gpsbabel::LogLevel::Fatal) {}
};

class DebugIndent {
public:
  explicit DebugIndent(int level) : level_(level) {}
  int level() const { return level_; }

private:
  int level_;
};

// Declared before Debug so that Debug's constructor can use it.
gpsbabel::LogStream& operator<<(gpsbabel::LogStream& s, const DebugIndent& indent);

class Debug : public gpsbabel::LogStream {
public:
  Debug() : gpsbabel::LogStream(gpsbabel::LogLevel::Debug, gpsbabel::is_debug_active(0)) {
    nospace().noquote();
  }
  explicit Debug(int level)
      : gpsbabel::LogStream(gpsbabel::LogLevel::Debug, gpsbabel::is_debug_active(level)) {
    nospace().noquote();
    *this << DebugIndent(level);
  }
};

inline gpsbabel::LogStream& operator<<(gpsbabel::LogStream& s, const DebugIndent& indent) {
  for (int i = 1; i < indent.level(); ++i) {
    s << '.';
  }
  return s;
}

#endif //  SRC_CORE_LOGGING_H_

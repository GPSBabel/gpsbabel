/*
    Copyright (C) 2013-2026 Robert Lipe, gpsbabel.org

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

#ifndef SRC_CORE_FILE_INCLUDED_H_
#define SRC_CORE_FILE_INCLUDED_H_

#include <cerrno>
#include <concepts>
#include <cstdint>
#include <cstdio>
#include <cstring>
#include <filesystem>
#include <fstream>
#include <iostream>
#include <optional>
#include <string>
#include <string_view>
#include <system_error>

#include "defs.h"
#include "src/core/gbtypes.h"
#include "src/core/logging.h"

// Mimic gbfile open services

namespace gb {

std::optional<std::string_view> find_embedded_style(std::string_view path);

class File {
public:
  enum OpenMode {
    ReadOnly = 1,
    WriteOnly = 2,
    Text = 4
  };

  explicit File(std::string_view s) : filename_(s) {}

  ~File() { close(); }

  gb::string fileName() const { return filename_; }

  bool open(int mode) {
    close();
    mode_ = mode;
    std::ios_base::openmode m = (mode & WriteOnly) ? std::ios_base::out : std::ios_base::in;
    if (!(mode & Text)) {
      m |= std::ios_base::binary;
    }

    if (filename_ == "-") {
      is_stdio_ = true;
      status_ = true;
    } else if (!(mode & WriteOnly) && filename_.starts_with(":/style/")) {
      mem_data_ = find_embedded_style(filename_);
      mem_pos_ = 0;
      status_ = mem_data_.has_value();
      if (!status_) {
        errno = ENOENT;
      }
    } else {
      fs_.open(gb::utf8_to_path(filename_), m);
      status_ = fs_.is_open();
    }

    if (!status_) {
      std::error_code ec(errno, std::generic_category());
      std::string err = ec.message();
      std::filesystem::path fpath = gb::utf8_to_path(filename_);
      gbFatal(FatalMsg().nospace().noquote() << "Cannot open '" <<
        (gpsbabel_testmode() ?
          gb::path_to_utf8(fpath.filename()) :
          gb::path_to_utf8(std::filesystem::absolute(fpath).lexically_normal())) <<
        "' for " <<
        (mode & WriteOnly ? "write" : "read") <<
        ".  Error was '" <<
        err <<
        "'.");
    }
    return status_;
  }

  bool open_for_read() {
    return open(ReadOnly);
  }

  bool open_for_write(bool text = false) {
    return open(text ? (WriteOnly | Text) : WriteOnly);
  }

  // Poison pill: prevent bool from implicitly converting to int/open
  template <typename T>
    requires std::same_as<T, bool>
  bool open(T) = delete;

  void close() {
    if (!is_stdio_ && fs_.is_open()) {
      fs_.close();
    }
    is_stdio_ = false;
    mem_data_.reset();
    mem_pos_ = 0;
    status_ = false;
  }

  void flush() {
    if (is_stdio_) {
      std::cout.flush();
    } else if (fs_.is_open()) {
      fs_.flush();
    }
  }

  gb::string readAll() {
    if (mem_data_) {
      gb::string out(mem_data_->substr(mem_pos_));
      mem_pos_ = mem_data_->size();
      return out;
    }
    if (is_stdio_) {
      std::istreambuf_iterator<char> begin(std::cin), end;
      return gb::string(std::string(begin, end));
    }
    if (!fs_.is_open()) {
      return gb::string();
    }
    fs_.seekg(0, std::ios::end);
    std::streampos pos = fs_.tellg();
    if (pos < 0) {
      fs_.clear();
      std::istreambuf_iterator<char> begin(fs_), end;
      return gb::string(std::string(begin, end));
    }
    const auto size = static_cast<size_t>(pos);
    gb::string buffer(size, '\0');
    fs_.seekg(0);
    fs_.read(buffer.data(), static_cast<std::streamsize>(size));
    buffer.resize(static_cast<size_t>(fs_.gcount()));
    return buffer;
  }

  gb::string readLine() {
    if (mem_data_) {
      if (mem_pos_ >= mem_data_->size()) {
        return gb::string();
      }
      size_t nl = mem_data_->find('\n', mem_pos_);
      size_t end = (nl == std::string_view::npos) ? mem_data_->size() : (nl + 1);
      gb::string out(mem_data_->substr(mem_pos_, end - mem_pos_));
      mem_pos_ = end;
      return out;
    }
    std::string line;
    if (is_stdio_) {
      std::getline(std::cin, line);
      if (!std::cin.eof()) {
        line += '\n';
      }
    } else {
      if (!fs_.is_open()) {
        return gb::string();
      }
      std::getline(fs_, line);
      // Preserve the trailing newline when we haven't hit EOF.
      if (!fs_.eof()) {
        line += '\n';
      }
    }
    return gb::string(std::move(line));
  }

  size_t read(char* data, size_t maxSize) {
    if (mem_data_) {
      size_t avail = mem_data_->size() - mem_pos_;
      size_t n = std::min(avail, maxSize);
      if (n > 0) {
        std::memcpy(data, mem_data_->data() + mem_pos_, n);
        mem_pos_ += n;
      }
      return n;
    }
    if (is_stdio_) {
      std::cin.read(data, static_cast<std::streamsize>(maxSize));
      return static_cast<size_t>(std::cin.gcount());
    }
    if (!fs_.is_open()) {
      return 0;
    }
    fs_.read(data, static_cast<std::streamsize>(maxSize));
    return static_cast<size_t>(fs_.gcount());
  }

  void write(std::string_view data) {
    if (is_stdio_) {
      std::cout.write(data.data(), static_cast<std::streamsize>(data.size()));
    } else {
      fs_.write(data.data(), static_cast<std::streamsize>(data.size()));
    }
  }

  void write(const char* data, size_t size) {
    write(std::string_view(data, size));
  }


  bool atEnd() const {
    if (mem_data_) {
      return mem_pos_ >= mem_data_->size();
    }
    if (is_stdio_) {
      return std::cin.eof();
    }
    return fs_.eof();
  }

private:
  gb::string filename_;
  std::fstream fs_;
  std::optional<std::string_view> mem_data_;
  size_t mem_pos_ = 0;
  bool is_stdio_ = false;
  bool status_ = false;
  int mode_ = 0;
};

} // namespace gb

namespace gpsbabel
{

using File = gb::File;

} // namespace gpsbabel

#endif // SRC_CORE_FILE_INCLUDED_H_

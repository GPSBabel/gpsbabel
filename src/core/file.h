/*
    Copyright (C) 2013 Robert Lipe, gpsbabel.org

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

#include <QFile>
#include <QFileInfo>
#include <QIODevice>
#include <concepts>
#include <cstdio>
#include <fstream>
#include <iostream>
#include "src/core/logging.h"
#include "defs.h"
#include "src/core/gbtypes.h"

// Mimic gbfile open services

namespace gpsbabel
{

class File : public QFile
{
public:
  explicit File(const QString& s) : QFile(s) {}
  explicit File(std::string_view s) : QFile(QString::fromUtf8(s.data(), s.size())) {}

  /* in the tradition of gbfile we assume WriteOnly or ReadOnly, not ReadWrite */
  bool open(OpenMode mode) override {
    bool status;

    if (QFile::fileName() == "-") {
      if (mode & QIODevice::WriteOnly) {
        status = QFile::open(stdout, mode);
      } else {
        status = QFile::open(stdin, mode);
      }
    } else {
      status =  QFile::open(mode);
    }

    if (!status) {
      gbFatal(FatalMsg().noquote() << "Cannot open '" <<
        (gpsbabel_testmode() ?
          QFileInfo(*this).fileName() :
          QFileInfo(*this).absoluteFilePath()) <<
        "' for " <<
        (mode & QIODevice::WriteOnly ? "write" : "read") <<
        ".  Error was '" <<
        QFile::errorString() <<
        "'.");
    }
    return status;
  }

  bool open_for_read() {
    return open(QIODevice::ReadOnly);
  }

  bool open_for_write(bool text = false) {
    return open(text ? (QIODevice::WriteOnly | QIODevice::Text) : QIODevice::WriteOnly);
  }

  // Poison pill: prevent bool from implicitly converting to OpenMode
  template <typename T>
    requires std::same_as<T, bool>
  bool open(T) = delete;

};

} // namespace gpsbabel


namespace gb {

class File {
public:
  enum OpenMode {
    ReadOnly = 1,
    WriteOnly = 2,
    Text = 4
  };

  explicit File(std::string_view s) : filename_(s) {}
  explicit File(const QString& s) : filename_(s.toUtf8().constData()) {}
  ~File() { close(); }

  gb::string fileName() const { return filename_; }

  bool open(int mode) {
    mode_ = mode;
    std::ios_base::openmode m = (mode & WriteOnly) ? std::ios_base::out : std::ios_base::in;
    if (!(mode & Text)) {
      m |= std::ios_base::binary;
    }

    if (filename_ == "-") {
      is_stdio_ = true;
      status_ = true;
    } else {
      fs_.open(filename_.c_str(), m);
      status_ = fs_.is_open();
    }

    if (!status_) {
      gbFatal("Cannot open '%s' for %s.", filename_.c_str(), (mode & WriteOnly) ? "write" : "read");
    }
    return status_;
  }

  // Poison pill: prevent bool from implicitly converting to int/open
  template <typename T>
    requires std::same_as<T, bool>
  bool open(T) = delete;

  void close() {
    if (!is_stdio_ && fs_.is_open()) {
      fs_.close();
    }
    status_ = false;
  }

  gb::string readAll() {
    if (is_stdio_) {
      std::istreambuf_iterator<char> begin(std::cin), end;
      return gb::string(std::string(begin, end));
    } else {
      if (!fs_.is_open()) return gb::string();
      fs_.seekg(0, std::ios::end);
      size_t size = fs_.tellg();
      gb::string buffer(size, ' ');
      fs_.seekg(0);
      fs_.read(&buffer[0], size);
      return buffer;
    }
  }

  gb::string readLine() {
    std::string line;
    if (is_stdio_) {
      std::getline(std::cin, line);
    } else {
      if (!fs_.is_open()) return gb::string();
      std::getline(fs_, line);
      // Keep newline for compatibility with QFile if needed,
      // but QFile::readLine usually keeps it. Let's add it back if we didn't hit EOF.
      if (!fs_.eof()) line += '\n';
    }
    return gb::string(line);
  }

  size_t read(char* data, size_t maxSize) {
    if (is_stdio_) {
      std::cin.read(data, maxSize);
      return std::cin.gcount();
    } else {
      if (!fs_.is_open()) return 0;
      fs_.read(data, maxSize);
      return fs_.gcount();
    }
  }

  void write(const gb::string& data) {
    if (is_stdio_) {
      std::cout << data;
    } else {
      fs_.write(data.c_str(), data.size());
    }
  }

  bool atEnd() const {
    if (is_stdio_) return std::cin.eof();
    return fs_.eof();
  }

private:
  gb::string filename_;
  std::fstream fs_;
  bool is_stdio_ = false;
  bool status_ = false;
  int mode_ = 0;
};

} // namespace gb
#endif // SRC_CORE_FILE_INCLUDED_H_

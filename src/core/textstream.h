/*
    Copyright (C) 2019-2021 Robert Lipe, gpsbabel.org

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
#ifndef SRC_CORE_TEXTSTREAM_INCLUDED_H_
#define SRC_CORE_TEXTSTREAM_INCLUDED_H_


#include <concepts>
#include <optional>
#include <QIODevice>               // for QIODevice
#include <QIODeviceBase>           // for QIODeviceBase::OpenMode
#include <QString>                 // for QString
#include <QTextStream>             // for QTextStream

#include "src/core/codecdevice.h"  // for CodecDevice
#include "src/core/file.h"         // for File
#include "src/core/gbtypes.h"      // for gb::string


namespace gpsbabel
{

class TextStream : public QTextStream
{
public:
  void open(const QString& fname, QIODevice::OpenMode mode, const char* codec = "UTF-8");
  void open(std::string_view fname, QIODevice::OpenMode mode, const char* codec = "UTF-8")
  {
    open(QString::fromUtf8(fname.data(), fname.size()), mode, codec);
  }
  void open_for_read(std::string_view fname, const char* codec = "UTF-8")
  {
    open(fname, QIODevice::ReadOnly, codec);
  }
  void open_for_write(std::string_view fname, const char* codec = "UTF-8")
  {
    open(fname, QIODevice::WriteOnly | QIODevice::Text, codec);
  }

  void setFixedNotation()
  {
    setRealNumberNotation(QTextStream::FixedNotation);
  }

  // Poison pill: prevent bool from implicitly converting to open mode
  template <typename T>
    requires std::same_as<T, bool>
  void open(std::string_view, T, const char* = nullptr) = delete;

  template <typename T>
    requires std::same_as<T, bool>
  void open(const QString&, T, const char* = nullptr) = delete;

  void close();

  std::optional<gb::string> readLine()
  {
    QString line = QTextStream::readLine();
    if (line.isNull()) {
      return std::nullopt;
    }
    return gb::string(line.toStdString());
  }

  bool readLineInto(gb::string* line)
  {
    QString qline;
    if (!QTextStream::readLineInto(&qline)) {
      return false;
    }
    if (line != nullptr) {
      *line = qline.toStdString();
    }
    return true;
  }
  using QTextStream::readLineInto;

private:
  gpsbabel::File* file_{nullptr};
  gpsbabel::CodecDevice* device_{nullptr};
};

} // namespace gpsbabel

inline QTextStream& operator<<(QTextStream& s, const std::string& str)
{
  return s << QString::fromUtf8(str.data(), str.size());
}

inline QTextStream& operator<<(QTextStream& s, const gb::string& str)
{
  return s << QString::fromUtf8(str.data(), str.size());
}

inline QTextStream& operator<<(QTextStream& s, std::string_view sv)
{
  return s << QString::fromUtf8(sv.data(), sv.size());
}

#endif // SRC_CORE_TEXTSTREAM_INCLUDED_H_

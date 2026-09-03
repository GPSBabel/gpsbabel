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


#include <QIODevice>               // for QIODevice
#include <QIODeviceBase>           // for QIODeviceBase::OpenMode
#include <QString>                 // for QString
#include <QTextStream>             // for QTextStream

#include "src/core/codecdevice.h"  // for CodecDevice
#include "src/core/file.h"         // for File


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
  void close();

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

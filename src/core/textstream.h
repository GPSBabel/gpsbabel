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
#include <cstdio>
#include <iomanip>
#include <optional>
#include <sstream>
#include <string>
#include <string_view>

#include <QIODevice>               // for QIODevice
#include <QIODeviceBase>           // for QIODeviceBase::OpenMode
#include <QString>                 // for QString
#include <QTextStream>             // for QTextStream compatibility while CodecDevice transitions

#include "src/core/codecdevice.h"  // for CodecDevice
#include "src/core/file.h"         // for File
#include "src/core/gbtypes.h"      // for gb::string


namespace gpsbabel
{

struct FieldWidthManip {
  int width;
};

struct PrecisionManip {
  int precision;
};

inline FieldWidthManip qSetFieldWidth(int w) { return {w}; }
inline PrecisionManip qSetRealNumberPrecision(int p) { return {p}; }

class TextStream
{
public:
  TextStream() = default;
  ~TextStream() { close(); }

  void open(std::string_view fname, QIODevice::OpenMode mode, const char* codec = "UTF-8");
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
    fixed_notation_ = true;
    if (qtextstream_ != nullptr) {
      qtextstream_->setRealNumberNotation(QTextStream::FixedNotation);
    }
  }

  int fieldWidth() const { return field_width_; }
  void setFieldWidth(int w)
  {
    field_width_ = w;
    if (qtextstream_ != nullptr) {
      qtextstream_->setFieldWidth(w);
    }
  }

  void setRealNumberPrecision(int p)
  {
    precision_ = p;
    if (qtextstream_ != nullptr) {
      qtextstream_->setRealNumberPrecision(p);
    }
  }

  // Poison pill: prevent bool from implicitly converting to open mode
  template <typename T>
    requires std::same_as<T, bool>
  void open(std::string_view, T, const char* = nullptr) = delete;

  template <typename T>
    requires std::same_as<T, bool>
  void open(const QString&, T, const char* = nullptr) = delete;

  void close();
  void flush();

  std::optional<gb::string> readLine();
  bool readLineInto(gb::string* line);

  // Manipulators
  TextStream& operator<<(FieldWidthManip m)
  {
    setFieldWidth(m.width);
    return *this;
  }

  TextStream& operator<<(PrecisionManip m)
  {
    setRealNumberPrecision(m.precision);
    return *this;
  }

  TextStream& operator<<(const QTextStreamManipulator& m)
  {
    if (qtextstream_ != nullptr) {
      *qtextstream_ << m;
    } else {
      struct ManipReader {
        void (QTextStream::*mf)(int);
        void (QTextStream::*mc)(QChar);
        int arg;
        QChar ch;
      };
      ManipReader r = *reinterpret_cast<const ManipReader*>(&m);
      if (r.mf == &QTextStream::setFieldWidth) {
        setFieldWidth(r.arg);
      } else if (r.mf == &QTextStream::setRealNumberPrecision) {
        setRealNumberPrecision(r.arg);
      }
    }
    return *this;
  }

  // Arithmetic and char outputs
  TextStream& operator<<(char c) { return writeFormatted(std::string_view(&c, 1)); }
  TextStream& operator<<(short v) { return writeFormatted(std::to_string(v)); }
  TextStream& operator<<(unsigned short v) { return writeFormatted(std::to_string(v)); }
  TextStream& operator<<(int v) { return writeFormatted(std::to_string(v)); }
  TextStream& operator<<(unsigned int v) { return writeFormatted(std::to_string(v)); }
  TextStream& operator<<(long v) { return writeFormatted(std::to_string(v)); }
  TextStream& operator<<(unsigned long v) { return writeFormatted(std::to_string(v)); }
  TextStream& operator<<(long long v) { return writeFormatted(std::to_string(v)); }
  TextStream& operator<<(unsigned long long v) { return writeFormatted(std::to_string(v)); }

  TextStream& operator<<(double v)
  {
    if (qtextstream_ != nullptr) {
      *qtextstream_ << v;
      return *this;
    }
    QString s = QString::number(v, fixed_notation_ ? 'f' : 'g', precision_);
    return writeFormatted(s.toStdString());
  }

  TextStream& operator<<(float v)
  {
    return *this << static_cast<double>(v);
  }

  // String types
  TextStream& operator<<(const char* str)
  {
    if (str == nullptr) return *this;
    return writeFormatted(str);
  }

  TextStream& operator<<(const std::string& str) { return writeFormatted(str); }
  TextStream& operator<<(const gb::string& str) { return writeFormatted(str); }
  TextStream& operator<<(std::string_view sv) { return writeFormatted(sv); }
  TextStream& operator<<(const QString& qs);

private:
  TextStream& writeFormatted(std::string_view sv);

  gpsbabel::File* file_{nullptr};
  gpsbabel::CodecDevice* device_{nullptr};
  QTextStream* qtextstream_{nullptr};
  int field_width_{0};
  int precision_{6};
  bool fixed_notation_{false};
};

} // namespace gpsbabel

#endif // SRC_CORE_TEXTSTREAM_INCLUDED_H_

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


#include <cstdint>           // for int64_t
#include <optional>          // for optional

#include <QByteArrayView>    // for QByteArrayView
#include <QFile>             // for QFile
#include <QIODevice>         // for QIODevice
#include <QIODeviceBase>           // for QIODeviceBase::OpenMode
#include <QStringConverter>  // for QStringConverter, QStringConverter::Utf8, QStringConverter::Encoding, QStringConverter::Utf16

#include "defs.h"            // for gbFatal, list_codecs
#include "src/core/textstream.h"
#include "src/core/file.h"   // for File


namespace gpsbabel
{

void TextStream::open(std::string_view fname, QIODevice::OpenMode mode, const char* codec_name)
{
  std::optional<QStringConverter::Encoding> encoding = QStringConverter::encodingForName(codec_name);
  bool use_stringconverter = encoding.has_value();

  /* When reading autodetect unicode.
   * The requested codec may not be supported by QStringConverter,
   * but autodetection may switch to a converter that is.
   */
  if (!use_stringconverter && (mode & QFile::ReadOnly)) {
    auto scanfile = gpsbabel::File(fname);
    scanfile.open(mode);
    char data[4];
    int64_t bytesread = scanfile.read(data, 4);
    scanfile.close();
    encoding = QStringConverter::encodingForData(QByteArrayView(data, bytesread));
    if (encoding.has_value()) {
      use_stringconverter = true;
    }
  }

  if (use_stringconverter) {
    file_ = new gpsbabel::File(fname);
    file_->open(mode);
  } else {
    device_ = new gpsbabel::CodecDevice(fname, codec_name);
    bool status = device_->open(mode);
    if (!status) {
      gbFatal("device not open %d\n", status);
    }
    qtextstream_ = new QTextStream(device_);
    qtextstream_->setEncoding(QStringConverter::Utf16);
  }
}

void TextStream::close()
{
  flush();
  if (qtextstream_ != nullptr) {
    delete qtextstream_;
    qtextstream_ = nullptr;
  }
  if (file_ != nullptr) {
    file_->close();
    delete file_;
    file_ = nullptr;
  }
  if (device_ != nullptr) {
    device_->close();
    delete device_;
    device_ = nullptr;
  }
}

void TextStream::flush()
{
  if (qtextstream_ != nullptr) {
    qtextstream_->flush();
  }
}

std::optional<gb::string> TextStream::readLine()
{
  if (qtextstream_ != nullptr) {
    QString line = qtextstream_->readLine();
    if (line.isNull()) {
      return std::nullopt;
    }
    return gb::string(line.toStdString());
  }

  if (file_ == nullptr || file_->atEnd()) {
    return std::nullopt;
  }
  gb::string line = file_->readLine();
  if (line.empty() && file_->atEnd()) {
    return std::nullopt;
  }
  // Strip trailing newline characters like QTextStream::readLine() does
  while (!line.empty() && (line.back() == '\r' || line.back() == '\n')) {
    line.pop_back();
  }
  // Convert through QString::fromUtf8 to match QTextStream behavior of replacing
  // invalid UTF-8 sequences with U+FFFD (0xEF 0xBF 0xBD).
  QString qline = QString::fromUtf8(line.data(), line.size());
  return gb::string(qline.toStdString());
}

bool TextStream::readLineInto(gb::string* line)
{
  auto opt = readLine();
  if (!opt.has_value()) {
    return false;
  }
  if (line != nullptr) {
    *line = std::move(opt.value());
  }
  return true;
}

TextStream& TextStream::writeFormatted(std::string_view sv)
{
  if (qtextstream_ != nullptr) {
    *qtextstream_ << QString::fromUtf8(sv.data(), sv.size());
    return *this;
  }

  if (file_ != nullptr) {
    if (field_width_ > 0 && static_cast<int>(sv.size()) < field_width_) {
      std::string pad(field_width_ - sv.size(), ' ');
      file_->write(pad.data(), pad.size());
      file_->write(sv.data(), sv.size());
    } else {
      file_->write(sv.data(), sv.size());
    }
  }
  return *this;
}

TextStream& TextStream::operator<<(const QString& qs)
{
  if (qtextstream_ != nullptr) {
    *qtextstream_ << qs;
    return *this;
  }
  QByteArray utf8 = qs.toUtf8();
  return writeFormatted(std::string_view(utf8.constData(), utf8.size()));
}

} // namespace gpsbabel

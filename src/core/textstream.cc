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

namespace
{

class FileDevice : public QIODevice
{
public:
  explicit FileDevice(gpsbabel::File* file) : file_(file) {}
  bool isSequential() const override { return true; }

protected:
  qint64 readData(char* data, qint64 maxlen) override
  {
    if (file_ == nullptr || file_->atEnd()) {
      return -1;
    }
    size_t n = file_->read(data, static_cast<size_t>(maxlen));
    if (n == 0 && file_->atEnd()) {
      return -1;
    }
    return static_cast<qint64>(n);
  }

  qint64 writeData(const char* data, qint64 len) override
  {
    if (file_ == nullptr) {
      return -1;
    }
    file_->write(data, static_cast<size_t>(len));
    return len;
  }

private:
  gpsbabel::File* file_{nullptr};
};

} // namespace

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
    file_device_ = new FileDevice(file_);
    file_device_->open(mode);
    setDevice(file_device_);
    setEncoding(encoding.value());

    if (mode & QFile::ReadOnly) {
      if (encoding.value() == QStringConverter::Utf8) {
        setAutoDetectUnicode(true);
      }
    }

    if (mode & QFile::WriteOnly) {
      // enable bom for all UTF codecs except UTF-8
      if (encoding.value() != QStringConverter::Utf8) {
        setGenerateByteOrderMark(true);
      }
    }
  } else {
    device_ = new gpsbabel::CodecDevice(fname, codec_name);
    bool status = device_->open(mode);
    if (!status) {
      gbFatal("device not open %d\n", status);
    }
    setDevice(device_);
    setEncoding(QStringConverter::Utf16);
  }
}

void TextStream::close()
{
  flush();
  if (file_device_ != nullptr) {
    file_device_->close();
    delete file_device_;
    file_device_ = nullptr;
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

} // namespace gpsbabel

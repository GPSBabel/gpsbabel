/*
    Pure C++20 streaming XML reader over tinyxml2 backend.

    Copyright (C) 2026 Robert Lipe, gpsbabel.org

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

#ifndef SRC_CORE_XMLSTREAMREADER_H_
#define SRC_CORE_XMLSTREAMREADER_H_

#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include <QString>
#include <QStringView>

#include "src/core/file.h"
#include "src/core/gbtypes.h"

namespace tinyxml2
{
class XMLDocument;
class XMLNode;
class XMLElement;
}

namespace gpsbabel
{

class XmlStreamNamespaceDeclaration
{
public:
  XmlStreamNamespaceDeclaration(std::string prefix, std::string uri)
    : prefix_(std::move(prefix)), uri_(std::move(uri)) {}

  std::string_view prefix() const { return prefix_; }
  std::string_view namespaceUri() const { return uri_; }

private:
  std::string prefix_;
  std::string uri_;
};

class XmlStreamAttribute
{
public:
  XmlStreamAttribute(std::string name, std::string value, std::string prefix = {}, std::string uri = {})
    : name_(std::move(name)), value_(std::move(value)), prefix_(std::move(prefix)), uri_(std::move(uri)) {}

  XmlStreamAttribute(std::string_view name, std::string_view value, std::string_view prefix = {}, std::string_view uri = {})
    : name_(name), value_(value), prefix_(prefix), uri_(uri) {}

  std::string_view name() const { return name_; }
  std::string_view value() const { return value_; }
  std::string_view prefix() const { return prefix_; }
  std::string_view namespaceUri() const { return uri_; }

  QString name_qstr() const { return QString::fromUtf8(name_.data(), name_.size()); }
  QString value_qstr() const { return QString::fromUtf8(value_.data(), value_.size()); }

private:
  std::string name_;
  std::string value_;
  std::string prefix_;
  std::string uri_;
};

class XmlStreamValue
{
public:
  XmlStreamValue() = default;
  XmlStreamValue(std::string_view v) : value_(v) {}

  std::string_view view() const { return value_; }
  operator std::string_view() const { return value_; }

  QString toString() const { return QString::fromUtf8(value_.data(), value_.size()); }
  operator QString() const { return toString(); }

  double toDouble(bool* ok = nullptr) const
  {
    try {
      size_t idx = 0;
      std::string s(value_);
      double d = std::stod(s, &idx);
      if (ok) *ok = (idx == s.size());
      return d;
    } catch (...) {
      if (ok) *ok = false;
      return 0.0;
    }
  }

  float toFloat(bool* ok = nullptr) const
  {
    return static_cast<float>(toDouble(ok));
  }

  int toInt(bool* ok = nullptr, int base = 10) const
  {
    try {
      size_t idx = 0;
      std::string s(value_);
      int i = std::stoi(s, &idx, base);
      if (ok) *ok = (idx == s.size());
      return i;
    } catch (...) {
      if (ok) *ok = false;
      return 0;
    }
  }

  int64_t toLongLong(bool* ok = nullptr, int base = 10) const
  {
    try {
      size_t idx = 0;
      std::string s(value_);
      int64_t i = std::stoll(s, &idx, base);
      if (ok) *ok = (idx == s.size());
      return i;
    } catch (...) {
      if (ok) *ok = false;
      return 0;
    }
  }

  int compare(std::string_view other, Qt::CaseSensitivity cs = Qt::CaseSensitive) const
  {
    if (cs == Qt::CaseSensitive) {
      return value_.compare(other);
    }
    return gb::case_ignore_equal(value_, other) ? 0 : 1;
  }

  int compare(const char* other, Qt::CaseSensitivity cs = Qt::CaseSensitive) const
  {
    return compare(std::string_view(other ? other : ""), cs);
  }

  bool isEmpty() const { return value_.empty(); }

private:
  std::string_view value_;
};

class XmlStreamAttributes
{
public:
  XmlStreamAttributes() = default;

  void add(std::string_view name, std::string_view value, std::string_view prefix = {}, std::string_view uri = {})
  {
    attrs_.emplace_back(name, value, prefix, uri);
  }

  bool empty() const { return attrs_.empty(); }
  size_t size() const { return attrs_.size(); }

  bool hasAttribute(std::string_view qualifiedName) const;
  bool hasAttribute(const char* qualifiedName) const
  {
    return hasAttribute(std::string_view(qualifiedName ? qualifiedName : ""));
  }

  std::optional<std::string_view> value_opt(std::string_view qualifiedName) const;
  XmlStreamValue value(std::string_view qualifiedName) const;
  XmlStreamValue value(const char* qualifiedName) const
  {
    return value(std::string_view(qualifiedName ? qualifiedName : ""));
  }

  const std::vector<XmlStreamAttribute>& list() const { return attrs_; }

private:
  std::vector<XmlStreamAttribute> attrs_;
};

class XmlStreamReader
{
public:
  enum TokenType {
    NoToken = 0,
    Invalid,
    StartDocument,
    EndDocument,
    StartElement,
    EndElement,
    Characters,
    Comment,
    DTD,
    EntityReference,
    ProcessingInstruction
  };

  enum ReadElementTextBehaviour {
    ErrorOnUnexpectedElement,
    IncludeChildElements,
    SkipChildElements
  };

  XmlStreamReader();
  explicit XmlStreamReader(gpsbabel::File* device);
  explicit XmlStreamReader(std::string_view data);
  explicit XmlStreamReader(const char* data) : XmlStreamReader(std::string_view(data ? data : "")) {}
  explicit XmlStreamReader(const QByteArray& data) : XmlStreamReader(std::string_view(data.constData(), data.size())) {}
  explicit XmlStreamReader(const QString& data);
  ~XmlStreamReader();

  XmlStreamReader(const XmlStreamReader&) = delete;
  XmlStreamReader& operator=(const XmlStreamReader&) = delete;

  void setDevice(gpsbabel::File* device);
  void addData(std::string_view data);

  TokenType readNext();
  bool readNextStartElement();
  void skipCurrentElement();

  TokenType tokenType() const { return token_type_; }
  bool isStartElement() const { return token_type_ == StartElement; }
  bool isEndElement() const { return token_type_ == EndElement; }
  bool isCharacters() const { return token_type_ == Characters; }
  bool isWhitespace() const;
  bool atEnd() const { return token_type_ == EndDocument || token_type_ == Invalid || at_end_; }
  bool hasError() const { return has_error_; }
  QString errorString() const { return QString::fromStdString(error_string_); }

  std::string_view name_view() const;
  std::string_view qualifiedName_view() const;
  std::string_view prefix_view() const;
  std::string_view namespaceUri_view() const;
  std::string_view text_view() const;

  std::string_view name() const;
  std::string_view qualifiedName() const;
  std::string_view prefix() const;
  std::string_view namespaceUri() const;
  std::string_view text() const;

  QString documentEncoding() const { return QString::fromStdString(document_encoding_); }

  const XmlStreamAttributes& attributes() const { return attributes_; }
  const std::vector<XmlStreamNamespaceDeclaration>& namespaceDeclarations() const { return ns_decls_; }

  QString readElementText(ReadElementTextBehaviour behaviour = ErrorOnUnexpectedElement);

  int lineNumber() const;
  int columnNumber() const;

private:
  void init_doc_from_data(std::string_view data);
  void parse_namespaces(const tinyxml2::XMLElement* elem);

  struct Impl;
  std::unique_ptr<Impl> impl_;

  TokenType token_type_{NoToken};
  bool has_error_{false};
  bool at_end_{false};
  std::string error_string_;
  std::string document_encoding_{"UTF-8"};

  std::string current_name_;
  std::string current_qname_;
  std::string current_prefix_;
  std::string current_uri_;
  std::string current_text_;
  XmlStreamAttributes attributes_;
  std::vector<XmlStreamNamespaceDeclaration> ns_decls_;
};

} // namespace gpsbabel

#endif // SRC_CORE_XMLSTREAMREADER_H_

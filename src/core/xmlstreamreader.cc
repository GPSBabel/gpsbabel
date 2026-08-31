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

#include "src/core/xmlstreamreader.h"

#include <algorithm>
#include <cctype>
#include <stack>
#include <string>
#include <unordered_map>
#include <vector>

#include "src/core/tinyxml2/tinyxml2.h"

namespace gpsbabel
{

bool XmlStreamAttributes::hasAttribute(std::string_view qualifiedName) const
{
  for (const auto& a : attrs_) {
    if (a.name() == qualifiedName) {
      return true;
    }
  }
  return false;
}

std::optional<std::string_view> XmlStreamAttributes::value_opt(std::string_view qualifiedName) const
{
  for (const auto& a : attrs_) {
    if (a.name() == qualifiedName) {
      return a.value();
    }
  }
  return std::nullopt;
}

XmlStreamValue XmlStreamAttributes::value(std::string_view qualifiedName) const
{
  auto opt = value_opt(qualifiedName);
  if (opt) {
    return XmlStreamValue(*opt);
  }
  return XmlStreamValue();
}

// Tree traversal event queue node
struct StreamEvent
{
  XmlStreamReader::TokenType type;
  const tinyxml2::XMLNode* node;
  std::string name;
  std::string qname;
  std::string prefix;
  std::string uri;
  std::string text;
  XmlStreamAttributes attrs;
  std::vector<XmlStreamNamespaceDeclaration> ns_decls;
};

struct XmlStreamReader::Impl
{
  std::string raw_data;
  tinyxml2::XMLDocument doc;
  std::vector<StreamEvent> events;
  size_t event_index{0};
  std::unordered_map<std::string, std::string> ns_map; // prefix -> uri

  void build_events(const tinyxml2::XMLNode* node);
};

void XmlStreamReader::Impl::build_events(const tinyxml2::XMLNode* node)
{
  if (!node) return;

  const auto* el = node->ToElement();
  const auto* text = node->ToText();
  const auto* comment = node->ToComment();
  const auto* decl = node->ToDeclaration();

  if (decl) {
    // Already extracted document encoding during parsing if present
  } else if (el) {
    StreamEvent ev;
    ev.type = XmlStreamReader::StartElement;
    ev.node = el;

    std::string full_name = el->Value() ? el->Value() : "";
    ev.qname = full_name;

    auto colon = full_name.find(':');
    if (colon != std::string::npos) {
      ev.prefix = full_name.substr(0, colon);
      ev.name = full_name.substr(colon + 1);
    } else {
      ev.name = full_name;
    }

    // Collect attributes
    for (const auto* a = el->FirstAttribute(); a; a = a->Next()) {
      std::string a_name = a->Name() ? a->Name() : "";
      std::string a_val = a->Value() ? a->Value() : "";
      std::string a_prefix;
      auto a_colon = a_name.find(':');
      if (a_colon != std::string::npos) {
        a_prefix = a_name.substr(0, a_colon);
      }
      if (a_prefix == "xmlns") {
        std::string ns_prefix = a_name.substr(a_colon + 1);
        ns_map[ns_prefix] = a_val;
        ev.ns_decls.emplace_back(ns_prefix, a_val);
      } else if (a_name == "xmlns") {
        ns_map[""] = a_val;
        ev.ns_decls.emplace_back("", a_val);
      }
      ev.attrs.add(a_name, a_val, a_prefix, "");
    }

    if (!ev.prefix.empty()) {
      auto it = ns_map.find(ev.prefix);
      if (it != ns_map.end()) {
        ev.uri = it->second;
      }
    } else {
      auto it = ns_map.find("");
      if (it != ns_map.end()) {
        ev.uri = it->second;
      }
    }

    events.push_back(ev);

    auto prev_ns_map = ns_map;

    // Recursively process children
    for (const auto* child = node->FirstChild(); child; child = child->NextSibling()) {
      build_events(child);
    }

    ns_map = std::move(prev_ns_map);

    // End element event
    StreamEvent end_ev;
    end_ev.type = XmlStreamReader::EndElement;
    end_ev.node = el;
    end_ev.name = ev.name;
    end_ev.qname = ev.qname;
    end_ev.prefix = ev.prefix;
    end_ev.uri = ev.uri;
    events.push_back(end_ev);

  } else if (text) {
    StreamEvent ev;
    ev.type = XmlStreamReader::Characters;
    ev.node = text;
    ev.text = text->Value() ? text->Value() : "";
    events.push_back(ev);
  } else if (comment) {
    StreamEvent ev;
    ev.type = XmlStreamReader::Comment;
    ev.node = comment;
    ev.text = comment->Value() ? comment->Value() : "";
    events.push_back(ev);
  }
}

XmlStreamReader::XmlStreamReader() : impl_(std::make_unique<Impl>()) {}

XmlStreamReader::XmlStreamReader(gpsbabel::File* device) : impl_(std::make_unique<Impl>())
{
  setDevice(device);
}

XmlStreamReader::XmlStreamReader(std::string_view data) : impl_(std::make_unique<Impl>())
{
  addData(data);
}

XmlStreamReader::XmlStreamReader(const QString& data) : impl_(std::make_unique<Impl>())
{
  QByteArray u = data.toUtf8();
  addData(std::string_view(u.constData(), u.size()));
}

XmlStreamReader::~XmlStreamReader() = default;

void XmlStreamReader::setDevice(gpsbabel::File* device)
{
  if (!device) return;
  auto data = device->readAll();
  addData(std::string_view(data.constData(), data.size()));
}

void XmlStreamReader::addData(std::string_view data)
{
  init_doc_from_data(data);
}

void XmlStreamReader::init_doc_from_data(std::string_view data)
{
  impl_->raw_data = std::string(data);
  tinyxml2::XMLError err = impl_->doc.Parse(impl_->raw_data.c_str(), impl_->raw_data.size());

  if (err != tinyxml2::XML_SUCCESS) {
    has_error_ = true;
    error_string_ = impl_->doc.ErrorStr();
    token_type_ = Invalid;
    return;
  }

  // Parse document encoding declaration if present
  const auto* decl = impl_->doc.FirstChild() ? impl_->doc.FirstChild()->ToDeclaration() : nullptr;
  if (decl && decl->Value()) {
    std::string decl_str = decl->Value();
    auto enc_pos = decl_str.find("encoding=\"");
    if (enc_pos != std::string::npos) {
      auto enc_end = decl_str.find('"', enc_pos + 10);
      if (enc_end != std::string::npos) {
        document_encoding_ = decl_str.substr(enc_pos + 10, enc_end - (enc_pos + 10));
      }
    }
  }

  // Build events
  StreamEvent start_doc;
  start_doc.type = StartDocument;
  impl_->events.push_back(start_doc);

  for (const auto* node = impl_->doc.FirstChild(); node; node = node->NextSibling()) {
    impl_->build_events(node);
  }

  StreamEvent end_doc;
  end_doc.type = EndDocument;
  impl_->events.push_back(end_doc);

  impl_->event_index = 0;
  token_type_ = NoToken;
}

XmlStreamReader::TokenType XmlStreamReader::readNext()
{
  if (has_error_) {
    return Invalid;
  }

  if (impl_->event_index >= impl_->events.size()) {
    token_type_ = EndDocument;
    at_end_ = true;
    return token_type_;
  }

  const auto& ev = impl_->events[impl_->event_index++];
  token_type_ = ev.type;
  current_name_ = ev.name;
  current_qname_ = ev.qname;
  current_prefix_ = ev.prefix;
  current_uri_ = ev.uri;
  current_text_ = ev.text;
  attributes_ = ev.attrs;
  ns_decls_ = ev.ns_decls;

  if (token_type_ == EndDocument) {
    at_end_ = true;
  }

  return token_type_;
}

bool XmlStreamReader::readNextStartElement()
{
  while (readNext() != EndDocument && token_type_ != Invalid) {
    if (token_type_ == StartElement) {
      return true;
    }
  }
  return false;
}

void XmlStreamReader::skipCurrentElement()
{
  int depth = 1;
  while (depth > 0 && readNext() != EndDocument && token_type_ != Invalid) {
    if (token_type_ == StartElement) {
      depth++;
    } else if (token_type_ == EndElement) {
      depth--;
    }
  }
}

bool XmlStreamReader::isWhitespace() const
{
  return std::all_of(current_text_.begin(), current_text_.end(), [](unsigned char c) {
    return std::isspace(c);
  });
}

std::string_view XmlStreamReader::name_view() const { return current_name_; }
std::string_view XmlStreamReader::qualifiedName_view() const { return current_qname_; }
std::string_view XmlStreamReader::prefix_view() const { return current_prefix_; }
std::string_view XmlStreamReader::namespaceUri_view() const { return current_uri_; }
std::string_view XmlStreamReader::text_view() const { return current_text_; }

QString XmlStreamReader::name() const { return QString::fromUtf8(current_name_.data(), current_name_.size()); }
QString XmlStreamReader::qualifiedName() const { return QString::fromUtf8(current_qname_.data(), current_qname_.size()); }
QString XmlStreamReader::prefix() const { return QString::fromUtf8(current_prefix_.data(), current_prefix_.size()); }
QString XmlStreamReader::namespaceUri() const { return QString::fromUtf8(current_uri_.data(), current_uri_.size()); }
QString XmlStreamReader::text() const { return QString::fromUtf8(current_text_.data(), current_text_.size()); }

QString XmlStreamReader::readElementText(ReadElementTextBehaviour behaviour)
{
  if (token_type_ != StartElement) {
    return {};
  }

  std::string result;
  int depth = 1;
  while (depth > 0 && readNext() != EndDocument && token_type_ != Invalid) {
    if (token_type_ == Characters) {
      result.append(current_text_);
    } else if (token_type_ == StartElement) {
      if (behaviour == ErrorOnUnexpectedElement) {
        has_error_ = true;
        error_string_ = "Unexpected child element in readElementText";
        token_type_ = Invalid;
        return QString::fromUtf8(result.data(), result.size());
      } else if (behaviour == IncludeChildElements) {
        depth++;
      } else if (behaviour == SkipChildElements) {
        skipCurrentElement();
      }
    } else if (token_type_ == EndElement) {
      depth--;
    }
  }
  return QString::fromUtf8(result.data(), result.size());
}

int XmlStreamReader::lineNumber() const
{
  return 1;
}

int XmlStreamReader::columnNumber() const
{
  return 1;
}

} // namespace gpsbabel

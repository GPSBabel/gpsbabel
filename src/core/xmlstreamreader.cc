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

// Tree traversal implementation
struct XmlStreamReader::Impl
{
  std::string raw_data;
  tinyxml2::XMLDocument doc;
  const tinyxml2::XMLNode* current_node{nullptr};
};

XmlStreamReader::XmlStreamReader() : impl_(std::make_unique<Impl>()) {}

XmlStreamReader::XmlStreamReader(gpsbabel::File* device) : impl_(std::make_unique<Impl>())
{
  setDevice(device);
}

XmlStreamReader::XmlStreamReader(std::string_view data) : impl_(std::make_unique<Impl>())
{
  addData(data);
}

XmlStreamReader::~XmlStreamReader() = default;

void XmlStreamReader::setDevice(gpsbabel::File* device)
{
  if (!device) return;
  auto data = device->readAll();
  addData(std::string_view(data.data(), data.size()));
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

  impl_->current_node = impl_->doc.FirstChild();
  token_type_ = NoToken;
}

XmlStreamReader::TokenType XmlStreamReader::enter_node(const tinyxml2::XMLNode* node)
{
  while (node != nullptr) {
    impl_->current_node = node;
    if (const auto* el = node->ToElement()) {
      setup_element(el);
      return token_type_ = StartElement;
    }
    if (const auto* text = node->ToText()) {
      setup_text(text->Value() ? text->Value() : "");
      return token_type_ = Characters;
    }
    if (const auto* comment = node->ToComment()) {
      setup_text(comment->Value() ? comment->Value() : "");
      return token_type_ = Comment;
    }
    if (const auto* next = node->NextSibling()) {
      node = next;
      continue;
    }
    if (const auto* parent_el = node->Parent() ? node->Parent()->ToElement() : nullptr) {
      return leave_element(parent_el);
    }
    break;
  }
  at_end_ = true;
  return token_type_ = EndDocument;
}

XmlStreamReader::TokenType XmlStreamReader::leave_element(const tinyxml2::XMLElement* el)
{
  impl_->current_node = el;
  current_text_ = {};
  std::string_view val = el->Value() ? el->Value() : "";
  current_qname_ = val;
  auto colon = val.find(':');
  if (colon != std::string_view::npos) {
    current_prefix_ = val.substr(0, colon);
    current_name_ = val.substr(colon + 1);
  } else {
    current_prefix_ = {};
    current_name_ = val;
  }
  current_uri_ = resolve_prefix(el, current_prefix_);
  attributes_.clear();
  ns_decls_.clear();
  return token_type_ = EndElement;
}

void XmlStreamReader::setup_element(const tinyxml2::XMLElement* el)
{
  current_text_ = {};
  std::string_view val = el->Value() ? el->Value() : "";
  current_qname_ = val;
  auto colon = val.find(':');
  if (colon != std::string_view::npos) {
    current_prefix_ = val.substr(0, colon);
    current_name_ = val.substr(colon + 1);
  } else {
    current_prefix_ = {};
    current_name_ = val;
  }

  current_uri_ = resolve_prefix(el, current_prefix_);

  attributes_.clear();
  ns_decls_.clear();
  for (const auto* a = el->FirstAttribute(); a; a = a->Next()) {
    std::string_view aname = a->Name() ? a->Name() : "";
    std::string_view aval = a->Value() ? a->Value() : "";
    std::string_view aprefix;
    auto acolon = aname.find(':');
    if (acolon != std::string_view::npos) {
      aprefix = aname.substr(0, acolon);
    }
    if (aname.starts_with("xmlns:")) {
      ns_decls_.emplace_back(std::string(aname.substr(6)), std::string(aval));
    } else if (aname == "xmlns") {
      ns_decls_.emplace_back(std::string(""), std::string(aval));
    }
    attributes_.add(aname, aval, aprefix, "");
  }
}

void XmlStreamReader::setup_text(std::string_view text)
{
  current_text_ = text;
  current_name_ = {};
  current_qname_ = {};
  current_prefix_ = {};
  current_uri_ = {};
  attributes_.clear();
  ns_decls_.clear();
}

std::string_view XmlStreamReader::resolve_prefix(const tinyxml2::XMLElement* elem, std::string_view prefix)
{
  for (const auto* el = elem; el; el = el->Parent() ? el->Parent()->ToElement() : nullptr) {
    for (const auto* a = el->FirstAttribute(); a; a = a->Next()) {
      std::string_view aname = a->Name() ? a->Name() : "";
      if (prefix.empty()) {
        if (aname == "xmlns") {
          return a->Value() ? a->Value() : "";
        }
      } else {
        if (aname.starts_with("xmlns:") && aname.substr(6) == prefix) {
          return a->Value() ? a->Value() : "";
        }
      }
    }
  }
  return {};
}

XmlStreamReader::TokenType XmlStreamReader::readNext()
{
  if (has_error_ || at_end_) {
    return Invalid;
  }

  if (token_type_ == NoToken) {
    return token_type_ = StartDocument;
  }

  if (token_type_ == StartDocument) {
    if (!impl_->current_node) {
      at_end_ = true;
      return token_type_ = EndDocument;
    }
    return enter_node(impl_->current_node);
  }

  if (token_type_ == StartElement) {
    if (impl_->current_node->FirstChild()) {
      return enter_node(impl_->current_node->FirstChild());
    } else {
      return leave_element(impl_->current_node->ToElement());
    }
  }

  const tinyxml2::XMLNode* n = impl_->current_node;
  while (n) {
    if (n->NextSibling()) {
      return enter_node(n->NextSibling());
    }
    n = n->Parent();
    if (n && n->ToElement()) {
      return leave_element(n->ToElement());
    }
  }

  at_end_ = true;
  return token_type_ = EndDocument;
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

std::string_view XmlStreamReader::name() const { return current_name_; }
std::string_view XmlStreamReader::qualifiedName() const { return current_qname_; }
std::string_view XmlStreamReader::prefix() const { return current_prefix_; }
std::string_view XmlStreamReader::namespaceUri() const { return current_uri_; }
std::string_view XmlStreamReader::text() const { return current_text_; }

gb::string XmlStreamReader::readElementText(ReadElementTextBehaviour behaviour)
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
        return gb::string(result);
      } else if (behaviour == IncludeChildElements) {
        depth++;
      } else if (behaviour == SkipChildElements) {
        skipCurrentElement();
      }
    } else if (token_type_ == EndElement) {
      depth--;
    }
  }
  return gb::string(result);
}

int XmlStreamReader::lineNumber() const
{
  if (impl_ && impl_->current_node) {
    return impl_->current_node->GetLineNum();
  }
  return 1;
}

int XmlStreamReader::columnNumber() const
{
  return 1;
}

} // namespace gpsbabel

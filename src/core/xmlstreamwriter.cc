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

#include "src/core/xmlstreamwriter.h"

#include <cassert>
#include <string>
#include <string_view>
#include <utility>

#include "defs.h"
#include "src/core/file.h"
#include "src/core/logging.h"

namespace gpsbabel
{

XmlStreamWriter::XmlStreamWriter(gpsbabel::File* device)
  : file_device_(device)
{
}

XmlStreamWriter::XmlStreamWriter(QString* string_buffer)
  : qstring_buffer_(string_buffer)
{
}

XmlStreamWriter::XmlStreamWriter(std::string* string_buffer)
  : std_string_buffer_(string_buffer)
{
}

XmlStreamWriter::~XmlStreamWriter()
{
}

void XmlStreamWriter::setAutoFormatting(bool enable)
{
  auto_formatting_ = enable;
}

void XmlStreamWriter::setAutoFormattingIndent(int spaces)
{
  indent_spaces_ = spaces;
}

void XmlStreamWriter::rawWrite(std::string_view text)
{
  if (file_device_) {
    file_device_->write(text.data(), text.size());
  } else if (qstring_buffer_) {
    qstring_buffer_->append(QString::fromUtf8(text.data(), text.size()));
  } else if (std_string_buffer_) {
    std_string_buffer_->append(text.data(), text.size());
  }
}

void XmlStreamWriter::writeIndent()
{
  if (auto_formatting_) {
    rawWrite("\n");
    if (indent_spaces_ > 0 && depth_ > 0) {
      std::string pad(depth_ * indent_spaces_, ' ');
      rawWrite(pad);
    }
  }
}

void XmlStreamWriter::closeOpeningTag()
{
  if (empty_tag_open_) {
    rawWrite("/>");
    empty_tag_open_ = false;
  } else if (tag_open_) {
    rawWrite(">");
    tag_open_ = false;
  }
}

static bool is_xml_valid_char(unsigned char c)
{
  if (c == 0x9 || c == 0xA || c == 0xD) return true;
  return c >= 0x20;
}

void XmlStreamWriter::escapeAndWriteText(std::string_view text)
{
  for (char c : text) {
    if (!is_xml_valid_char(static_cast<unsigned char>(c))) {
      continue;
    }
    switch (c) {
    case '&': rawWrite("&amp;"); break;
    case '<': rawWrite("&lt;"); break;
    case '>': rawWrite("&gt;"); break;
    case '"': rawWrite("&quot;"); break;
    default:
      rawWrite(std::string_view(&c, 1));
      break;
    }
  }
}

void XmlStreamWriter::escapeAndWriteAttr(std::string_view text)
{
  for (char c : text) {
    if (!is_xml_valid_char(static_cast<unsigned char>(c))) {
      continue;
    }
    switch (c) {
    case '&': rawWrite("&amp;"); break;
    case '<': rawWrite("&lt;"); break;
    case '>': rawWrite("&gt;"); break;
    case '"': rawWrite("&quot;"); break;
    case '\t': rawWrite("&#x9;"); break;
    case '\n': rawWrite("&#xA;"); break;
    case '\r': rawWrite("&#xD;"); break;
    default:
      rawWrite(std::string_view(&c, 1));
      break;
    }
  }
}

void XmlStreamWriter::writeComment(XmlStringView text)
{
  closeOpeningTag();
  if (!last_was_text_) {
    writeIndent();
  }
  rawWrite("<!--");
  rawWrite(text.view());
  rawWrite("-->");
  last_was_text_ = false;
}

void XmlStreamWriter::writeStartDocument(XmlStringView version, XmlStringView encoding)
{
  rawWrite("<?xml version=\"");
  rawWrite(version.view());
  rawWrite("\" encoding=\"");
  rawWrite(encoding.view());
  rawWrite("\"?>");
  last_was_text_ = false;
}

void XmlStreamWriter::writeStartDocument(XmlStringView version, bool standalone)
{
  rawWrite("<?xml version=\"");
  rawWrite(version.view());
  rawWrite("\" encoding=\"UTF-8\" standalone=\"");
  rawWrite(standalone ? "yes" : "no");
  rawWrite("\"?>");
  last_was_text_ = false;
}

void XmlStreamWriter::writeEndDocument()
{
  closeOpeningTag();
  while (!element_stack_.empty()) {
    writeEndElement();
  }
  rawWrite("\n");
}

void XmlStreamWriter::writeStartElement(XmlStringView name)
{
  closeOpeningTag();
  if (!last_was_text_) {
    writeIndent();
  }
  rawWrite("<");
  rawWrite(name.view());
  element_stack_.emplace_back(name.view());
  tag_open_ = true;
  last_was_text_ = false;
  ++depth_;

  if (!pending_namespaces_.empty()) {
    auto ns_list = std::move(pending_namespaces_);
    pending_namespaces_.clear();
    for (const auto& [ns_uri, prefix] : ns_list) {
      writeNamespace(ns_uri, prefix);
    }
  }
}

void XmlStreamWriter::writeEndElement()
{
  if (empty_tag_open_) {
    rawWrite("/>");
    empty_tag_open_ = false;
  }
  if (element_stack_.empty()) {
    return;
  }
  --depth_;
  gb::string tag = std::move(element_stack_.back());
  element_stack_.pop_back();

  if (tag_open_) {
    // Self-closing
    rawWrite("/>");
    tag_open_ = false;
  } else {
    if (!last_was_text_) {
      writeIndent();
    }
    rawWrite("</");
    rawWrite(tag);
    rawWrite(">");
  }
  last_was_text_ = false;
}

void XmlStreamWriter::writeEmptyElement(XmlStringView name)
{
  closeOpeningTag();
  if (!last_was_text_) {
    writeIndent();
  }
  rawWrite("<");
  rawWrite(name.view());
  empty_tag_open_ = true;
  last_was_text_ = false;
}

void XmlStreamWriter::writeAttribute(XmlStringView name, XmlStringView value)
{
  if (!tag_open_ && !empty_tag_open_) {
    return;
  }
  rawWrite(" ");
  rawWrite(name.view());
  rawWrite("=\"");
  escapeAndWriteAttr(value.view());
  rawWrite("\"");
}

void XmlStreamWriter::writeNamespace(XmlStringView namespaceUri, XmlStringView prefix)
{
  if (!tag_open_ && !empty_tag_open_) {
    pending_namespaces_.emplace_back(gb::string(namespaceUri.view()), gb::string(prefix.view()));
    return;
  }
  rawWrite(" ");
  if (prefix.view().empty()) {
    rawWrite("xmlns=\"");
  } else {
    rawWrite("xmlns:");
    rawWrite(prefix.view());
    rawWrite("=\"");
  }
  escapeAndWriteAttr(namespaceUri.view());
  rawWrite("\"");
}

void XmlStreamWriter::writeCharacters(XmlStringView text)
{
  closeOpeningTag();
  escapeAndWriteText(text.view());
  last_was_text_ = true;
}

void XmlStreamWriter::writeCDATA(XmlStringView text)
{
  closeOpeningTag();
  rawWrite("<![CDATA[");
  rawWrite(text.view());
  rawWrite("]]>");
  last_was_text_ = true;
}

void XmlStreamWriter::writeTextElement(XmlStringView name, XmlStringView text)
{
  writeStartElement(name);
  writeCharacters(text);
  writeEndElement();
}

void XmlStreamWriter::writeOptionalTextElement(XmlStringView name, XmlStringView text)
{
  if (!text.view().empty()) {
    writeTextElement(name, text);
  }
}

/*
 * Stack-based conditional writing
 */
XmlStreamWriter::xml_stack_list_entry_t& XmlStreamWriter::activeStack()
{
  if (stack_list_.empty()) {
    gbFatal("xmlstreamwriter: programming error: the stack* functions are used incorrectly.\n");
  }
  return stack_list_.back();
}

void XmlStreamWriter::stackAttribute(XmlStringView name, XmlStringView value)
{
  activeStack().append(xml_command(xml_wrt_cmd_t::attribute, gb::string(name.view()), gb::string(value.view())));
}

void XmlStreamWriter::stackNamespace(XmlStringView namespaceUri, XmlStringView prefix)
{
  activeStack().append(xml_command(xml_wrt_cmd_t::name_space, gb::string(namespaceUri.view()), gb::string(prefix.view())));
}

void XmlStreamWriter::stackOptionalStartElement(XmlStringView name)
{
  stack_list_.emplace_back();
  stackStartElement(name);
}

void XmlStreamWriter::stackStartElement(XmlStringView name)
{
  activeStack().append(xml_command(xml_wrt_cmd_t::start_element, gb::string(name.view())));
}

void XmlStreamWriter::stackTextElement(XmlStringView name, XmlStringView text)
{
  activeStack().append(xml_command(xml_wrt_cmd_t::text_element, gb::string(name.view()), gb::string(text.view())));
}

void XmlStreamWriter::stackOptionalTextElement(XmlStringView name, XmlStringView text)
{
  if (!text.view().empty()) {
    stackTextElement(name, text);
  }
}

void XmlStreamWriter::stackEndElement()
{
  xml_stack_list_entry_t& active_stack = activeStack();
  active_stack.append(xml_command(xml_wrt_cmd_t::end_element));

  // Has the active_stack OptionalStartElement been paired with an EndElement?
  if (active_stack.element_depth == 0) {
    xml_stack_list_entry_t completed_stack = std::move(stack_list_.back());
    stack_list_.pop_back();

    if (completed_stack.element_count > 1) {
      if (!stack_list_.empty()) {
        stack_list_.back().append(completed_stack);
      } else {
        for (const auto& command : completed_stack.stack) {
          switch (command.type) {
          case xml_wrt_cmd_t::start_element:
            writeStartElement(command.name);
            break;
          case xml_wrt_cmd_t::attribute:
            writeAttribute(command.name, command.value);
            break;
          case xml_wrt_cmd_t::name_space:
            writeNamespace(command.name, command.value);
            break;
          case xml_wrt_cmd_t::text_element:
            writeTextElement(command.name, command.value);
            break;
          case xml_wrt_cmd_t::end_element:
            writeEndElement();
            break;
          }
        }
      }
    }
  }
}

} // namespace gpsbabel

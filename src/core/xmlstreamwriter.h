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

#ifndef XMLSTREAMWRITER_H
#define XMLSTREAMWRITER_H

#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "src/core/datetime.h"
#include "src/core/file.h"
#include "src/core/gbtypes.h"

namespace gpsbabel
{

class XmlStringView
{
public:
  XmlStringView(const char* s) : view_(s ? s : "") {}
  XmlStringView(std::string_view sv) : view_(sv) {}
  XmlStringView(const std::string& s) : view_(s) {}
  XmlStringView(const QString& qs)
    : utf8_(qs.toUtf8()), view_(utf8_.constData(), utf8_.size()) {}
  template <typename OptionT>
    requires requires(const OptionT& opt) { { opt.get() } -> std::convertible_to<QString>; }
  XmlStringView(const OptionT& opt)
    : utf8_(opt.get().toUtf8()), view_(utf8_.constData(), utf8_.size()) {}

  std::string_view view() const { return view_; }
  operator std::string_view() const { return view_; }

private:
  QByteArray utf8_;
  std::string_view view_;
};

class XmlStreamWriter
{
public:
  explicit XmlStreamWriter(gpsbabel::File* device);
  explicit XmlStreamWriter(QString* string_buffer);
  explicit XmlStreamWriter(std::string* string_buffer);
  ~XmlStreamWriter();

  XmlStreamWriter(const XmlStreamWriter&) = delete;
  XmlStreamWriter& operator=(const XmlStreamWriter&) = delete;

  /* Basic XML Writing */
  void setAutoFormatting(bool enable);
  void setAutoFormattingIndent(int spaces);

  void writeStartDocument(XmlStringView version = "1.0", XmlStringView encoding = "UTF-8");
  void writeStartDocument(XmlStringView version, bool standalone);
  void writeEndDocument();

  void writeComment(XmlStringView text);
  void writeStartElement(XmlStringView name);
  void writeEndElement();
  void writeEmptyElement(XmlStringView name);

  void writeAttribute(XmlStringView name, XmlStringView value);
  void writeNamespace(XmlStringView namespaceUri, XmlStringView prefix = "");
  void writeDefaultNamespace(XmlStringView namespaceUri)
  {
    writeNamespace(namespaceUri, "");
  }
  void writeCharacters(XmlStringView text);
  void writeCDATA(XmlStringView text);

  void writeTextElement(XmlStringView name, XmlStringView text);
  void writeOptionalTextElement(XmlStringView name, XmlStringView text);

  template <typename T>
  void writeOptionalTextElement(XmlStringView name, const std::optional<T>& opt)
  {
    if (opt.has_value()) {
      writeOptionalTextElement(name, *opt);
    }
  }

  /* Stack-based (conditional element tree) Methods */
  void stackStartElement(XmlStringView name);
  void stackOptionalStartElement(XmlStringView name);
  void stackEndElement();
  void stackAttribute(XmlStringView name, XmlStringView value);
  void stackNamespace(XmlStringView namespaceUri, XmlStringView prefix = "");
  void stackTextElement(XmlStringView name, XmlStringView text);
  void stackOptionalTextElement(XmlStringView name, XmlStringView text);

  template <typename T>
  void stackOptionalTextElement(XmlStringView name, const std::optional<T>& opt)
  {
    if (opt.has_value()) {
      stackOptionalTextElement(name, *opt);
    }
  }

private:
  void rawWrite(std::string_view text);
  void writeIndent();
  void escapeAndWriteText(std::string_view text);
  void escapeAndWriteAttr(std::string_view text);
  void closeOpeningTag();

  enum class xml_wrt_cmd_t {
    start_element,
    attribute,
    name_space,
    text_element,
    end_element
  };

  struct xml_command {
    xml_command(xml_wrt_cmd_t t, gb::string n = {}, gb::string v = {})
      : type(t), name(std::move(n)), value(std::move(v)) {}

    xml_wrt_cmd_t type;
    gb::string name;
    gb::string value;
  };

  struct xml_stack_list_entry_t {
    void append(const xml_stack_list_entry_t& other)
    {
      stack.insert(stack.end(), other.stack.begin(), other.stack.end());
      element_count += other.element_count;
    }

    void append(xml_command cmd)
    {
      switch (cmd.type) {
      case xml_wrt_cmd_t::start_element:
        ++element_count;
        ++element_depth;
        break;
      case xml_wrt_cmd_t::text_element:
        ++element_count;
        break;
      case xml_wrt_cmd_t::end_element:
        --element_depth;
        break;
      case xml_wrt_cmd_t::attribute:
      case xml_wrt_cmd_t::name_space:
        break;
      }
      stack.push_back(std::move(cmd));
    }

    std::vector<xml_command> stack;
    int element_count{0};
    int element_depth{0};
  };

  xml_stack_list_entry_t& activeStack();

  gpsbabel::File* file_device_{nullptr};
  QString* qstring_buffer_{nullptr};
  std::string* std_string_buffer_{nullptr};

  bool auto_formatting_{false};
  int indent_spaces_{0};
  int depth_{0};
  bool tag_open_{false};
  bool empty_tag_open_{false};
  bool last_was_text_{false};

  std::vector<std::pair<gb::string, gb::string>> pending_namespaces_;
  std::vector<gb::string> element_stack_;
  std::vector<xml_stack_list_entry_t> stack_list_;
};

} // namespace gpsbabel

#endif // XMLSTREAMWRITER_H

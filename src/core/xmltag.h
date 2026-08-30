/*
    Copyright (C) 2002-2013 Robert Lipe, gpsbabel.org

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
#ifndef SRC_CORE_XMLTAG_H
#define SRC_CORE_XMLTAG_H

#include <string_view>
#include <utility>
#include <vector>

#include "formspec.h"            // for FormatSpecificData, FsType
#include "src/core/gbtypes.h"    // for gb::string


class XmlTag
{
public:

  /* Member Functions */

  XmlTag* xml_findnext(const XmlTag* root, std::string_view name);
  XmlTag* xml_findfirst(std::string_view name);
  gb::string xml_attribute(std::string_view attrname) const;

  /* Data Members */

  gb::string tagname;
  gb::string cdata;
  gb::string parentcdata;
  std::vector<std::pair<gb::string, gb::string>> attributes;
  XmlTag* parent{nullptr};
  XmlTag* sibling{nullptr};
  XmlTag* child{nullptr};

private:

  /* Member Functions */

  XmlTag* xml_next(const XmlTag* root);
};

struct fs_xml : FormatSpecificData {
  explicit fs_xml(FsType type) : FormatSpecificData(type) {}
private:
  fs_xml(const fs_xml&) = default;
public:
  fs_xml& operator=(const fs_xml&) = delete;
  fs_xml(fs_xml&&) = delete;
  fs_xml& operator=(fs_xml&&) = delete;
  ~fs_xml() override;

  fs_xml* clone() const override;

  XmlTag* tag{nullptr};
};
#endif // SRC_CORE_XMLTAG_H

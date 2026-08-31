/*
    Common utilities for XML-based formats.

    Copyright (C) 2004, 2005, 2006, 2007 Robert Lipe, robertlipe+source@gpsbabel.org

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

#include "xmlgeneric.h"

#include <algorithm>             // for for_each
#include <utility>               // for as_const

#include <QByteArray>            // for QByteArray
#include <QIODevice>             // for QIODevice
#include <QLatin1Char>           // for QLatin1Char
#include <QStringView>           // for QStringView
#include <QTextCodec>            // for QTextCodec
#include <QtGlobal>              // for qPrintable

#include "defs.h"                // for gbFatal
#include "src/core/file.h"       // for File
#include "src/core/xmlstreamreader.h"

/***********************************************************************
 * These implement a simple interface for "generic" XML that
 * maps reasonably close to  1:1 between XML tags and internal data
 * structures.
 *
 * It doesn't work well for formats (like GPX) that really are "real"
 * XML with extended namespaces and such, but it handles many simpler
 * xml strains and insulates us from a lot of the grubbiness of expat.
 */

XmlGenericReader::XgCallbackBase*
XmlGenericReader::xml_tbl_lookup(const QString& tag, xg_cb_type cb_type)
{
  for (const auto& tm : std::as_const(xg_tag_tbl)) {
    if (cb_type == tm.cb_type) {
      if (std::regex_match(tag.toStdString(), tm.tag_re)) {
        return tm.tag_cb.get();
      }
    }
  }
  return nullptr;
}

void
XmlGenericReader::xml_common_init(std::string_view fname,
                                  const char* encoding,
                                  const QStringList& ignorelist,
                                  const QStringList& skiplist)
{
  rd_fname = fname;
  if (encoding) {
    codec = QTextCodec::codecForName(encoding);
  }

  for (const auto& str : ignorelist) {
    xg_shortcut_taglist[str.toStdString()] = xg_shortcut::sc_ignore;
  }

  for (const auto& str : skiplist) {
    xg_shortcut_taglist[str.toStdString()] = xg_shortcut::sc_skip;
  }
}

XmlGenericReader::xg_shortcut
XmlGenericReader::xml_shortcut(QStringView name)
{
  auto it = xg_shortcut_taglist.find(name.toString().toStdString());
  if (it != xg_shortcut_taglist.end()) {
    return it->second;
  }
  return xg_shortcut::sc_none;
}

void
XmlGenericReader::xml_run_parser(gpsbabel::XmlStreamReader& reader)
{
  XgCallbackBase* cb;
  QString current_tag;

  while (!reader.atEnd()) {
    switch (reader.tokenType()) {
    case gpsbabel::XmlStreamReader::StartDocument:
      if (!reader.documentEncoding().isEmpty()) {
        codec = QTextCodec::codecForName(reader.documentEncoding().toUtf8());
      }
      if (codec == nullptr) {
        // According to http://www.opentag.com/xfaq_enc.htm#enc_default , we
        // should assume UTF-8 in absence of other information. Users can
        // EASILY override this with xml_init().
        codec = QTextCodec::codecForName("UTF-8");
      }
      break;

    case gpsbabel::XmlStreamReader::StartElement:
      switch (xml_shortcut(reader.name())) {
      case xg_shortcut::sc_skip:
        reader.skipCurrentElement();
        goto readnext;
      case xg_shortcut::sc_ignore:
        goto readnext;
      default:
        break;
      }

      current_tag.append(QLatin1Char('/'));
      current_tag.append(reader.qualifiedName());

      cb = xml_tbl_lookup(current_tag, xg_cb_type::cb_start);
      if (cb) {
        const auto& attrs = reader.attributes();
        (*cb)({}, attrs);
      }

      cb = xml_tbl_lookup(current_tag, xg_cb_type::cb_cdata);
      if (cb) {
        QString c = reader.readElementText(gpsbabel::XmlStreamReader::IncludeChildElements);
        const auto& attrs = reader.attributes();
        (*cb)(c.toStdString(), attrs);
        current_tag.chop(reader.qualifiedName().length() + 1);
      }
      break;

    case gpsbabel::XmlStreamReader::EndElement:
      if (xml_shortcut(reader.name()) == xg_shortcut::sc_skip) {
        goto readnext;
      }

      cb = xml_tbl_lookup(current_tag, xg_cb_type::cb_end);
      if (cb) {
        const auto& attrs = reader.attributes();
        (*cb)(reader.name().toStdString(), attrs);
      }
      current_tag.chop(reader.qualifiedName().length() + 1);
      break;

    case gpsbabel::XmlStreamReader::Characters:
      break;

    default:
      break;
    }

readnext:
    reader.readNext();
  }
}

void XmlGenericReader::xml_read()
{
  gpsbabel::File file(rd_fname);

  file.open(QIODevice::ReadOnly);

  gpsbabel::XmlStreamReader reader(&file);

  xml_run_parser(reader);
  if (reader.hasError())  {
    gbFatal("Read error: %s (%s, line %d, col %d)\n",
          gbLogCStr(reader.errorString()),
          gbLogCStr(file.fileName()),
          reader.lineNumber(),
          reader.columnNumber());
  }
}

// Chucks some bytes into the global QByteArray buffer and waits for
// xml_readstring() to parse.
void XmlGenericReader::xml_readprefixstring(const char* str)
{
  reader_data.append(str);
}

// Parses a bytestream as if it were a file. Looks for an <?xml encoding= to
// determine file encoding, falls back to UTF-8 if unspecified.
void XmlGenericReader::xml_readstring(const char* str)
{
  reader_data.append(str);

  gpsbabel::XmlStreamReader reader(reader_data);

  xml_run_parser(reader);
  if (reader.hasError())  {
    gbFatal("Read error: %s (%s, line %d, col %d)\n",
          gbLogCStr(reader.errorString()),
          "unknown",
          reader.lineNumber(),
          reader.columnNumber());
  }
}

// This is quite different from xml_readstring(). It doesn't have to interpret
// encoding because the source is already Qt's internal UTF-16.
void XmlGenericReader::xml_readunicode(const QString& str)
{
  gpsbabel::XmlStreamReader reader(str);

  xml_run_parser(reader);
}

/******************************************/

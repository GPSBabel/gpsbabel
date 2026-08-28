/*
    Copyright (C) 2024 Robert Lipe, robertlipe+source@gpsbabel.org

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
#include "option.h"
#include "parse.h"             // for parse_double, parse_integer

#include <QString>             // for QString

void OptionString::init(const QString& id)
{
  id_ = id.toStdString();
}

void OptionString::reset()
{
  value_.clear();
  is_null_ = true;
  qvalue_valid_ = false;
}

void OptionString::set(const QString& s)
{
  is_null_ = s.isNull();
  value_ = s.toStdString();
  qvalue_valid_ = false;
}

void OptionString::set(std::string_view s)
{
  is_null_ = false;
  value_ = s;
  qvalue_valid_ = false;
}

int OptionString::toInt() const
{
  return parse_integer(value_, id_);
}

int OptionString::toInt(bool* ok) const
{
  return parse_integer(value_, id_, ok);
}

int OptionString::toInt(bool* ok, QString* end, int base) const
{
  std::string end_str;
  int res = parse_integer(value_, id_, ok, end ? &end_str : nullptr, base);
  if (end) {
    *end = QString::fromStdString(end_str);
  }
  return res;
}

double OptionString::toDouble() const
{
  return parse_double(value_, id_);
}

double OptionString::toDouble(bool* ok) const
{
  return parse_double(value_, id_, ok);
}

double OptionString::toDouble(bool* ok, QString* end) const
{
  std::string end_str;
  double res = parse_double(value_, id_, ok, end ? &end_str : nullptr);
  if (end) {
    *end = QString::fromStdString(end_str);
  }
  return res;
}

void OptionInt::init(const QString& id)
{
  id_ = id.toStdString();
}

void OptionInt::reset()
{
  value_.clear();
  result_ = 0;
  end_.clear();
  is_null_ = true;
  qvalue_valid_ = false;
}

void OptionInt::set(const QString& s)
{
  is_null_ = s.isNull();
  value_ = s.toStdString();
  qvalue_valid_ = false;

  // Fatal on conversion error.
  std::string* endp = allow_trailing_data_ ? &end_ : nullptr;
  constexpr bool* dieonerror = nullptr;
  result_ = parse_integer(value_, id_, dieonerror, endp, base_);
}

void OptionInt::set(std::string_view s)
{
  is_null_ = false;
  value_ = s;
  qvalue_valid_ = false;

  std::string* endp = allow_trailing_data_ ? &end_ : nullptr;
  constexpr bool* dieonerror = nullptr;
  result_ = parse_integer(value_, id_, dieonerror, endp, base_);
}

bool OptionInt::isValid(const QString& s) const
{
  return isValid(std::string_view(s.toUtf8().constData(), s.toUtf8().size()));
}

bool OptionInt::isValid(std::string_view s) const
{
  bool ok;
  std::string end;
  std::string* endp = allow_trailing_data_ ? &end : nullptr;
  (void) parse_integer(s, id_, &ok, endp, base_);
  return ok;
}

int OptionInt::get_result(QString* end) const
{
  if (end != nullptr) {
    *end = QString::fromStdString(end_);
  }
  return result_;
}

int OptionInt::get_result(std::string* end) const
{
  if (end != nullptr) {
    *end = end_;
  }
  return result_;
}

bool OptionInt::trailing_data_allowed() const
{
  return allow_trailing_data_;
}

void OptionDouble::init(const QString& id)
{
  id_ = id.toStdString();
}

void OptionDouble::reset()
{
  value_.clear();
  result_ = 0.0;
  end_.clear();
  is_null_ = true;
  qvalue_valid_ = false;
}

void OptionDouble::set(const QString& s)
{
  is_null_ = s.isNull();
  value_ = s.toStdString();
  qvalue_valid_ = false;

  // Fatal on conversion error.
  std::string* endp = allow_trailing_data_ ? &end_ : nullptr;
  constexpr bool* dieonerror = nullptr;
  result_ = parse_double(value_, id_, dieonerror, endp);
}

void OptionDouble::set(std::string_view s)
{
  is_null_ = false;
  value_ = s;
  qvalue_valid_ = false;

  std::string* endp = allow_trailing_data_ ? &end_ : nullptr;
  constexpr bool* dieonerror = nullptr;
  result_ = parse_double(value_, id_, dieonerror, endp);
}

bool OptionDouble::isValid(const QString& s) const
{
  return isValid(std::string_view(s.toUtf8().constData(), s.toUtf8().size()));
}

bool OptionDouble::isValid(std::string_view s) const
{
  bool ok;
  std::string end;
  std::string* endp = allow_trailing_data_ ? &end : nullptr;
  (void) parse_double(s, id_, &ok, endp);
  return ok;
}

double OptionDouble::get_result(QString* end) const
{
  if (end != nullptr) {
    *end = QString::fromStdString(end_);
  }
  return result_;
}

double OptionDouble::get_result(std::string* end) const
{
  if (end != nullptr) {
    *end = end_;
  }
  return result_;
}

bool OptionDouble::trailing_data_allowed() const
{
  return allow_trailing_data_;
}

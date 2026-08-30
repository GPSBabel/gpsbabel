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
#ifndef OPTION_H_INCLUDED_
#define OPTION_H_INCLUDED_

#include <string>
#include <string_view>

#include <QString>     // for QString, operator!=

#include "src/core/gbtypes.h"

class Option /* Abstract Class */
{
public:
  /* Special Member Functions */
  Option() = default;
  virtual ~Option() = default;
  Option(const Option&) = delete;
  Option& operator=(const Option&) = delete;
  Option(Option&&) = delete;
  Option& operator=(Option&&) = delete;

  /* Member Functions */
  [[nodiscard]] virtual bool has_value() const = 0;
  [[nodiscard]] virtual bool isEmpty() const = 0;
  [[nodiscard]] virtual bool empty() const { return isEmpty(); }
  [[nodiscard]] virtual const QString& get() const = 0;
  [[nodiscard]] virtual std::string_view get_view() const = 0;
  virtual void init(std::string_view id) {}
  virtual void init(const QString& id) { init(std::string_view(id.toUtf8().constData(), id.toUtf8().size())); }
  virtual void reset() = 0;
  virtual void set(std::string_view s) = 0;
  virtual void set(const char* s) { set(std::string_view(s ? s : "")); }
  virtual void set(const QString& s) { set(std::string_view(s.toUtf8().constData(), s.toUtf8().size())); }
  [[nodiscard]] virtual bool isDefaulted() const = 0;
  virtual void setDefaulted(bool defaulted) = 0;
};

class OptionString : public Option
{
public:
  /* Special Member Functions */
  OptionString() = default;

  explicit(false) operator const QString& () const
  {
    return qvalue();
  }

  explicit(false) operator bool () const noexcept
  {
    return !is_null_;
  }

  [[nodiscard]] bool has_value() const override
  {
    return !is_null_;
  }

  [[nodiscard]] bool isEmpty() const override
  {
    return value_.empty();
  }

  [[nodiscard]] bool empty() const override
  {
    return value_.empty();
  }

  [[nodiscard]] size_t size() const noexcept
  {
    return value_.size();
  }

  [[nodiscard]] const char* c_str() const noexcept
  {
    return value_.c_str();
  }

  [[nodiscard]] const QString& get() const override
  {
    return qvalue();
  }

  [[nodiscard]] std::string_view get_view() const override
  {
    return value_;
  }

  [[nodiscard]] const gb::string& get_string() const noexcept
  {
    return value_;
  }

  void init(std::string_view id) override;
  void init(const QString& id) override { init(std::string_view(id.toUtf8().constData(), id.toUtf8().size())); }
  void reset() override;
  void set(std::string_view s) override;
  void set(const char* s) override { set(std::string_view(s ? s : "")); }
  void set(const QString& s) override;

  [[nodiscard]] bool isDefaulted() const override
  {
    return isDefaulted_;
  }

  void setDefaulted(bool defaulted) override
  {
    isDefaulted_ = defaulted;
  }

// We use overloads instead of default parameters to enable tool visibility into different usages.
  int toInt() const;
  int toInt(bool* ok) const;
  int toInt(bool* ok, QString* end, int base) const;
  double toDouble() const;
  double toDouble(bool* ok) const;
  double toDouble(bool* ok, QString* end) const;

private:
  const QString& qvalue() const
  {
    if (!qvalue_valid_) {
      qvalue_ = is_null_ ? QString() : QString::fromUtf8(value_.data(), value_.size());
      qvalue_valid_ = true;
    }
    return qvalue_;
  }

  gb::string value_;
  std::string id_;
  bool is_null_{true};
  bool isDefaulted_{true};
  mutable QString qvalue_;
  mutable bool qvalue_valid_{false};
};

class OptionInt : public Option
{
public:
  /* Special Member Functions */
  OptionInt() = default;
  explicit OptionInt(bool allow_trailing_data, int base) :
    allow_trailing_data_(allow_trailing_data),
    base_(base)
  {}

  explicit(false) operator const QString& () const
  {
    return qvalue();
  }

  explicit(false) operator int () const noexcept
  {
    return result_;
  }

  explicit(false) operator bool () const noexcept
  {
    return !is_null_;
  }

  [[nodiscard]] bool has_value() const override
  {
    return !is_null_;
  }

  [[nodiscard]] bool isEmpty() const override
  {
    return value_.empty();
  }

  [[nodiscard]] const QString& get() const override
  {
    return qvalue();
  }

  [[nodiscard]] std::string_view get_view() const override
  {
    return value_;
  }

  [[nodiscard]] bool isDefaulted() const override
  {
    return isDefaulted_;
  }

  void setDefaulted(bool defaulted) override
  {
    isDefaulted_ = defaulted;
  }

  void init(std::string_view id) override;
  void init(const QString& id) override { init(std::string_view(id.toUtf8().constData(), id.toUtf8().size())); }
  void reset() override;
  void set(std::string_view s) override;
  void set(const char* s) override { set(std::string_view(s ? s : "")); }
  void set(const QString& s) override;
  bool isValid(const QString& s) const;
  bool isValid(std::string_view s) const;
  bool isValid(const char* s) const { return isValid(std::string_view(s ? s : "")); }
  int get_result(QString* end = nullptr) const;
  int get_result(std::string* end) const;
  bool trailing_data_allowed() const;

private:
  const QString& qvalue() const
  {
    if (!qvalue_valid_) {
      qvalue_ = is_null_ ? QString() : QString::fromUtf8(value_.data(), value_.size());
      qvalue_valid_ = true;
    }
    return qvalue_;
  }

  gb::string value_;
  std::string id_;
  int result_{0};
  std::string end_;
  bool is_null_{true};
  bool allow_trailing_data_{false};
  int base_{10};
  bool isDefaulted_{true};
  mutable QString qvalue_;
  mutable bool qvalue_valid_{false};
};

class OptionDouble : public Option
{
public:
  /* Special Member Functions */
  OptionDouble() = default;
  explicit OptionDouble(bool allow_trailing_data) :
    allow_trailing_data_(allow_trailing_data)
  {}

  explicit(false) operator const QString& () const
  {
    return qvalue();
  }

  explicit(false) operator double () const noexcept
  {
    return result_;
  }

  explicit(false) operator bool () const noexcept
  {
    return !is_null_;
  }

  [[nodiscard]] bool has_value() const override
  {
    return !is_null_;
  }

  [[nodiscard]] bool isEmpty() const override
  {
    return value_.empty();
  }

  [[nodiscard]] const QString& get() const override
  {
    return qvalue();
  }

  [[nodiscard]] std::string_view get_view() const override
  {
    return value_;
  }

  [[nodiscard]] bool isDefaulted() const override
  {
    return isDefaulted_;
  }

  void setDefaulted(bool defaulted) override
  {
    isDefaulted_ = defaulted;
  }

  void init(std::string_view id) override;
  void init(const QString& id) override { init(std::string_view(id.toUtf8().constData(), id.toUtf8().size())); }
  void reset() override;
  void set(std::string_view s) override;
  void set(const char* s) override { set(std::string_view(s ? s : "")); }
  void set(const QString& s) override;
  bool isValid(const QString& s) const;
  bool isValid(std::string_view s) const;
  bool isValid(const char* s) const { return isValid(std::string_view(s ? s : "")); }
  double get_result(QString* end = nullptr) const;
  double get_result(std::string* end) const;
  bool trailing_data_allowed() const;

private:
  const QString& qvalue() const
  {
    if (!qvalue_valid_) {
      qvalue_ = is_null_ ? QString() : QString::fromUtf8(value_.data(), value_.size());
      qvalue_valid_ = true;
    }
    return qvalue_;
  }

  gb::string value_;
  std::string id_;
  double result_{0.0};
  std::string end_;
  bool is_null_{true};
  bool allow_trailing_data_{false};
  bool isDefaulted_{true};
  mutable QString qvalue_;
  mutable bool qvalue_valid_{false};
};

class OptionBool : public Option
{
public:
  /* Special Member Functions */
  OptionBool() = default;

  /* Traditionally un-supplied bool options without default are considered to be false. */
  explicit(false) operator bool() const noexcept
  {
    return (!is_null_ && (value_ != "0"));
  }

  /* Note that has_value can be used to distinguish an option that wasn't supplied
   * from one that was supplied and is considered false by Vecs::assign_option.
   */
  [[nodiscard]] bool has_value() const override
  {
    return !is_null_;
  }

  [[nodiscard]] bool isEmpty() const override
  {
    return value_.empty();
  }

  [[nodiscard]] const QString& get() const override
  {
    return qvalue();
  }

  [[nodiscard]] std::string_view get_view() const override
  {
    return value_;
  }

  void reset() override
  {
    value_.clear();
    is_null_ = true;
    qvalue_valid_ = false;
  }

  void set(std::string_view s) override
  {
    is_null_ = false;
    value_ = s;
    qvalue_valid_ = false;
  }
  void set(const char* s) override { set(std::string_view(s ? s : "")); }
  void set(const QString& s) override
  {
    is_null_ = s.isNull();
    value_ = s.toStdString();
    qvalue_valid_ = false;
  }

  [[nodiscard]] bool isDefaulted() const override
  {
    return isDefaulted_;
  }

  void setDefaulted(bool defaulted) override
  {
    isDefaulted_ = defaulted;
  }

private:
  const QString& qvalue() const
  {
    if (!qvalue_valid_) {
      qvalue_ = is_null_ ? QString() : QString::fromUtf8(value_.data(), value_.size());
      qvalue_valid_ = true;
    }
    return qvalue_;
  }

  gb::string value_;
  bool is_null_{true};
  bool isDefaulted_{true};
  mutable QString qvalue_;
  mutable bool qvalue_valid_{false};
};
#endif // OPTION_H_INCLUDED_

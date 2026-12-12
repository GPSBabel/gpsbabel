/*
    JSON wrapper around nlohmann::json for GPSBabel.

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

#ifndef SRC_CORE_JSON_SHIM_H_
#define SRC_CORE_JSON_SHIM_H_

#include <nlohmann/json.hpp>
#include <string>
#include <string_view>

#include "src/core/gbtypes.h"

namespace gb {

class JsonArray;
class JsonObject;
class JsonValue;

// Non-owning mutable reference proxy for nlohmann::json elements.
// Avoids UB static_cast<JsonValue&>(nlohmann::json&) downcasts.
class JsonValueRef {
public:
  explicit JsonValueRef(nlohmann::json& ref) : ref_(ref) {}

  JsonValueRef& operator=(const nlohmann::json& val) {
    ref_ = val;
    return *this;
  }

  JsonValueRef& operator=(nlohmann::json&& val) {
    ref_ = std::move(val);
    return *this;
  }

  template <typename T>
  requires (!std::is_base_of_v<nlohmann::json, std::decay_t<T>>)
  JsonValueRef& operator=(T&& val) {
    ref_ = std::forward<T>(val);
    return *this;
  }

  bool operator==(std::string_view rhs) const {
    return ref_.is_string() && ref_.get_ref<const std::string&>() == rhs;
  }

  bool operator==(const char* rhs) const {
    return rhs != nullptr && *this == std::string_view(rhs);
  }

  operator nlohmann::json&() noexcept { return ref_; }
  operator const nlohmann::json&() const noexcept { return ref_; }

  [[nodiscard]] bool is_null() const { return ref_.is_null(); }
  [[nodiscard]] bool is_boolean() const { return ref_.is_boolean(); }
  [[nodiscard]] bool is_number() const { return ref_.is_number(); }
  [[nodiscard]] bool is_string() const { return ref_.is_string(); }
  [[nodiscard]] bool is_array() const { return ref_.is_array(); }
  [[nodiscard]] bool is_object() const { return ref_.is_object(); }
  [[nodiscard]] bool empty() const { return ref_.empty(); }
  [[nodiscard]] size_t size() const { return ref_.size(); }

  [[nodiscard]] bool toBool(bool defaultValue = false) const {
    return ref_.is_boolean() ? ref_.get<bool>() : defaultValue;
  }
  [[nodiscard]] double toDouble(double defaultValue = 0.0) const {
    return ref_.is_number() ? ref_.get<double>() : defaultValue;
  }
  [[nodiscard]] int toInt(int defaultValue = 0) const {
    return ref_.is_number() ? ref_.get<int>() : defaultValue;
  }
  [[nodiscard]] gb::string toString(const gb::string& defaultValue = "") const {
    return ref_.is_string() ? gb::string(ref_.get<std::string>()) : defaultValue;
  }
  [[nodiscard]] JsonArray toArray() const;
  [[nodiscard]] JsonObject toObject() const;

  void append(const nlohmann::json& val) { ref_.push_back(val); }
  bool contains(std::string_view key) const { return ref_.find(key) != ref_.end(); }

  JsonValueRef operator[](const std::string& key) { return JsonValueRef(ref_[key]); }
  JsonValueRef operator[](const gb::string& key) { return JsonValueRef(ref_[static_cast<const std::string&>(key)]); }
  JsonValueRef operator[](std::string_view key) { return JsonValueRef(ref_[std::string(key)]); }
  JsonValueRef operator[](const char* key) { return JsonValueRef(ref_[key]); }
  JsonValueRef operator[](size_t index) { return JsonValueRef(ref_[index]); }

private:
  nlohmann::json& ref_;
};

class JsonValue : public nlohmann::json {
public:
  JsonValue() = default;
  JsonValue(const nlohmann::json& other) : nlohmann::json(other) {}
  JsonValue(nlohmann::json&& other) noexcept : nlohmann::json(std::move(other)) {}

  template <typename T>
  requires (!std::is_base_of_v<nlohmann::json, std::decay_t<T>>)
  JsonValue(T&& val) : nlohmann::json(std::forward<T>(val)) {}

  [[nodiscard]] bool toBool(bool defaultValue = false) const {
    if (is_boolean()) return get<bool>();
    return defaultValue;
  }

  [[nodiscard]] double toDouble(double defaultValue = 0.0) const {
    if (is_number()) return get<double>();
    return defaultValue;
  }

  [[nodiscard]] int toInt(int defaultValue = 0) const {
    if (is_number()) return get<int>();
    return defaultValue;
  }

  [[nodiscard]] gb::string toString(const gb::string& defaultValue = "") const {
    if (is_string()) return gb::string(get<std::string>());
    return defaultValue;
  }

  [[nodiscard]] JsonArray toArray() const;
  [[nodiscard]] JsonObject toObject() const;

  void append(const JsonValue& val) {
    push_back(val);
  }

  JsonValue value(std::string_view key, const JsonValue& defaultValue = JsonValue()) const {
    auto it = find(key);
    if (it != end()) {
      return JsonValue(*it);
    }
    return defaultValue;
  }

  using nlohmann::json::contains;
  bool contains(std::string_view key) const {
    return find(key) != end();
  }


  JsonValue operator[](const std::string& key) const {
    auto it = find(key);
    if (it != end()) return JsonValue(*it);
    return JsonValue();
  }

  JsonValueRef operator[](const std::string& key) {
    return JsonValueRef(nlohmann::json::operator[](key));
  }

  JsonValue operator[](const gb::string& key) const {
    auto it = find(key);
    if (it != end()) return JsonValue(*it);
    return JsonValue();
  }

  JsonValueRef operator[](const gb::string& key) {
    return JsonValueRef(nlohmann::json::operator[](static_cast<const std::string&>(key)));
  }

  JsonValue operator[](std::string_view key) const {
    auto it = find(key);
    if (it != end()) return JsonValue(*it);
    return JsonValue();
  }

  JsonValueRef operator[](std::string_view key) {
    return JsonValueRef(nlohmann::json::operator[](std::string(key)));
  }

  JsonValue operator[](const char* key) const {
    auto it = find(key);
    if (it != end()) return JsonValue(*it);
    return JsonValue();
  }

  JsonValueRef operator[](const char* key) {
    return JsonValueRef(nlohmann::json::operator[](key));
  }

  JsonValue operator[](size_t index) const {
    if (is_array() && index < size()) return JsonValue(nlohmann::json::operator[](index));
    return JsonValue();
  }

  JsonValueRef operator[](size_t index) {
    return JsonValueRef(nlohmann::json::operator[](index));
  }
};

class JsonArray : public JsonValue {
public:
  using JsonValue::JsonValue;
  JsonArray() : JsonValue(nlohmann::json::value_t::array) {}
  JsonArray(const nlohmann::json& other) : JsonValue(other) {}
  JsonArray(nlohmann::json&& other) noexcept : JsonValue(std::move(other)) {}

  template <typename BaseIter>
  class IteratorAdapter : public BaseIter {
  public:
    using BaseIter::BaseIter;
    IteratorAdapter(const BaseIter& it) : BaseIter(it) {}
    JsonValueRef operator*() const {
      return JsonValueRef(BaseIter::operator*());
    }
    bool operator==(const IteratorAdapter& other) const {
      return static_cast<const BaseIter&>(*this) == static_cast<const BaseIter&>(other);
    }
    bool operator!=(const IteratorAdapter& other) const {
      return static_cast<const BaseIter&>(*this) != static_cast<const BaseIter&>(other);
    }
  };

  template <typename BaseIter>
  class ConstIteratorAdapter : public BaseIter {
  public:
    using BaseIter::BaseIter;
    ConstIteratorAdapter(const BaseIter& it) : BaseIter(it) {}
    JsonValue operator*() const {
      return JsonValue(BaseIter::operator*());
    }
    bool operator==(const ConstIteratorAdapter& other) const {
      return static_cast<const BaseIter&>(*this) == static_cast<const BaseIter&>(other);
    }
    bool operator!=(const ConstIteratorAdapter& other) const {
      return static_cast<const BaseIter&>(*this) != static_cast<const BaseIter&>(other);
    }
  };

  auto begin() { return IteratorAdapter<nlohmann::json::iterator>(nlohmann::json::begin()); }
  auto end() { return IteratorAdapter<nlohmann::json::iterator>(nlohmann::json::end()); }
  auto begin() const { return ConstIteratorAdapter<nlohmann::json::const_iterator>(nlohmann::json::begin()); }
  auto end() const { return ConstIteratorAdapter<nlohmann::json::const_iterator>(nlohmann::json::end()); }
  auto cbegin() const { return ConstIteratorAdapter<nlohmann::json::const_iterator>(nlohmann::json::cbegin()); }
  auto cend() const { return ConstIteratorAdapter<nlohmann::json::const_iterator>(nlohmann::json::cend()); }

  JsonValue at(size_t index) const {
    return JsonValue(nlohmann::json::at(index));
  }
};

class JsonObject : public JsonValue {
public:
  using JsonValue::JsonValue;
  JsonObject() : JsonValue(nlohmann::json::value_t::object) {}
  JsonObject(const nlohmann::json& other) : JsonValue(other) {}
  JsonObject(nlohmann::json&& other) noexcept : JsonValue(std::move(other)) {}
};

inline JsonArray JsonValueRef::toArray() const {
  if (ref_.is_array()) return JsonArray(ref_);
  return JsonArray();
}

inline JsonObject JsonValueRef::toObject() const {
  if (ref_.is_object()) return JsonObject(ref_);
  return JsonObject();
}

inline JsonArray JsonValue::toArray() const {
  if (is_array()) return JsonArray(*this);
  return JsonArray();
}

inline JsonObject JsonValue::toObject() const {
  if (is_object()) return JsonObject(*this);
  return JsonObject();
}

// ADL / free function helpers to support calling .toArray(), .toObject(), etc. on nlohmann::json references
inline JsonArray toArray(const nlohmann::json& j) {
  if (j.is_array()) return JsonArray(j);
  return JsonArray();
}

inline JsonObject toObject(const nlohmann::json& j) {
  if (j.is_object()) return JsonObject(j);
  return JsonObject();
}

inline gb::string toString(const nlohmann::json& j, const gb::string& defaultValue = "") {
  if (j.is_string()) return gb::string(j.get<std::string>());
  return defaultValue;
}

inline double toDouble(const nlohmann::json& j, double defaultValue = 0.0) {
  if (j.is_number()) return j.get<double>();
  return defaultValue;
}

inline bool toBool(const nlohmann::json& j, bool defaultValue = false) {
  if (j.is_boolean()) return j.get<bool>();
  return defaultValue;
}

inline int toInt(const nlohmann::json& j, int defaultValue = 0) {
  if (j.is_number()) return j.get<int>();
  return defaultValue;
}

JsonObject parse_json(std::string_view data, std::string& error_msg);
std::string dump_json(const JsonObject& obj, bool compact);

} // namespace gb

#endif // SRC_CORE_JSON_SHIM_H_

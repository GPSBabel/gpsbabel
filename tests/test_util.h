/*
    A very small test harness for the unit tests.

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
    Foundation, Inc., 59 Temple Place, Suite 330, Boston, MA  02110-1301, USA.

 */

#ifndef TESTS_TEST_UTIL_H_
#define TESTS_TEST_UTIL_H_

#include <cstdio>
#include <ostream>
#include <sstream>
#include <string>

// A check that survives a release build.
//
// assert() is compiled out when NDEBUG is defined, and the CI builds
// Release, so a test written with assert() quietly tests nothing at all.
// These checks always run, always report, and do not stop at the first
// failure, so one run tells you everything that is broken.

namespace test {

inline int failure_count = 0;
inline int reported_count = 0;

// A sweep over thousands of dates can produce thousands of failures.
// Report enough of them to diagnose the problem and no more.
constexpr int kMaxReported = 50;

inline void report(const char* file, int line, const std::string& message) {
  ++failure_count;
  if (reported_count >= kMaxReported) {
    if (reported_count == kMaxReported) {
      std::fprintf(stderr, "(further failures not shown)\n");
      ++reported_count;
    }
    return;
  }
  ++reported_count;
  std::fprintf(stderr, "%s:%d: FAIL: %s\n", file, line, message.c_str());
}

// Best effort description of a value for a failure message.  Types that
// cannot be printed are still usable in a comparison, they just show up
// as something unhelpful.
//
// This deliberately does not use std::format: asking whether a type is
// formattable is not a SFINAE friendly question in libc++, and a type
// that is not formattable is a compile error rather than a skipped
// message.
template <typename T>
std::string describe(const T& value) {
  if constexpr (requires(std::ostream& os, const T& v) { os << v; }) {
    std::ostringstream os;
    os << value;
    return os.str();
  } else {
    return "<value>";
  }
}

inline int result() {
  if (failure_count != 0) {
    std::fprintf(stderr, "%d check(s) failed.\n", failure_count);
    return 1;
  }
  std::fprintf(stdout, "All checks passed.\n");
  return 0;
}

}  // namespace test

#define CHECK(cond)                                                  \
  do {                                                               \
    if (!(cond)) {                                                   \
      test::report(__FILE__, __LINE__, "expected " #cond);           \
    }                                                                \
  } while (false)

#define CHECK_EQ(actual, expected)                                   \
  do {                                                               \
    const auto& check_actual = (actual);                             \
    const auto& check_expected = (expected);                         \
    if (!(check_actual == check_expected)) {                         \
      test::report(__FILE__, __LINE__,                               \
                   std::format("{} != {}: got '{}', wanted '{}'",    \
                               #actual, #expected,                    \
                               test::describe(check_actual),          \
                               test::describe(check_expected)));      \
    }                                                                \
  } while (false)

#endif  // TESTS_TEST_UTIL_H_

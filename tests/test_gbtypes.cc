#include "../src/core/gbtypes.h"
#include <iostream>
#include <cassert>
#include <cmath>

int main() {
  // Test trimmed
  gb::string s1("  hello world  \t\n");
  assert(s1.trimmed() == "hello world");

  // Test toLower/toUpper
  gb::string s2("HeLlO");
  assert(s2.toLower() == "hello");
  assert(s2.toUpper() == "HELLO");

  // Test contains / replace
  assert(s2.contains('e'));
  assert(s2.contains("Ll"));
  assert(!s2.contains('z'));
  assert(s2.replace('L', 'X') == "HeXXO");

  // Test toInt
  bool ok;
  gb::string num1("1234");
  assert(num1.toInt(&ok) == 1234);
  assert(ok);

  gb::string bad("abc");
  bad.toInt(&ok);
  assert(!ok);

  // Test toDouble
  gb::string dnum("3.14159");
  double d = dnum.toDouble(&ok);
  assert(ok);
  assert(std::abs(d - 3.14159) < 1e-9);

  // Test split
  gb::string csv("a,b,,c");
  auto parts = csv.split(',');
  assert(parts.size() == 4);
  assert(parts[0] == "a");
  assert(parts[1] == "b");
  assert(parts[2] == "");
  assert(parts[3] == "c");

  auto partsNoEmpty = csv.split(',', false);
  assert(partsNoEmpty.size() == 3);
  assert(partsNoEmpty[0] == "a");
  assert(partsNoEmpty[1] == "b");
  assert(partsNoEmpty[2] == "c");

  // Test DateTime
  gb::DateTime default_dt;
  assert(!default_dt.isValid());

  gb::DateTime dt = gb::DateTime::fromSecsSinceEpoch(1600000000);
  assert(dt.isValid());
  assert(dt.toSecsSinceEpoch() == 1600000000);
  assert(dt.toMSecsSinceEpoch() == 1600000000000LL);

  // Test legacy time_t = 0 crutch
  gb::DateTime bad_dt = gb::DateTime::fromSecsSinceEpoch(0);
  assert(!bad_dt.isValid());

  // Test manipulation
  gb::DateTime added = dt.addSecs(10).addDays(1);
  assert(added.toSecsSinceEpoch() == 1600000000 + 10 + 86400);

  // Test fromString and toPrettyString
  gb::string iso_str = "2020-08-20 15:30:45";
  gb::DateTime parsed_dt = gb::DateTime::fromString(iso_str, "%Y-%m-%d %H:%M:%S");
  assert(parsed_dt.isValid());
  assert(parsed_dt.toPrettyString() == "2020-08-20T15:30:45Z");

  // Y2K sliding window test
  gb::string old_str = "69-01-01 12:00:00"; // Should become 2069
  gb::DateTime y2k_dt = gb::DateTime::fromString(old_str, "%y-%m-%d %H:%M:%S");
  assert(y2k_dt.isValid());
  assert(y2k_dt.toPrettyString() == "2069-01-01T12:00:00Z");

  gb::string older_str = "75-01-01 12:00:00"; // Should become 1975
  gb::DateTime y2k_dt2 = gb::DateTime::fromString(older_str, "%y-%m-%d %H:%M:%S");
  assert(y2k_dt2.isValid());
  assert(y2k_dt2.toPrettyString() == "1975-01-01T12:00:00Z");

  std::cout << "All gbtypes tests passed!\n";
  return 0;
}

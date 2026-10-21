/*
    Unit tests for gbtypes vocabulary types.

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
  assert(s2.replace('L', 'X') == "HeXlO");
  assert(s2.toUpper().replace('L', 'X') == "HEXXO");

  // Test case_ignore_equal
  assert(gb::case_ignore_equal("Waypoint", "WAYPOINT"));
  assert(gb::case_ignore_equal("Waypoint", "waypoint"));
  assert(!gb::case_ignore_equal("Waypoint", "Waypoints"));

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

  // Y2K sliding window test.  POSIX maps a two digit year as 69-99 -> 1969-1999
  // and 00-68 -> 2000-2068.  strptime() already applies that window; applying
  // it a second time used to turn 1969 into 2069.
  gb::string old_str = "69-01-01 12:00:00"; // 69 -> 1969
  gb::DateTime y2k_dt = gb::DateTime::fromString(old_str, "%y-%m-%d %H:%M:%S");
  assert(y2k_dt.isValid());
  assert(y2k_dt.toPrettyString() == "1969-01-01T12:00:00Z");

  gb::string older_str = "75-01-01 12:00:00"; // 75 -> 1975
  gb::DateTime y2k_dt2 = gb::DateTime::fromString(older_str, "%y-%m-%d %H:%M:%S");
  assert(y2k_dt2.isValid());
  assert(y2k_dt2.toPrettyString() == "1975-01-01T12:00:00Z");

  gb::string sliding_str = "68-01-01 12:00:00"; // 68 -> 2068
  gb::DateTime y2k_dt3 = gb::DateTime::fromString(sliding_str, "%y-%m-%d %H:%M:%S");
  assert(y2k_dt3.isValid());
  assert(y2k_dt3.toPrettyString() == "2068-01-01T12:00:00Z");

  // A four digit year must never be slid.
  gb::string four_digit_str = "1969-07-20 12:00:00";
  gb::DateTime four_digit_dt =
      gb::DateTime::fromString(four_digit_str, "%Y-%m-%d %H:%M:%S");
  assert(four_digit_dt.isValid());
  assert(four_digit_dt.toPrettyString() == "1969-07-20T12:00:00Z");

  // The same is true of gb::Date::fromString().
  gb::Date four_digit_date = gb::Date::fromString("1969-07-20", "%Y-%m-%d");
  assert(four_digit_date.isValid());
  assert(four_digit_date.year() == 1969);
  assert(four_digit_date.month() == 7);
  assert(four_digit_date.day() == 20);

  // Test Date
  gb::Date invalid_d;
  assert(!invalid_d.isValid());
  gb::Date d1(2024, 5, 30);
  assert(d1.isValid());
  assert(d1.year() == 2024);
  assert(d1.month() == 5);
  assert(d1.day() == 30);
  gb::Date d2(2024, 5, 31);
  assert(d1 < d2);
  assert(d1 == d1);
  assert(d1 != d2);

  // Test Time & addMSecs
  gb::Time invalid_t;
  assert(!invalid_t.isValid());
  assert(!invalid_t.addMSecs(100).isValid());

  gb::Time t1(8, 57, 21, 194);
  assert(t1.isValid());
  assert(t1.hour() == 8);
  assert(t1.minute() == 57);
  assert(t1.second() == 21);
  assert(t1.msec() == 194);

  // Normal addition within the same second/minute
  gb::Time t2 = t1.addMSecs(100);
  assert(t2.hour() == 8 && t2.minute() == 57 && t2.second() == 21 && t2.msec() == 294);

  // Overflow millisecond to next second
  gb::Time t3 = t1.addMSecs(900);
  assert(t3.hour() == 8 && t3.minute() == 57 && t3.second() == 22 && t3.msec() == 94);

  // Forward rollover across midnight (e.g. 23:59:59.500 + 1000ms -> 00:00:00.500)
  gb::Time t_midnight(23, 59, 59, 500);
  gb::Time t_nextday = t_midnight.addMSecs(1000);
  assert(t_nextday.hour() == 0 && t_nextday.minute() == 0 && t_nextday.second() == 0 && t_nextday.msec() == 500);

  // Backward rollover across midnight (e.g. 00:00:00.200 - 500ms -> 23:59:59.700)
  gb::Time t_early(0, 0, 0, 200);
  gb::Time t_prevday = t_early.addMSecs(-500);
  assert(t_prevday.hour() == 23 && t_prevday.minute() == 59 && t_prevday.second() == 59 && t_prevday.msec() == 700);

  // Comparisons for Time
  assert(t1 < t2);
  assert(t1 == t1);
  assert(t1 != t2);

  // Test DateTime comparisons
  assert(dt < added);
  assert(dt == dt);
  assert(dt != added);

  // Test Date::fromString
  gb::Date parsed_date = gb::Date::fromString("2024:05:30", "%Y:%m:%d");
  assert(parsed_date.isValid());
  assert(parsed_date.year() == 2024);
  assert(parsed_date.month() == 5);
  assert(parsed_date.day() == 30);

  gb::Date invalid_parsed_date = gb::Date::fromString("invalid", "%Y:%m:%d");
  assert(!invalid_parsed_date.isValid());

  // Test Date::addDays
  gb::Date leap_day(2024, 2, 28);
  assert(leap_day.addDays(1) == gb::Date(2024, 2, 29));
  assert(leap_day.addDays(2) == gb::Date(2024, 3, 1));
  assert(leap_day.addDays(-1) == gb::Date(2024, 2, 27));

  gb::Date year_end(2023, 12, 31);
  assert(year_end.addDays(1) == gb::Date(2024, 1, 1));
  assert(year_end.addDays(-365) == gb::Date(2022, 12, 31));

  // Test Time::fromString
  gb::Time parsed_time = gb::Time::fromString("14:30:45", "%H:%M:%S");
  assert(parsed_time.isValid());
  assert(parsed_time.hour() == 14);
  assert(parsed_time.minute() == 30);
  assert(parsed_time.second() == 45);

  // Test std::unordered_map with gb::string key
  std::unordered_map<gb::string, int> string_map;
  string_map["one"] = 1;
  string_map[gb::string("two")] = 2;
  assert(string_map.size() == 2);
  assert(string_map["one"] == 1);
  assert(string_map[gb::string("two")] == 2);
  assert(string_map.find("three") == string_map.end());

  // Test Julian Day conversion
  gb::Date test_jd_date(2024, 5, 30);
  int64_t jd = test_jd_date.toJulianDay();
  gb::Date roundtrip_jd_date = gb::Date::fromJulianDay(jd);
  assert(roundtrip_jd_date.isValid());
  assert(roundtrip_jd_date.year() == 2024);
  assert(roundtrip_jd_date.month() == 5);
  assert(roundtrip_jd_date.day() == 30);

  // Test Unix epoch (1970-01-01 -> JD 2440588)
  gb::Date epoch_date(1970, 1, 1);
  assert(epoch_date.toJulianDay() == 2440588);
  assert(gb::Date::fromJulianDay(2440588) == epoch_date);

  // Test DateTime::make_datetime
  gb::Date test_dt_date(2024, 6, 15);
  gb::Time test_dt_time(12, 30, 45, 500);

  // UTC
  gb::DateTime mdt_utc = gb::DateTime::make_datetime(test_dt_date, test_dt_time, false, false, 0);
  assert(mdt_utc.isValid());
  assert(mdt_utc.date().year() == 2024);
  assert(mdt_utc.date().month() == 6);
  assert(mdt_utc.date().day() == 15);
  assert(mdt_utc.time().hour() == 12);
  assert(mdt_utc.time().minute() == 30);
  assert(mdt_utc.time().second() == 45);
  assert(mdt_utc.time().msec() == 500);

  // Localtime with forced UTC offset (+1 hour = 3600 seconds)
  gb::DateTime mdt_offset = gb::DateTime::make_datetime(test_dt_date, test_dt_time, true, true, 3600);
  assert(mdt_offset.isValid());
  // 12:30:45 +01:00 corresponds to 11:30:45 UTC
  assert(mdt_offset.toSecsSinceEpoch() == mdt_utc.toSecsSinceEpoch() - 3600);

  // Test msecsTo and secsTo
  gb::DateTime dt_a = gb::DateTime::fromMSecsSinceEpoch(1000000);
  gb::DateTime dt_b = gb::DateTime::fromMSecsSinceEpoch(1005500);
  assert(dt_a.msecsTo(dt_b) == 5500);
  assert(dt_b.msecsTo(dt_a) == -5500);
  assert(dt_a.secsTo(dt_b) == 5);

  // Test fromISOString
  gb::DateTime iso_z = gb::DateTime::fromISOString("2024-05-30T14:20:30.500Z");
  assert(iso_z.isValid());
  assert(iso_z.date().year() == 2024 && iso_z.date().month() == 5 && iso_z.date().day() == 30);
  assert(iso_z.time().hour() == 14 && iso_z.time().minute() == 20 && iso_z.time().second() == 30 && iso_z.time().msec() == 500);

  // Test fromISOString negative offset and space separator
  gb::DateTime iso_neg = gb::DateTime::fromISOString("2024-05-30T09:20:30.500-05:00");
  assert(iso_neg.isValid());
  assert(iso_neg.toMSecsSinceEpoch() == iso_z.toMSecsSinceEpoch());

  gb::DateTime iso_space = gb::DateTime::fromISOString("2024-05-30 14:20:30.500Z");
  assert(iso_space.isValid());
  assert(iso_space.toMSecsSinceEpoch() == iso_z.toMSecsSinceEpoch());

  // Test YYYY and YYYY-MM (e.g. from KML xsddatetime)
  gb::DateTime iso_year = gb::DateTime::fromISOString("1997");
  assert(iso_year.isValid());
  assert(iso_year.date() == gb::Date(1997, 1, 1));
  assert(iso_year.time() == gb::Time(0, 0, 0));

  gb::DateTime iso_year_month = gb::DateTime::fromISOString("1997-07");
  assert(iso_year_month.isValid());
  assert(iso_year_month.date() == gb::Date(1997, 7, 1));
  assert(iso_year_month.time() == gb::Time(0, 0, 0));

  // Test DateTime toString formatting with milliseconds (.zzz and %f)
  gb::string fmt_zzz = iso_z.toString("%Y-%m-%dT%H:%M:%S.zzzZ");
  assert(fmt_zzz == "2024-05-30T14:20:30.500Z");
  gb::string fmt_f = iso_z.toString("%Y-%m-%dT%H:%M:%S.%fZ");
  assert(fmt_f == "2024-05-30T14:20:30.500Z");

  // Test DateTime toPrettyString with and without milliseconds
  assert(iso_z.toPrettyString() == "2024-05-30T14:20:30.500Z");
  gb::DateTime whole_sec = gb::DateTime::fromMSecsSinceEpoch(1600000000000LL);
  assert(whole_sec.toPrettyString() == "2020-09-13T12:26:40Z");

  // Pre-1970 negative epoch handling
  gb::DateTime pre_epoch = gb::DateTime::fromSecsSinceEpoch(-86400); // 1969-12-31 00:00:00 UTC
  assert(pre_epoch.isValid());
  assert(pre_epoch.date().year() == 1969);
  assert(pre_epoch.date().month() == 12);
  assert(pre_epoch.date().day() == 31);
  assert(pre_epoch.time().hour() == 0 && pre_epoch.time().minute() == 0 && pre_epoch.time().second() == 0);
  assert(pre_epoch.toSecsSinceEpoch() == -86400);

  // Test negative millisecond time parts
  gb::DateTime neg_ms = gb::DateTime::fromMSecsSinceEpoch(-1500); // 1969-12-31 23:59:58.500 UTC
  auto [neg_s, neg_m] = neg_ms.get_time_parts();
  assert(neg_s == -2);
  assert(neg_m == 500);

  // Leap year boundary: Feb 29 leap year vs non-leap century (2000 was leap, 1900 was not)
  gb::Date leap_2000(2000, 2, 28);
  assert(leap_2000.addDays(1) == gb::Date(2000, 2, 29));
  assert(leap_2000.addDays(2) == gb::Date(2000, 3, 1));
  gb::Date non_leap_1900(1900, 2, 28);
  assert(non_leap_1900.addDays(1) == gb::Date(1900, 3, 1));

  // Test exact tie-breaking round-half-away-from-zero in number('f', p)
  // In standard IEEE-754, std::format rounds half-to-even (2.5 -> 2).
  // With round-half-away-from-zero tie breaking:
  assert(gb::string::number(1.5, 'f', 0) == "2");
  assert(gb::string::number(2.5, 'f', 0) == "3");
  assert(gb::string::number(-2.5, 'f', 0) == "-3");
  assert(gb::string::number(0.125, 'f', 2) == "0.13");   // 0.125 * 10^2 = 12.5 -> 13
  assert(gb::string::number(0.0625, 'f', 3) == "0.063"); // 0.0625 * 10^3 = 62.5 -> 63

  // Test gb::string string manipulation utilities
  gb::string pad_str("   foo   bar   \r\n\t  ");
  assert(pad_str.simplified() == "foo bar");

  gb::string slice("The quick brown fox");
  assert(slice.startsWith("The"));
  assert(!slice.startsWith("the"));
  assert(slice.endsWith("fox"));
  assert(slice.left(3) == "The");
  assert(slice.right(3) == "fox");
  assert(slice.mid(4, 5) == "quick");
  assert(slice.indexOf("quick") == 4);
  assert(slice.indexOf("nonexistent") == -1);

  gb::string chop_test("HelloWorld");
  chop_test.chop(5);
  assert(chop_test == "Hello");

  // Test join
  std::vector<gb::string> join_vec{"apple", "banana", "cherry"};
  assert(gb::string::join(join_vec, ", ") == "apple, banana, cherry");

  // Test Latin1 conversion roundtrip
  gb::string utf8_in("München Übergrößen");
  std::string latin1_out = utf8_in.toLatin1('?');
  gb::string back_utf8 = gb::string::fromLatin1(latin1_out);
  assert(back_utf8 == utf8_in);

  // Test UTF-16 conversion (BE and LE)
  // "Hi" in UTF-16: 'H' = 0x0048, 'i' = 0x0069
  const uint8_t u16_be[] = {0x00, 0x48, 0x00, 0x69};
  assert(gb::string::fromUtf16(u16_be, sizeof(u16_be), true) == "Hi");
  const uint8_t u16_le[] = {0x48, 0x00, 0x69, 0x00};
  assert(gb::string::fromUtf16(u16_le, sizeof(u16_le), false) == "Hi");

  // Date::toString() must supply tm_wday and tm_yday: %A, %a, %j, %u, %w,
  // %U, %W, %G and %V all depend on them.
  gb::Date jan15(2024, 1, 15);  // a Monday
  assert(jan15.toString("%Y-%m-%d") == "2024-01-15");
  assert(jan15.toString("%A") == "Monday");
  assert(jan15.toString("%a") == "Mon");
  assert(jan15.toString("%j") == "015");
  assert(jan15.toString("%u") == "1");
  assert(jan15.toString("%w") == "1");

  // A format that does not fit in the old fixed 64 byte buffer must neither
  // overflow it nor be truncated.
  const std::string long_fmt = "%Y-%m-%dT%H:%M:%S" + std::string(200, 'X');
  gb::string long_out = jan15.toString(long_fmt);
  assert(long_out.size() > 64);
  assert(long_out.startsWith("2024-01-15T00:00:00"));
  assert(long_out.endsWith(std::string(200, 'X')));

  // number() honours the format character.
  assert(gb::string::number(1.23456789, 'e', 3) == "1.235e+00");
  assert(gb::string::number(1.23456789, 'g', 3) == "1.23");

  // asprintf() must refuse a format that writes through a pointer, and one
  // that consumes more arguments than it was given.
  std::string why;
  assert(!gb::string::printf_format_is_safe("%n", 1, &why));
  assert(!gb::string::printf_format_is_safe("%s %s", 1, &why));
  assert(gb::string::printf_format_is_safe("%s %d", 2, &why));
  assert(gb::string::printf_format_is_safe("no conversions", 0, &why));
  assert(gb::string::asprintf("%s %s", "only one").empty());
  // A well formed format still works.
  assert(gb::string::asprintf("%s %d", "value", 42) == "value 42");
  assert(gb::string::asprintf("no conversions") == "no conversions");

  std::cout << "All gbtypes tests passed!\n";
  return 0;
}

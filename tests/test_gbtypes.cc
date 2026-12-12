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
#include "test_util.h"

#include <clocale>
#include <cmath>
#include <iostream>
#include <unordered_map>
#include <vector>

int main() {
  // The names strftime(3) produces depend on the locale.  Force the C
  // locale so the test does not depend on the language of the machine
  // running it.
  std::setlocale(LC_ALL, "C");

  // Test trimmed
  gb::string s1("  hello world  \t\n");
  CHECK(s1.trimmed() == "hello world");

  // Test toLower/toUpper
  gb::string s2("HeLlO");
  CHECK(s2.toLower() == "hello");
  CHECK(s2.toUpper() == "HELLO");

  // Case folding is ASCII only, and that is a choice rather than an
  // oversight (see the T3.5 entry in BALANCE_SHEET.md).  A byte that
  // is not an ASCII letter is left alone, including the bytes of a
  // UTF-8 sequence for a letter that has no ASCII spelling.
  gb::string s3("München");
  CHECK(s3.toUpper() == "MüNCHEN");
  CHECK(s3.toLower() == "münchen");

  // Test contains / replace
  CHECK(s2.contains('e'));
  CHECK(s2.contains("Ll"));
  CHECK(!s2.contains('z'));
  CHECK(s2.replace('L', 'X') == "HeXlO");
  CHECK(s2.toUpper().replace('L', 'X') == "HEXXO");

  // Test case_ignore_equal
  CHECK(gb::case_ignore_equal("Waypoint", "WAYPOINT"));
  CHECK(gb::case_ignore_equal("Waypoint", "waypoint"));
  CHECK(!gb::case_ignore_equal("Waypoint", "Waypoints"));

  // Test toInt
  bool ok;
  gb::string num1("1234");
  CHECK(num1.toInt(&ok) == 1234);
  CHECK(ok);

  gb::string bad("abc");
  bad.toInt(&ok);
  CHECK(!ok);

  // Test toDouble
  gb::string dnum("3.14159");
  double d = dnum.toDouble(&ok);
  CHECK(ok);
  CHECK(std::abs(d - 3.14159) < 1e-9);

  // Test split
  gb::string csv("a,b,,c");
  auto parts = csv.split(',');
  CHECK(parts.size() == 4);
  CHECK(parts[0] == "a");
  CHECK(parts[1] == "b");
  CHECK(parts[2] == "");
  CHECK(parts[3] == "c");

  auto partsNoEmpty = csv.split(',', false);
  CHECK(partsNoEmpty.size() == 3);
  CHECK(partsNoEmpty[0] == "a");
  CHECK(partsNoEmpty[1] == "b");
  CHECK(partsNoEmpty[2] == "c");

  // Test DateTime
  gb::DateTime default_dt;
  CHECK(!default_dt.isValid());

  gb::DateTime dt = gb::DateTime::fromSecsSinceEpoch(1600000000);
  CHECK(dt.isValid());
  CHECK(dt.toSecsSinceEpoch() == 1600000000);
  CHECK(dt.toMSecsSinceEpoch() == 1600000000000LL);

  // Test legacy time_t = 0 crutch
  gb::DateTime bad_dt = gb::DateTime::fromSecsSinceEpoch(0);
  CHECK(!bad_dt.isValid());

  // Test manipulation
  gb::DateTime added = dt.addSecs(10).addDays(1);
  CHECK(added.toSecsSinceEpoch() == 1600000000 + 10 + 86400);

  // Test fromString and toPrettyString
  gb::string iso_str = "2020-08-20 15:30:45";
  gb::DateTime parsed_dt = gb::DateTime::fromString(iso_str, "%Y-%m-%d %H:%M:%S");
  CHECK(parsed_dt.isValid());
  CHECK(parsed_dt.toPrettyString() == "2020-08-20T15:30:45Z");

  // Y2K sliding window test.  POSIX maps a two digit year as 69-99 -> 1969-1999
  // and 00-68 -> 2000-2068.  strptime() already applies that window; applying
  // it a second time used to turn 1969 into 2069.
  gb::string old_str = "69-01-01 12:00:00"; // 69 -> 1969
  gb::DateTime y2k_dt = gb::DateTime::fromString(old_str, "%y-%m-%d %H:%M:%S");
  CHECK(y2k_dt.isValid());
  CHECK(y2k_dt.toPrettyString() == "1969-01-01T12:00:00Z");

  gb::string older_str = "75-01-01 12:00:00"; // 75 -> 1975
  gb::DateTime y2k_dt2 = gb::DateTime::fromString(older_str, "%y-%m-%d %H:%M:%S");
  CHECK(y2k_dt2.isValid());
  CHECK(y2k_dt2.toPrettyString() == "1975-01-01T12:00:00Z");

  gb::string sliding_str = "68-01-01 12:00:00"; // 68 -> 2068
  gb::DateTime y2k_dt3 = gb::DateTime::fromString(sliding_str, "%y-%m-%d %H:%M:%S");
  CHECK(y2k_dt3.isValid());
  CHECK(y2k_dt3.toPrettyString() == "2068-01-01T12:00:00Z");

  // A four digit year must never be slid.
  gb::string four_digit_str = "1969-07-20 12:00:00";
  gb::DateTime four_digit_dt =
      gb::DateTime::fromString(four_digit_str, "%Y-%m-%d %H:%M:%S");
  CHECK(four_digit_dt.isValid());
  CHECK(four_digit_dt.toPrettyString() == "1969-07-20T12:00:00Z");

  // The same is true of gb::Date::fromString().
  gb::Date four_digit_date = gb::Date::fromString("1969-07-20", "%Y-%m-%d");
  CHECK(four_digit_date.isValid());
  CHECK(four_digit_date.year() == 1969);
  CHECK(four_digit_date.month() == 7);
  CHECK(four_digit_date.day() == 20);

  // Test Date
  gb::Date invalid_d;
  CHECK(!invalid_d.isValid());
  gb::Date d1(2024, 5, 30);
  CHECK(d1.isValid());
  CHECK(d1.year() == 2024);
  CHECK(d1.month() == 5);
  CHECK(d1.day() == 30);
  gb::Date d2(2024, 5, 31);
  CHECK(d1 < d2);
  CHECK(d1 == d1);
  CHECK(d1 != d2);

  // Test Time & addMSecs
  gb::Time invalid_t;
  CHECK(!invalid_t.isValid());
  CHECK(!invalid_t.addMSecs(100).isValid());

  gb::Time t1(8, 57, 21, 194);
  CHECK(t1.isValid());
  CHECK(t1.hour() == 8);
  CHECK(t1.minute() == 57);
  CHECK(t1.second() == 21);
  CHECK(t1.msec() == 194);

  // Normal addition within the same second/minute
  gb::Time t2 = t1.addMSecs(100);
  CHECK(t2.hour() == 8 && t2.minute() == 57 && t2.second() == 21 && t2.msec() == 294);

  // Overflow millisecond to next second
  gb::Time t3 = t1.addMSecs(900);
  CHECK(t3.hour() == 8 && t3.minute() == 57 && t3.second() == 22 && t3.msec() == 94);

  // Forward rollover across midnight (e.g. 23:59:59.500 + 1000ms -> 00:00:00.500)
  gb::Time t_midnight(23, 59, 59, 500);
  gb::Time t_nextday = t_midnight.addMSecs(1000);
  CHECK(t_nextday.hour() == 0 && t_nextday.minute() == 0 && t_nextday.second() == 0 && t_nextday.msec() == 500);

  // Backward rollover across midnight (e.g. 00:00:00.200 - 500ms -> 23:59:59.700)
  gb::Time t_early(0, 0, 0, 200);
  gb::Time t_prevday = t_early.addMSecs(-500);
  CHECK(t_prevday.hour() == 23 && t_prevday.minute() == 59 && t_prevday.second() == 59 && t_prevday.msec() == 700);

  // Comparisons for Time
  CHECK(t1 < t2);
  CHECK(t1 == t1);
  CHECK(t1 != t2);

  // Test DateTime comparisons
  CHECK(dt < added);
  CHECK(dt == dt);
  CHECK(dt != added);

  // Test Date::fromString
  gb::Date parsed_date = gb::Date::fromString("2024:05:30", "%Y:%m:%d");
  CHECK(parsed_date.isValid());
  CHECK(parsed_date.year() == 2024);
  CHECK(parsed_date.month() == 5);
  CHECK(parsed_date.day() == 30);

  gb::Date invalid_parsed_date = gb::Date::fromString("invalid", "%Y:%m:%d");
  CHECK(!invalid_parsed_date.isValid());

  // Test Date::addDays
  gb::Date leap_day(2024, 2, 28);
  CHECK(leap_day.addDays(1) == gb::Date(2024, 2, 29));
  CHECK(leap_day.addDays(2) == gb::Date(2024, 3, 1));
  CHECK(leap_day.addDays(-1) == gb::Date(2024, 2, 27));

  gb::Date year_end(2023, 12, 31);
  CHECK(year_end.addDays(1) == gb::Date(2024, 1, 1));
  CHECK(year_end.addDays(-365) == gb::Date(2022, 12, 31));

  // Test Time::fromString
  gb::Time parsed_time = gb::Time::fromString("14:30:45", "%H:%M:%S");
  CHECK(parsed_time.isValid());
  CHECK(parsed_time.hour() == 14);
  CHECK(parsed_time.minute() == 30);
  CHECK(parsed_time.second() == 45);

  // Test std::unordered_map with gb::string key
  std::unordered_map<gb::string, int> string_map;
  string_map["one"] = 1;
  string_map[gb::string("two")] = 2;
  CHECK(string_map.size() == 2);
  CHECK(string_map["one"] == 1);
  CHECK(string_map[gb::string("two")] == 2);
  CHECK(string_map.find("three") == string_map.end());

  // Test Julian Day conversion
  gb::Date test_jd_date(2024, 5, 30);
  int64_t jd = test_jd_date.toJulianDay();
  gb::Date roundtrip_jd_date = gb::Date::fromJulianDay(jd);
  CHECK(roundtrip_jd_date.isValid());
  CHECK(roundtrip_jd_date.year() == 2024);
  CHECK(roundtrip_jd_date.month() == 5);
  CHECK(roundtrip_jd_date.day() == 30);

  // Test Unix epoch (1970-01-01 -> JD 2440588)
  gb::Date epoch_date(1970, 1, 1);
  CHECK(epoch_date.toJulianDay() == 2440588);
  CHECK(gb::Date::fromJulianDay(2440588) == epoch_date);

  // Test DateTime::make_datetime
  gb::Date test_dt_date(2024, 6, 15);
  gb::Time test_dt_time(12, 30, 45, 500);

  // UTC
  gb::DateTime mdt_utc = gb::DateTime::make_datetime(test_dt_date, test_dt_time, false, false, 0);
  CHECK(mdt_utc.isValid());
  CHECK(mdt_utc.date().year() == 2024);
  CHECK(mdt_utc.date().month() == 6);
  CHECK(mdt_utc.date().day() == 15);
  CHECK(mdt_utc.time().hour() == 12);
  CHECK(mdt_utc.time().minute() == 30);
  CHECK(mdt_utc.time().second() == 45);
  CHECK(mdt_utc.time().msec() == 500);

  // Localtime with forced UTC offset (+1 hour = 3600 seconds)
  gb::DateTime mdt_offset = gb::DateTime::make_datetime(test_dt_date, test_dt_time, true, true, 3600);
  CHECK(mdt_offset.isValid());
  // 12:30:45 +01:00 corresponds to 11:30:45 UTC
  CHECK(mdt_offset.toSecsSinceEpoch() == mdt_utc.toSecsSinceEpoch() - 3600);

  // Test msecsTo and secsTo
  gb::DateTime dt_a = gb::DateTime::fromMSecsSinceEpoch(1000000);
  gb::DateTime dt_b = gb::DateTime::fromMSecsSinceEpoch(1005500);
  CHECK(dt_a.msecsTo(dt_b) == 5500);
  CHECK(dt_b.msecsTo(dt_a) == -5500);
  CHECK(dt_a.secsTo(dt_b) == 5);

  // Test fromISOString
  gb::DateTime iso_z = gb::DateTime::fromISOString("2024-05-30T14:20:30.500Z");
  CHECK(iso_z.isValid());
  CHECK(iso_z.date().year() == 2024 && iso_z.date().month() == 5 && iso_z.date().day() == 30);
  CHECK(iso_z.time().hour() == 14 && iso_z.time().minute() == 20 && iso_z.time().second() == 30 && iso_z.time().msec() == 500);

  // Test fromISOString negative offset and space separator
  gb::DateTime iso_neg = gb::DateTime::fromISOString("2024-05-30T09:20:30.500-05:00");
  CHECK(iso_neg.isValid());
  CHECK(iso_neg.toMSecsSinceEpoch() == iso_z.toMSecsSinceEpoch());

  gb::DateTime iso_space = gb::DateTime::fromISOString("2024-05-30 14:20:30.500Z");
  CHECK(iso_space.isValid());
  CHECK(iso_space.toMSecsSinceEpoch() == iso_z.toMSecsSinceEpoch());

  // Test YYYY and YYYY-MM (e.g. from KML xsddatetime)
  gb::DateTime iso_year = gb::DateTime::fromISOString("1997");
  CHECK(iso_year.isValid());
  CHECK(iso_year.date() == gb::Date(1997, 1, 1));
  CHECK(iso_year.time() == gb::Time(0, 0, 0));

  gb::DateTime iso_year_month = gb::DateTime::fromISOString("1997-07");
  CHECK(iso_year_month.isValid());
  CHECK(iso_year_month.date() == gb::Date(1997, 7, 1));
  CHECK(iso_year_month.time() == gb::Time(0, 0, 0));

  // Test DateTime toString formatting with milliseconds (.zzz and %f)
  gb::string fmt_zzz = iso_z.toString("%Y-%m-%dT%H:%M:%S.zzzZ");
  CHECK(fmt_zzz == "2024-05-30T14:20:30.500Z");
  gb::string fmt_f = iso_z.toString("%Y-%m-%dT%H:%M:%S.%fZ");
  CHECK(fmt_f == "2024-05-30T14:20:30.500Z");

  // Test DateTime toPrettyString with and without milliseconds
  CHECK(iso_z.toPrettyString() == "2024-05-30T14:20:30.500Z");
  gb::DateTime whole_sec = gb::DateTime::fromMSecsSinceEpoch(1600000000000LL);
  CHECK(whole_sec.toPrettyString() == "2020-09-13T12:26:40Z");

  // Pre-1970 negative epoch handling
  gb::DateTime pre_epoch = gb::DateTime::fromSecsSinceEpoch(-86400); // 1969-12-31 00:00:00 UTC
  CHECK(pre_epoch.isValid());
  CHECK(pre_epoch.date().year() == 1969);
  CHECK(pre_epoch.date().month() == 12);
  CHECK(pre_epoch.date().day() == 31);
  CHECK(pre_epoch.time().hour() == 0 && pre_epoch.time().minute() == 0 && pre_epoch.time().second() == 0);
  CHECK(pre_epoch.toSecsSinceEpoch() == -86400);

  // Test negative millisecond time parts
  gb::DateTime neg_ms = gb::DateTime::fromMSecsSinceEpoch(-1500); // 1969-12-31 23:59:58.500 UTC
  auto [neg_s, neg_m] = neg_ms.get_time_parts();
  CHECK(neg_s == -2);
  CHECK(neg_m == 500);

  // Leap year boundary: Feb 29 leap year vs non-leap century (2000 was leap, 1900 was not)
  gb::Date leap_2000(2000, 2, 28);
  CHECK(leap_2000.addDays(1) == gb::Date(2000, 2, 29));
  CHECK(leap_2000.addDays(2) == gb::Date(2000, 3, 1));
  gb::Date non_leap_1900(1900, 2, 28);
  CHECK(non_leap_1900.addDays(1) == gb::Date(1900, 3, 1));

  // Test exact tie-breaking round-half-away-from-zero in number('f', p)
  // In standard IEEE-754, std::format rounds half-to-even (2.5 -> 2).
  // With round-half-away-from-zero tie breaking:
  CHECK(gb::string::number(1.5, 'f', 0) == "2");
  CHECK(gb::string::number(2.5, 'f', 0) == "3");
  CHECK(gb::string::number(-2.5, 'f', 0) == "-3");
  CHECK(gb::string::number(0.125, 'f', 2) == "0.13");   // 0.125 * 10^2 = 12.5 -> 13
  CHECK(gb::string::number(0.0625, 'f', 3) == "0.063"); // 0.0625 * 10^3 = 62.5 -> 63

  // Test gb::string string manipulation utilities
  gb::string pad_str("   foo   bar   \r\n\t  ");
  CHECK(pad_str.simplified() == "foo bar");

  gb::string slice("The quick brown fox");
  CHECK(slice.starts_with("The"));
  CHECK(!slice.starts_with("the"));
  CHECK(slice.ends_with("fox"));
  CHECK(slice.left(3) == "The");
  CHECK(slice.right(3) == "fox");
  CHECK(slice.mid(4, 5) == "quick");
  CHECK(slice.find("quick") == 4);
  CHECK(slice.find("nonexistent") == gb::string::npos);

  CHECK(gb::case_ignore_find(slice, "BROWN") == 10);
  CHECK(gb::case_ignore_find(slice, "brown") == 10);
  CHECK(gb::case_ignore_find(slice, "cat") == gb::string::npos);
  CHECK(gb::case_ignore_find(slice, "") == 0);
  CHECK(gb::case_ignore_find("", "") == 0);
  CHECK(gb::case_ignore_find("", "x") == gb::string::npos);

  gb::string chop_test("HelloWorld");
  chop_test.chop(5);
  CHECK(chop_test == "Hello");

  // Test join
  std::vector<gb::string> join_vec{"apple", "banana", "cherry"};
  CHECK(gb::string::join(join_vec, ", ") == "apple, banana, cherry");

  // Test Latin1 conversion roundtrip
  gb::string utf8_in("München Übergrößen");
  std::string latin1_out = utf8_in.toLatin1('?');
  gb::string back_utf8 = gb::string::fromLatin1(latin1_out);
  CHECK(back_utf8 == utf8_in);

  // Test UTF-16 conversion (BE and LE)
  // "Hi" in UTF-16: 'H' = 0x0048, 'i' = 0x0069
  const uint8_t u16_be[] = {0x00, 0x48, 0x00, 0x69};
  CHECK(gb::string::fromUtf16(u16_be, sizeof(u16_be), true) == "Hi");
  const uint8_t u16_le[] = {0x48, 0x00, 0x69, 0x00};
  CHECK(gb::string::fromUtf16(u16_le, sizeof(u16_le), false) == "Hi");

  // Date::toString() must supply tm_wday and tm_yday: %A, %a, %j, %u, %w,
  // %U, %W, %G and %V all depend on them.
  gb::Date jan15(2024, 1, 15);  // a Monday
  CHECK(jan15.toString("%Y-%m-%d") == "2024-01-15");
  CHECK(jan15.toString("%A") == "Monday");
  CHECK(jan15.toString("%a") == "Mon");
  CHECK(jan15.toString("%j") == "015");
  CHECK(jan15.toString("%u") == "1");
  CHECK(jan15.toString("%w") == "1");

  // A format that does not fit in the old fixed 64 byte buffer must neither
  // overflow it nor be truncated.
  const std::string long_fmt = "%Y-%m-%dT%H:%M:%S" + std::string(200, 'X');
  gb::string long_out = jan15.toString(long_fmt);
  CHECK(long_out.size() > 64);
  CHECK(long_out.starts_with("2024-01-15T00:00:00"));
  CHECK(long_out.ends_with(std::string(200, 'X')));

  // number() honours the format character.
  CHECK(gb::string::number(1.23456789, 'e', 3) == "1.235e+00");
  CHECK(gb::string::number(1.23456789, 'g', 3) == "1.23");

  // asprintf() must refuse a format that writes through a pointer, and one
  // that consumes more arguments than it was given.
  std::string why;
  CHECK(!gb::string::printf_format_is_safe("%n", 1, &why));
  CHECK(!gb::string::printf_format_is_safe("%s %s", 1, &why));
  CHECK(gb::string::printf_format_is_safe("%s %d", 2, &why));
  CHECK(gb::string::printf_format_is_safe("no conversions", 0, &why));
  CHECK(gb::string::asprintf("%s %s", "only one").empty());
  // A well formed format still works.
  CHECK(gb::string::asprintf("%s %d", "value", 42) == "value 42");
  CHECK(gb::string::asprintf("no conversions") == "no conversions");

  // A conversion that cannot mean anything here is refused, whether it is
  // a pointer, the glibc errno extension, or a strftime conversion used
  // in a printf format string.  See the T3.9 entry in BALANCE_SHEET.md.
  CHECK(!gb::string::printf_format_is_safe("%p", 1, &why));
  CHECK(!gb::string::printf_format_is_safe("%m", 1, &why));
  CHECK(!gb::string::printf_format_is_safe("%H:%M:%S", 3, &why));
  CHECK(gb::string::scan_printf_format("%p").bad_conversion == 'p');
  CHECK(gb::string::scan_printf_format("%H:%M:%S").bad_conversion == 'H');

  // An escaped percent sign is a literal percent sign, not a conversion.
  CHECK(gb::string::printf_format_is_safe("100%%", 0, &why));
  CHECK(gb::string::scan_printf_format("100%%").conversions == 0);
  CHECK(gb::string::asprintf("100%%") == "100%");
  // The C standard says the whole conversion specification must be "%%",
  // so a percent sign with anything in front of it is a mistake.
  CHECK(!gb::string::printf_format_is_safe("%5%", 0, &why));

  // A conversion behind a width is still a conversion.
  CHECK(!gb::string::printf_format_is_safe("%10n", 1, &why));
  CHECK(gb::string::scan_printf_format("%10n").writes_through_pointer);
  // A '*' takes a width or a precision from the argument list, so it
  // consumes an argument of its own.
  CHECK(gb::string::scan_printf_format("%*.*f").stars == 2);
  CHECK(gb::string::scan_printf_format("%*.*f").conversions == 1);

  return test::result();
}

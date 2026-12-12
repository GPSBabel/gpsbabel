/*
    Unit tests for the date and time types.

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

#include "../src/core/gbtypes.h"
#include "test_util.h"

#include <chrono>
#include <clocale>
#include <cstdint>
#include <limits>
#include <string>
#include <type_traits>
#include <vector>

// The expectations here are computed from the definitions, not recorded
// from what gpsbabel happens to print.  The week and day-of-year numbers
// come from the standard library, which counts days a different way than
// the Julian Day arithmetic in gbtypes.h does, and the ISO week rules
// come from ISO 8601.  A test that records the current output is not a
// test, it is a snapshot that will happily enshrine a bug.

namespace {

// The names strftime(3) produces in the C locale.  The test forces the C
// locale so the answer does not depend on the language of the machine
// running it.
constexpr const char* kWeekdayName[] = {
  "Sunday", "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday"
};

constexpr bool isLeapYear(int y) {
  return (y % 4 == 0 && y % 100 != 0) || (y % 400 == 0);
}

constexpr int daysInYear(int y) {
  return isLeapYear(y) ? 366 : 365;
}

constexpr int daysInMonth(int y, int m) {
  switch (m) {
  case 2:
    return isLeapYear(y) ? 29 : 28;
  case 4:
  case 6:
  case 9:
  case 11:
    return 30;
  default:
    return 31;
  }
}

// The day of the year, 0 based.  std::chrono has no day_of_year, but the
// difference of two sys_days is a count of days.
int chronoDayOfYear(int y, int m, int d) {
  const std::chrono::sys_days target{
      std::chrono::year{y} / std::chrono::month{static_cast<unsigned>(m)} /
      std::chrono::day{static_cast<unsigned>(d)}};
  const std::chrono::sys_days first{
      std::chrono::year{y} / 1 / 1};
  return static_cast<int>((target - first).count());
}

// 0 == Sunday, the encoding std::chrono::weekday uses.
unsigned chronoWeekday(int y, int m, int d) {
  const std::chrono::sys_days target{
      std::chrono::year{y} / std::chrono::month{static_cast<unsigned>(m)} /
      std::chrono::day{static_cast<unsigned>(d)}};
  return static_cast<unsigned>(std::chrono::weekday{target}.c_encoding());
}

// %U: the week of the year with Sunday as the first day.  The days in a
// new year that precede the first Sunday are in week 0.
int weekSundayFirst(int y, int m, int d) {
  const int doy = chronoDayOfYear(y, m, d);
  const int first_sunday = (7 - static_cast<int>(chronoWeekday(y, 1, 1))) % 7;
  if (doy < first_sunday) {
    return 0;
  }
  return (doy - first_sunday) / 7 + 1;
}

// %W: the week of the year with Monday as the first day.  The days in a
// new year that precede the first Monday are in week 0.
int weekMondayFirst(int y, int m, int d) {
  const int doy = chronoDayOfYear(y, m, d);
  const unsigned jan1_monday_based = (chronoWeekday(y, 1, 1) + 6) % 7;
  const int first_monday = (7 - static_cast<int>(jan1_monday_based)) % 7;
  if (doy < first_monday) {
    return 0;
  }
  return (doy - first_monday) / 7 + 1;
}

// %G and %V: the ISO 8601 week based year and week number.  A week
// belongs to the year that contains its Thursday, and week 1 of a year
// is the week that contains the first Thursday of that year.
struct IsoWeek {
  int year;
  int week;
};

IsoWeek isoWeek(int y, int m, int d) {
  const int doy = chronoDayOfYear(y, m, d);
  const unsigned monday_based = (chronoWeekday(y, m, d) + 6) % 7;

  // The Thursday of this week, as a day of the year.  It can fall in the
  // year before or the year after.
  int thursday = doy - static_cast<int>(monday_based) + 3;
  int iso_year = y;
  if (thursday < 0) {
    iso_year = y - 1;
    thursday += daysInYear(iso_year);
  } else if (thursday >= daysInYear(y)) {
    iso_year = y + 1;
    thursday -= daysInYear(y);
  }

  // The first Thursday of the ISO year.  4 == Thursday with 0 == Sunday.
  const unsigned jan1 = chronoWeekday(iso_year, 1, 1);
  const int first_thursday = (4 + 7 - static_cast<int>(jan1)) % 7;
  return {iso_year, (thursday - first_thursday) / 7 + 1};
}

// Everything strftime can say about a date that depends on the day of
// the week.
struct CalendarFields {
  std::string full_name;    // %A
  std::string short_name;   // %a
  std::string day_of_year;  // %j
  std::string iso_weekday;  // %u
  std::string weekday;      // %w
  std::string week_sunday;  // %U
  std::string week_monday;  // %W
  std::string iso_year;     // %G
  std::string iso_week;     // %V
};

CalendarFields expectedFields(int y, int m, int d) {
  const unsigned wday = chronoWeekday(y, m, d);
  const IsoWeek iso = isoWeek(y, m, d);
  return {
    kWeekdayName[wday],
    std::string(kWeekdayName[wday]).substr(0, 3),
    std::format("{:03}", chronoDayOfYear(y, m, d) + 1),
    std::format("{}", wday == 0 ? 7u : wday),
    std::format("{}", wday),
    std::format("{:02}", weekSundayFirst(y, m, d)),
    std::format("{:02}", weekMondayFirst(y, m, d)),
    std::format("{:04}", iso.year),
    std::format("{:02}", iso.week),
  };
}

// The same fields, as they come out of strftime().  They are asked for
// in one call so that a sweep over a few decades stays quick.
std::vector<std::string> actualFields(const gb::Date& date) {
  const gb::string joined =
      date.toString("%A|%a|%j|%u|%w|%U|%W|%G|%V");
  std::vector<std::string> out;
  std::string current;
  for (char c : joined) {
    if (c == '|') {
      out.push_back(current);
      current.clear();
    } else {
      current += c;
    }
  }
  out.push_back(current);
  return out;
}

// gb::Time has no stream operator and no formatter of its own, so a
// failure would print "<value>" for both sides of a comparison.  Render
// it the way strftime would.
std::string timeToString(const gb::Time& time) {
  return std::format("{:02}:{:02}:{:02}", time.hour(), time.minute(), time.second());
}

void checkOneDate(int y, int m, int d) {
  const gb::Date date(y, m, d);
  CHECK(date.isValid());
  const CalendarFields want = expectedFields(y, m, d);
  const std::vector<std::string> got = actualFields(date);
  CHECK_EQ(got.size(), 9u);
  if (got.size() != 9) {
    return;
  }
  CHECK_EQ(got[0], want.full_name);
  CHECK_EQ(got[1], want.short_name);
  CHECK_EQ(got[2], want.day_of_year);
  CHECK_EQ(got[3], want.iso_weekday);
  CHECK_EQ(got[4], want.weekday);
  CHECK_EQ(got[5], want.week_sunday);
  CHECK_EQ(got[6], want.week_monday);
  CHECK_EQ(got[7], want.iso_year);
  CHECK_EQ(got[8], want.iso_week);
}

// The seconds since the epoch for a date and time, computed by the
// standard library.
int64_t chronoEpochSeconds(int y, int mo, int d, int h, int mi, int s) {
  const std::chrono::sys_days date{
      std::chrono::year{y} / std::chrono::month{static_cast<unsigned>(mo)} /
      std::chrono::day{static_cast<unsigned>(d)}};
  return static_cast<int64_t>(
      (date + std::chrono::hours{h} + std::chrono::minutes{mi} +
       std::chrono::seconds{s})
          .time_since_epoch()
          .count());
}

void testWeekdayAndOrdinalFields() {
  // A sweep over two centuries.  This covers every day of the week,
  // every month, leap years, the century years that are not leap years,
  // and the year boundaries where the ISO week year and the calendar
  // year differ.
  for (int y = 1900; y <= 2100; ++y) {
    for (int m = 1; m <= 12; ++m) {
      for (int d = 1; d <= daysInMonth(y, m); ++d) {
        checkOneDate(y, m, d);
      }
    }
  }
}

void testWeekdayAndOrdinalFieldsAtTheEdges() {
  // The same fields, spelled out, so that a failure says which date is
  // wrong and not just how many are.
  struct Expect {
    int y;
    int m;
    int d;
    const char* full;
    const char* short_name;
    const char* day_of_year;
    const char* iso_weekday;
    const char* weekday;
    const char* week_sunday;
    const char* week_monday;
    const char* iso_year;
    const char* iso_week;
  };

  // 2024-01-15 is a Monday, in ISO week 3 of 2024.
  const Expect expects[] = {
    {2024, 1, 15, "Monday", "Mon", "015", "1", "1", "02", "03", "2024", "03"},
    // The first day of 2024.  It is a Monday, so the Monday based week
    // is 1, but the Sunday based week is still 0: the first Sunday of
    // 2024 is the 7th.
    {2024, 1, 1, "Monday", "Mon", "001", "1", "1", "00", "01", "2024", "01"},
    // 2021-01-01 is a Friday.  It is in the last ISO week of 2020, and
    // in week 0 of both the Sunday and the Monday based weeks.
    {2021, 1, 1, "Friday", "Fri", "001", "5", "5", "00", "00", "2020", "53"},
    // 2015-12-31 is a Thursday, the last day of ISO week 53 of 2015.
    {2015, 12, 31, "Thursday", "Thu", "365", "4", "4", "52", "52", "2015", "53"},
    // 2016-01-01 is a Friday, still in ISO week 53 of 2015.
    {2016, 1, 1, "Friday", "Fri", "001", "5", "5", "00", "00", "2015", "53"},
    // 2024 is a leap year, so this is the 366th day.
    {2024, 12, 31, "Tuesday", "Tue", "366", "2", "2", "52", "53", "2025", "01"},
    // 1900 is not a leap year: it is divisible by 100 but not by 400.
    // The first Sunday of 1900 is the 7th, so the Sunday based week of
    // February 28th is still 8, but the Monday based week, which starts
    // on the 1st, has already reached 9.
    {1900, 2, 28, "Wednesday", "Wed", "059", "3", "3", "08", "09", "1900", "09"},
    {1900, 3, 1, "Thursday", "Thu", "060", "4", "4", "08", "09", "1900", "09"},
    // 2000 is a leap year: it is divisible by 400.
    {2000, 2, 29, "Tuesday", "Tue", "060", "2", "2", "09", "09", "2000", "09"},
    {2000, 3, 1, "Wednesday", "Wed", "061", "3", "3", "09", "09", "2000", "09"},
  };

  for (const Expect& e : expects) {
    const gb::Date date(e.y, e.m, e.d);
    const std::vector<std::string> got = actualFields(date);
    CHECK_EQ(got.size(), 9u);
    if (got.size() != 9) {
      continue;
    }
    CHECK_EQ(got[0], std::string(e.full));
    CHECK_EQ(got[1], std::string(e.short_name));
    CHECK_EQ(got[2], std::string(e.day_of_year));
    CHECK_EQ(got[3], std::string(e.iso_weekday));
    CHECK_EQ(got[4], std::string(e.weekday));
    CHECK_EQ(got[5], std::string(e.week_sunday));
    CHECK_EQ(got[6], std::string(e.week_monday));
    CHECK_EQ(got[7], std::string(e.iso_year));
    CHECK_EQ(got[8], std::string(e.iso_week));
  }
}

void testLeapYears() {
  // 2024 is a leap year, 2023 is not, 1900 is not (divisible by 100 but
  // not by 400), 2000 is (divisible by 400).
  CHECK_EQ(gb::Date(2024, 2, 28).addDays(1), gb::Date(2024, 2, 29));
  CHECK_EQ(gb::Date(2024, 2, 28).addDays(2), gb::Date(2024, 3, 1));
  CHECK_EQ(gb::Date(2023, 2, 28).addDays(1), gb::Date(2023, 3, 1));
  CHECK_EQ(gb::Date(1900, 2, 28).addDays(1), gb::Date(1900, 3, 1));
  CHECK_EQ(gb::Date(2000, 2, 28).addDays(1), gb::Date(2000, 2, 29));
  CHECK_EQ(gb::Date(2000, 2, 28).addDays(2), gb::Date(2000, 3, 1));
  CHECK_EQ(gb::Date(2100, 2, 28).addDays(1), gb::Date(2100, 3, 1));

  // The last day of a leap year and the first day of the next one are a
  // year apart, and the length of the year is what the difference says.
  CHECK_EQ(gb::Date(2024, 1, 1).addDays(365), gb::Date(2024, 12, 31));
  CHECK_EQ(gb::Date(2024, 1, 1).addDays(366), gb::Date(2025, 1, 1));
  CHECK_EQ(gb::Date(2023, 1, 1).addDays(365), gb::Date(2024, 1, 1));

  // A round trip through the Julian Day must not lose a day.
  for (int y : {1900, 1969, 1970, 2000, 2024, 2100}) {
    for (int m = 1; m <= 12; ++m) {
      for (int d = 1; d <= daysInMonth(y, m); ++d) {
        const gb::Date date(y, m, d);
        CHECK_EQ(gb::Date::fromJulianDay(date.toJulianDay()), date);
      }
    }
  }
}

void testEpochConversions() {
  // Before the epoch, and across it, and after it.
  struct Moment {
    int y;
    int mo;
    int d;
    int h;
    int mi;
    int s;
  };
  const Moment moments[] = {
    {1900, 1, 1, 0, 0, 0},
    {1969, 7, 20, 20, 17, 40},  // the moon landing
    {1969, 12, 31, 23, 59, 59},
    {1970, 1, 1, 0, 0, 0},
    {1970, 1, 1, 0, 0, 1},
    {2024, 2, 29, 12, 0, 0},
    {2038, 1, 19, 3, 14, 8},  // the 32 bit time_t boundary
    {2100, 12, 31, 23, 59, 59},
  };

  for (const Moment& m : moments) {
    const gb::DateTime dt(gb::Date(m.y, m.mo, m.d), gb::Time(m.h, m.mi, m.s));
    CHECK(dt.isValid());
    const int64_t secs = chronoEpochSeconds(m.y, m.mo, m.d, m.h, m.mi, m.s);
    CHECK_EQ(dt.toSecsSinceEpoch(), secs);
    // And back again.
    //
    // The epoch itself is the one time that does not survive the round
    // trip: fromSecsSinceEpoch(0) returns an invalid DateTime, because a
    // zero time_t is taken to mean "no time at all", while the
    // constructor happily builds one.  That is a deliberate crutch rather
    // than an accident, so it is not asserted here as correct.  See
    // BALANCE_SHEET.md.
    if (secs == 0) {
      continue;
    }
    const gb::DateTime back = gb::DateTime::fromSecsSinceEpoch(secs);
    CHECK(back.isValid());
    CHECK_EQ(back.date(), gb::Date(m.y, m.mo, m.d));
    CHECK_EQ(back.time(), gb::Time(m.h, m.mi, m.s));
  }
}

void testIsoParsing() {
  // A date and time with no zone is read as UTC.  ISO 8601 says a zone
  // less time is local time, but GPX -- our largest consumer and
  // producer of ISO 8601 date times -- says they are Zulu.
  const gb::DateTime zoneless = gb::DateTime::fromISOString("2024-01-15T12:30:00");
  CHECK(zoneless.isValid());
  CHECK_EQ(zoneless.toPrettyString(), std::string("2024-01-15T12:30:00Z"));

  const gb::DateTime utc = gb::DateTime::fromISOString("2024-01-15T12:30:00Z");
  CHECK(utc.isValid());
  CHECK_EQ(utc.toMSecsSinceEpoch(), zoneless.toMSecsSinceEpoch());

  // An explicit east offset is behind UTC, a west offset is ahead of it.
  const gb::DateTime east = gb::DateTime::fromISOString("2024-01-15T12:30:00+05:30");
  CHECK(east.isValid());
  CHECK_EQ(east.toPrettyString(), std::string("2024-01-15T07:00:00Z"));

  const gb::DateTime west = gb::DateTime::fromISOString("2024-01-15T12:30:00-05:00");
  CHECK(west.isValid());
  CHECK_EQ(west.toPrettyString(), std::string("2024-01-15T17:30:00Z"));

  // Fractions of a second.
  const gb::DateTime fraction = gb::DateTime::fromISOString("2024-01-15T12:30:00.250Z");
  CHECK(fraction.isValid());
  CHECK_EQ(fraction.time().msec(), 250);

  // A date on its own is the start of that day.
  const gb::DateTime date_only = gb::DateTime::fromISOString("2024-01-15");
  CHECK(date_only.isValid());
  CHECK_EQ(date_only.date(), gb::Date(2024, 1, 15));
  CHECK_EQ(date_only.time(), gb::Time(0, 0, 0));

  // A year and a month are the first of the month.
  const gb::DateTime year_month = gb::DateTime::fromISOString("2024-02");
  CHECK(year_month.isValid());
  CHECK_EQ(year_month.date(), gb::Date(2024, 2, 1));

  // A year on its own is the first of January.
  const gb::DateTime year_only = gb::DateTime::fromISOString("2024");
  CHECK(year_only.isValid());
  CHECK_EQ(year_only.date(), gb::Date(2024, 1, 1));

  // A space is accepted where the T is.
  const gb::DateTime space = gb::DateTime::fromISOString("2024-01-15 12:30:00Z");
  CHECK(space.isValid());
  CHECK_EQ(space.toMSecsSinceEpoch(), utc.toMSecsSinceEpoch());

  // Before the epoch.
  const gb::DateTime old_time = gb::DateTime::fromISOString("1969-07-20T20:17:40Z");
  CHECK(old_time.isValid());
  CHECK_EQ(old_time.toPrettyString(), std::string("1969-07-20T20:17:40Z"));
  CHECK_EQ(old_time.toSecsSinceEpoch(), chronoEpochSeconds(1969, 7, 20, 20, 17, 40));
}

void testFormatting() {
  const gb::DateTime dt(gb::Date(2024, 2, 29), gb::Time(13, 45, 59, 123));
  CHECK_EQ(dt.toPrettyString(), std::string("2024-02-29T13:45:59.123Z"));
  CHECK_EQ(dt.toString("%Y-%m-%dT%H:%M:%S.zzzZ"), std::string("2024-02-29T13:45:59.123Z"));
  CHECK_EQ(dt.toString("%Y-%m-%dT%H:%M:%S.%fZ"), std::string("2024-02-29T13:45:59.123Z"));

  // A whole second has no fraction.
  const gb::DateTime whole(gb::Date(2024, 2, 29), gb::Time(13, 45, 59));
  CHECK_EQ(whole.toPrettyString(), std::string("2024-02-29T13:45:59Z"));

  // Before the epoch, and on a leap day.
  const gb::DateTime old_time(gb::Date(1969, 7, 20), gb::Time(20, 17, 40));
  CHECK_EQ(old_time.toPrettyString(), std::string("1969-07-20T20:17:40Z"));

  // An invalid date has no string at all.
  CHECK_EQ(gb::Date().toString("%Y-%m-%d"), std::string(""));
  CHECK_EQ(gb::DateTime().toPrettyString(), std::string(""));
}

// The tick of the storage is chosen by us rather than inherited from
// the platform's clock, so the range of instants we can hold is the
// same everywhere.  This is not academic: the tick of
// std::chrono::system_clock::time_point is nanoseconds on libstdc++
// (Linux) and microseconds on libc++ (macOS), and with the platform's
// own tick a year 3000 timestamp silently came back as a different
// date on Linux.
void testPortableRange() {
  static_assert(std::is_same_v<gb::TimePoint::duration, std::chrono::milliseconds>,
                "the storage tick must be milliseconds on every platform");

  // Years far beyond what a nanosecond tick could hold.
  const int years[] = {1900, 1970, 2024, 2262, 3000, 9999};
  for (const int y : years) {
    const gb::DateTime dt(gb::Date(y, 12, 31), gb::Time(23, 59, 59));
    CHECK(dt.isValid());
    // Compare the rendered forms rather than the Date and Time objects:
    // gb::Date and gb::Time have no stream operator, so a failure would
    // otherwise print "<value>" for both sides.
    CHECK_EQ(dt.date().toString("%Y-%m-%d"), std::string("") + std::to_string(y) + "-12-31");
    const gb::Time t = dt.time();
    CHECK_EQ(t.hour() * 3600 + t.minute() * 60 + t.second(), 23 * 3600 + 59 * 60 + 59);
  }

  // The ends of the range do not overflow, and they are ordered.
  const gb::DateTime latest =
      gb::DateTime::fromSecsSinceEpoch(std::numeric_limits<int64_t>::max());
  const gb::DateTime earliest =
      gb::DateTime::fromSecsSinceEpoch(std::numeric_limits<int64_t>::min());
  CHECK(latest.isValid());
  CHECK(earliest.isValid());
  CHECK(latest.toSecsSinceEpoch() > earliest.toSecsSinceEpoch());

  // The last representable second before the epoch is still a second
  // before the epoch, and the millisecond part is not borrowed.
  const gb::DateTime just_before(gb::Date(1969, 12, 31), gb::Time(23, 59, 59, 500));
  const auto [secs, msec] = just_before.get_time_parts();
  CHECK_EQ(secs, static_cast<int64_t>(-1));
  CHECK_EQ(msec, 500);
  CHECK_EQ(just_before.toMSecsSinceEpoch(), static_cast<int64_t>(-500));
  CHECK_EQ(just_before.date(), gb::Date(1969, 12, 31));
  CHECK_EQ(just_before.time(), gb::Time(23, 59, 59, 500));
}

// The Zulu designator is a property of the value, not of the format
// string.  A local time that carries a "Z" claims to be in UTC when it
// is not, and that is a lie a reader cannot detect.
void testZoneDesignator() {
  const gb::DateTime utc(gb::Date(2024, 1, 15), gb::Time(12, 30, 0));
  CHECK_EQ(utc.toString(), std::string("2024-01-15T12:30:00Z"));
  CHECK_EQ(utc.toPrettyString(), std::string("2024-01-15T12:30:00Z"));

  const gb::DateTime local = utc.toLocalTime();

  // The fields of a local time depend on the time zone the test runs
  // in, so check the shape of the answer and the absence of the
  // designator rather than the fields themselves.
  const gb::string local_str = local.toString();
  CHECK_EQ(local_str.size(), std::string("2024-01-15T12:30:00").size());
  CHECK(local_str.find('Z') == std::string::npos);

  const gb::string local_pretty = local.toPrettyString();
  CHECK_EQ(local_pretty.size(), std::string("2024-01-15T12:30:00").size());
  CHECK(local_pretty.find('Z') == std::string::npos);

  // A literal Z in a caller's format is a designator as well.
  CHECK(local.toString("%Y-%m-%dT%H:%M:%SZ").find('Z') == std::string::npos);

  // %Z is the zone name, a conversion and not a designator, so it is
  // left alone.  Its value depends on the platform, but it must not
  // have been swallowed.
  CHECK(utc.toString("%Z") != std::string("Z"));
}

// The date and the time of day of an instant depend on the zone it is
// read in.  The accessors and the string rendering have to agree: a
// caller that asks for local time and then formats the same value must
// not be given two different answers.  The accessors used to answer
// with the UTC date and the time of day whatever the zone, so a local
// time near midnight was reported as a different day than it was
// printed as.  QDateTime, which this replaced, answered with the date
// and the time in the zone of the value.
void testDateAndTimeAgreeWithRendering() {
  // An hour at a time over a year.  Whichever zone the test runs in,
  // some of these are close enough to a midnight to catch a
  // disagreement, and the check does not depend on which zone that is.
  const int64_t start =
      gb::DateTime(gb::Date(2024, 1, 1), gb::Time(0, 0, 0)).toSecsSinceEpoch();
  for (int64_t i = 0; i < 366 * 24; ++i) {
    const gb::DateTime utc = gb::DateTime::fromSecsSinceEpoch(start + i * 3600);
    CHECK_EQ(utc.date().toString("%Y-%m-%d"), utc.toString("%Y-%m-%d"));
    CHECK_EQ(timeToString(utc.time()), utc.toString("%H:%M:%S"));

    const gb::DateTime local = utc.toLocalTime();
    CHECK_EQ(local.date().toString("%Y-%m-%d"), local.toString("%Y-%m-%d"));
    CHECK_EQ(timeToString(local.time()), local.toString("%H:%M:%S"));
  }
}

// A date that does not exist is not a date.  These used to be accepted
// and rolled over into the next month, so bad input came out as a
// plausible looking lie.
void testImpossibleDates() {  // Every day of every month of two centuries: valid where the oracle
  // says the day exists, invalid where it does not.
  int valid_count = 0;
  int invalid_count = 0;
  for (int y = 1900; y <= 2100; ++y) {
    for (int m = 1; m <= 12; ++m) {
      for (int d = 1; d <= 31; ++d) {
        const gb::Date date(y, m, d);
        if (d <= daysInMonth(y, m)) {
          CHECK(date.isValid());
          ++valid_count;
        } else {
          CHECK(!date.isValid());
          ++invalid_count;
        }
      }
    }
  }
  CHECK(valid_count > 70000);
  CHECK(invalid_count > 900);

  // The century years that are not leap years, and the one that is.
  CHECK(!gb::Date(1900, 2, 29).isValid());
  CHECK(gb::Date(2000, 2, 29).isValid());
  CHECK(!gb::Date(2100, 2, 29).isValid());

  // A month or a day that is not there at all.
  CHECK(!gb::Date(2023, 0, 1).isValid());
  CHECK(!gb::Date(2023, 13, 1).isValid());
  CHECK(!gb::Date(2023, 1, 0).isValid());
  CHECK(!gb::Date(2023, 1, 32).isValid());

  // The same through the parser.
  CHECK(!gb::Date::fromString("2023-02-29", "%Y-%m-%d").isValid());
  CHECK(gb::Date::fromString("2024-02-29", "%Y-%m-%d").isValid());
  CHECK(!gb::Date::fromString("20240431", "%Y%m%d").isValid());
  CHECK(gb::Date::fromString("20240229", "%Y%m%d").isValid());

  // A date that used to be rolled over used to come back as a different
  // day; now there is no day at all.
  CHECK_EQ(gb::Date::fromString("2023-02-29", "%Y-%m-%d").toJulianDay(), 0);
}

}  // namespace

int main() {  // The names strftime(3) produces depend on the locale.  Force the C
  // locale so the test does not depend on the language of the machine
  // running it.
  std::setlocale(LC_ALL, "C");

  testWeekdayAndOrdinalFieldsAtTheEdges();
  testWeekdayAndOrdinalFields();
  testLeapYears();
  testEpochConversions();
  testIsoParsing();
  testFormatting();
  testPortableRange();
  testZoneDesignator();
  testDateAndTimeAgreeWithRendering();
  testImpossibleDates();

  return test::result();
}

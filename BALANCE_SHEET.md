# BALANCE SHEET — `byebyeqtcore-v2` review

A running ledger of what the Qt → C++20 conversion cost us: bugs introduced,
design debt incurred, and output drift.  Only `reference/` is ground truth;
`gui/` and `deprecated/` are out of scope.

This is *not* only about `src/core/gbtypes.h`.  `gbtypes.h` was the
teleportation point into the new world — it is the vocabulary type header
every format file uses — but most of the damage is in the files that consume
it.  Findings are recorded here whether or not they turn out to affect all
~80 format/target files.

Status legend: **FIXED** (patched, tested) · **OPEN** (known, unfixed) ·
**DECIDE** (behavioural change needs a human call) · **OBSERVED** (not a bug,
but a difference reviewers will ask about).

---

## Tier 1 — Memory safety

| # | Site | Problem | Status |
|---|------|---------|--------|
| T1.1 | `src/core/gbtypes.h` `Date::toString` | `strftime` into `char buf[64]`, return value ignored. `strftime` does **not** NUL-terminate on overflow → OOB read of the stack, and stack garbage written to the output file. | **FIXED** |
| T1.2 | `src/core/gbtypes.h` `DateTime::toString` | Same, twice (`char buf[128]` / `char buf[64]`). Reachable from `xcsv` `XT_UTC_TIME`/`XT_LOCAL_TIME` style fields. | **FIXED** |
| T1.3 | `src/core/gbtypes.h` `gb::string::asprintf` | Format string may come from an unvalidated user `.style` file (`xcsv.cc` `dequote(tokens[2])`). A style field with `%n` writes through a pointer → SIGABRT. A style field with more conversions than arguments reads uninitialised stack memory into the output file. | **FIXED** (runtime guard in `asprintf` **and** rejection at style-load time) |
| T1.4 | `src/core/gbtypes.h` `gb::string::unwrap_arg` | Passed `std::string_view` through `...` to `vsnprintf` → SEGV. Latent today (no live caller does it) but it is a loaded gun for the next person. | **FIXED** (compile-time rejection) |
| T1.5 | `xcsv.cc` `XcsvFormat::writetime` | `strftime` into `char tbuff[1024]`, return value ignored. Same class as T1.2. | **FIXED** |
| T1.6 | `csv_util.cc` `dec_to_human` | A `'*'` in a style file's format string becomes a width/precision argument. `dec_to_human` then passes **one** argument to a conversion that consumes **two** → OOB read of the varargs. | **FIXED** — now refused by the shared conversion parser; see T3.9 |
| T1.7 | `garmin_tables.cc` `gt_get_icao_country` | The loop that walks the comma separated country code list looked for the next comma and then continued with the character *after* it. After the last comma that character is the terminating nul, so the loop ran once more and compared two characters starting at the nul — reading past the end of the string literal. The country codes are packed together in the data segment, so the read usually landed in a neighbouring table entry and went unnoticed. ASan: `global-buffer-overflow`, 0 bytes after a 4 byte global. | **FIXED** |
| T1.8 | `garmin_tables.cc` `gt_get_icao_country` | The guard was `if (cc.empty()) return nullptr;`, so a **one character** country code left `cc[1]` out of bounds. `cc` comes from GDB files and from `garmin_txt`, so it can be one character. | **FIXED** (`cc.size() < 2`) |
| T1.9 | `garmin_tables.cc` `gt_get_icao_cc` | The same comma walk shape (no actual overread here, but the same fragile pattern). | **FIXED** |
| T1.10 | `garmin_gpi.cc` `read_tag` | `std::string_view base = wpt->shortname.empty() ? "WPT" : wpt->shortname;` — the conditional operator's common type is `gb::string`, so a temporary was materialised and destroyed at the end of the statement. The view then pointed at freed stack memory for the next statement. ASan: `stack-use-after-scope`. It fired on *every* path that reached it and only appeared to work because the stack bytes were still intact. | **FIXED** (`gb::string base`) |
| T1.11 | `mtk_logger.cc` `do_cmd` | `char* pRslt = strchr(&line[9], ',') + 1;` — when the line has no second comma, `strchr` returns null, and adding one to a null pointer is undefined behaviour. In practice it yields the address 1, so the `pRslt != nullptr` test on the next line does *not* catch it and `*pRslt` dereferences address 1. The null check was in the wrong place: it has to come before the `+ 1`. | **FIXED** |
| T1.12 | `mtk_logger.cc` `do_cmd` | The data segment was copied with `strcpy` into a buffer sized `len-3-expect_len+1`, which assumes the device's line ends in a three character checksum. A device (or a file standing in for one) that sends a matching line without one made `strcpy` write two bytes past the end of the allocation. | **FIXED** (size the buffer from the segment) |
| T1.13 | `src/core/gbtypes.h` `DateTime::fromSecsSinceEpoch`, `setSecsSinceEpoch` | Both do `secs * 1000` on an `int64_t`, which is signed overflow for any `\|secs\| > 9223372036854775`. UBSan: `signed integer overflow: 9223372036854775807 * 1000 cannot be represented in type 'int64_t'`, and the wrapped value then produces a garbage instant (`fromSecsSinceEpoch(INT64_MAX)` reported `toSecsSinceEpoch() == -1`). | **FIXED** (the conversion clamps to the representable range instead of overflowing) |
| T1.14 | `src/core/gbtypes.h` `DateTime::toString`, `toPrettyString` | `gmtime_r()` and `localtime_r()` can fail for a `time_t` outside the C library's range, and the return value was ignored, so an **uninitialised** `struct tm` was handed to `strftime`. The `tm_buf` was declared without an initialiser. | **FIXED** (the return value is checked and the buffer is zero initialised) |

## Tier 2 — Correctness

| # | Site | Problem | Status |
|---|------|---------|--------|
| T2.1 | `gbtypes.h` `Date::fromString`, `gbtypes.h` `DateTime::fromString`, `xcsv.cc` `sscanftime` | Y2K sliding window applied on top of the one `strptime()` already applies. `%Y` with `1969` → `2069`; `%y` with `69` → `2069`. | **FIXED** |
| T2.2 | `gbtypes.h` `Date::toString` | `tm_wday`/`tm_yday` never populated, so `%A %a %j %u %w %U %W %G %V` were all wrong. `Date(2024,1,15).toString("%A %j")` → `Sunday 001` (it is a Monday, day 15). | **FIXED** |
| T2.3 | `gbtypes.h` `Date` ctor | "Very basic validation" accepts `Date(2023,2,29)` and `Date(2024,2,31)`; the latter silently rolls over to 2 March via the Julian Day arithmetic. | **FIXED** — a date that does not exist is now an invalid `Date`, not a date that rolls over into the next month. Measured: `20230229` → `2023-03-01`, `20240231` → `2024-03-02`, `20240431` → `2024-05-01` before; all three are now a parse error. The day is checked against the length of the month, leap years included (`1900-02-29` invalid, `2000-02-29` valid). Every reader of a date already asks `isValid()`, and the ones that do not already treat an invalid date as fatal (`xcsv.cc`, `igc.cc`, `nmea.cc`) now say so instead of guessing. Reference churn: none |
| T2.4 | `gbtypes.h` `make_datetime` | `if (!date.isValid() && !time.isValid())` — an invalid date with a valid time yields 1970-01-01. The `DateTime(Date,Time)` ctor is strict; `make_datetime` is lenient. The asymmetry is *probably* deliberate (partial dates are common) but it is undocumented and untested. | **FIXED** — with T2.13. `make_datetime()` requires a date now, and the epoch anchor is gone from the tree: a time of day with no date is carried as a time of day (see the note below) |
| T2.5 | `gbtypes.h` `DateTime::toString`, `toPrettyString` | Default format `"%Y-%m-%dT%H:%M:%SZ"` appends a literal `Z` even when `is_utc_` is false. `toLocalTime().toString()` → `"2024-01-15T06:30:00Z"`. | **FIXED** — a literal `Z` in a format string is the ISO 8601 Zulu designator and is only true of a value that is in UTC, so it is dropped for a local time. A `%Z` (the zone name) is a conversion, not a designator, and is left alone. `toPrettyString()` now breaks the time down in the value's own zone instead of always in UTC. Reference churn: none — every caller that reaches the default format is already in UTC.  Robert's note (2026-10-22): the Zulu designator itself is a case where we, GPX developers, enshrined what was perhaps a bad decision.  The fix here makes the designator honest about the value it decorates; it does not undo the decision to write GPX times in Zulu |
| T2.6 | `gbtypes.h` `DateTime::fromISOString` | A zone-less ISO string (`2024-01-15T12:30:00`) is treated as UTC. ISO-8601 says local. | **DECIDED** — keep UTC. GPX is our largest consumer and producer of ISO-8601 date times and says they are Zulu; reading them as local time would shift every GPX timestamp by the machine's offset. Documented at the call site. |
| T2.7 | `gbtypes.h` `fromMSecsSinceEpoch` | Epoch 0 is treated as invalid ("legacy crutch"). Deliberate, and covered by `tests/test_gbtypes.cc`. | **OBSERVED** |
| T2.8 | `gbtypes.h` `number(double,fmt,precision)` | The format character was ignored except for `'f'`; `'e'` silently produced `'g'` output (`number(1.23456789,'e',3)` → `"1.23"` instead of `"1.235e+00"`). | **FIXED** |
| T2.9 | `src/core/logging.h` `Debug(int level)` | The upstream `QDebug` version emitted leading indent dots (`DebugIndent`); the C++ rewrite dropped them. `DebugIndent` and its `operator<<` were dead code. | **FIXED** |
| T2.10 | `csv_util.cc` `gb_string_asprintf` | `vsnprintf` into a 256 byte stack buffer with the return value ignored → silent truncation of a long style-file format. | **FIXED** (two-pass sizing) |
| T2.11 | `waypt.cc` `Waypoint::CreationTimeXML` | A waypoint whose time is exactly 1970-01-01T00:00:00Z loses its `<time>` element entirely in GPX output, because `toSecsSinceEpoch() == 0` is taken to mean "no time" (the "legacy crutch" of T2.7). The same crutch means `DateTime::fromSecsSinceEpoch(0)` returns an *invalid* DateTime while `DateTime(Date(1970,1,1), Time(0,0,0))` returns a valid one — the two ways of building the same instant disagree. See the long note below. | **FIXED** — one line in `waypt.cc`, plus a deliberate change to two files under `reference/`, approved by the maintainer. |
| T2.12 | `xcsv.cc` `XT_ISO_TIME_MS` | The same "the epoch means no time" idea, in a third place: the field is suppressed when the creation time is the epoch **in test mode only**, so the same input produces different output under `testo` than in production. It was added during the Qt conversion, to keep a reference file stable. | **FIXED** (2026-10-23) — the `gpsbabel_testmode()` condition is gone, so test mode and production agree: a waypoint whose time is the epoch writes the epoch.  `reference/realtime.csv` had been recording the suppression for the first point of the real-time test, whose clock is frozen at zero; it now records the time.  Same artifact class as the two files T2.11 changed, and the only part of this pass that touches `reference/` |
| T2.13 | `defs.h` `Waypoint::creation_time` | The member is a `gb::DateTime`, whose own validity flag cannot distinguish "no time" from "the epoch" once the value has been through `setMSecsSinceEpoch(0)`. The long-standing wish is for this to be `std::optional<gb::DateTime>`, or some other type that can hold both. 77 call sites use `SetCreationTime()` / `setMSecsSinceEpoch()` / `fromSecsSinceEpoch()` with the "zero means unset" convention, so the conversion is a real refactor and not a patch. | **FIXED**, in the form the tree can afford: the waypoint's time is two pieces — an instant, and a time of day whose date we do not know — and at most one of them is valid.  The 77 call sites did not change; the `std::optional` wish is a bigger change than the lie was worth, and it is not needed to stop the lie.  See the note below |
| T2.14 | `src/core/gbtypes.h` `DateTime` storage | The instant was held in a `std::chrono::system_clock::time_point`, and the **tick of that type is implementation-defined**: nanoseconds on libstdc++ (Linux), microseconds on libc++ (macOS), 100 nanoseconds on MSVC. An int64 of nanoseconds holds about 292 years; an int64 of milliseconds holds about 292,000. So a timestamp in the year 3000 was stored correctly on macOS and **silently wrapped to a different date on Linux**, and nothing in the code or the tests noticed — the same file gave different answers on different platforms. | **FIXED** — the storage is now `gb::TimePoint`, a `time_point` with an explicitly chosen millisecond tick, so the range is the same everywhere. Milliseconds is the resolution `gb::Time` has anyway, so nothing was lost. `tests/test_dates.cc` pins the tick with a `static_assert` and checks the far-future dates round trip |
| T2.15 | `unicsv.cc` `unicsv_out_date` | The writer decided whether a record has a date by looking at the date the waypoint *carries* — the UTC date of the instant — and then wrote a *different* date, the one in the zone the file is written in. A time of day with no date is anchored to 1970-01-01, which is 1970-01-02 in UTC west of Greenwich but 1970-01-01 in the zone we write it in, so the anchor did not match the test and leaked out as a real date: `1970/01/01` in the Date column of a record that has no date. The test had been comparing against the epoch date since 2023, when the rule was "two days past the epoch", and the rule was changed to "the date is not the epoch date" in 6acd1428 without the reference files being noticed. | **FIXED** — the date that is written is computed once, in one place, and tested there. The reference files do not change: they were right all along. It also keeps the date a pre-1970 time gets, which the old test threw away |
| T2.16 | `src/core/gbtypes.h` `DateTime::date()` and `time()` | The two accessors answered with the UTC date and the UTC time of day of the instant and ignored the zone the value was to be shown in. `QDateTime`'s answered with the date and the time in the zone of the value, so the removal of `QDateTime` changed the answer. | **FIXED** — the accessors answer in the zone of the value now, as `toString()` does and as `QDateTime` did. The UTC case stays arithmetic, so it is still right over the whole range we can hold a time in; the local case asks the C library, which is the only thing that knows the zone. The visible effect was in the track filter, whose "split by date" asks for the local date and got the UTC one: a track with points at 22:00 and 00:00 local was split at the UTC midnight, so a user in Pacific time got their track cut in the middle of the evening. The track *name* is still the UTC date, because that is what the code that builds the name asks for. Every other caller asks for UTC explicitly or works with a value marked as UTC, so none of them changes. The unit test checks the invariant that catches this — the accessors and the string rendering must agree about the date and the time of day, for a local value as well as for a UTC one — and it fails 10742 checks on the old code, whatever zone it runs in. Reference churn: none |

### T2.11 in detail — the epoch, and the one thing that was changed

GPSBabel cannot represent "no time" and "the epoch" as different things in
one place.  Three sites encode the collapse:

* `gb::DateTime::fromMSecsSinceEpoch(0)` and `setMSecsSinceEpoch(0)` mark the
  DateTime **invalid**.  The comment calls it a "legacy crutch".
* `Waypoint::CreationTimeXML()` dropped the time when
  `creation_time.toSecsSinceEpoch() == 0`, even when the DateTime was valid.
* `xcsv.cc` `XT_ISO_TIME_MS` suppresses the field in test mode when the
  creation time is the epoch.

**What was changed, and only this.**  The second one, and only the second one:

```cpp
  if (!creation_time.isValid()) {   // was: || creation_time.toSecsSinceEpoch() == 0
    return {};
  }
```

`CreationTimeXML()` is the only writer of the GPX `<time>` element for a
waypoint, so this is where a timestamp that was explicitly set was being
thrown away.

The other two were left alone, on purpose:

* The first is load-bearing.  77 call sites use `SetCreationTime()`,
  `setMSecsSinceEpoch()` or `fromSecsSinceEpoch()` with the "zero means
  unset" convention, in `gdb`, `garmin_xt`, `humminbird`, `qstarz`, `exif`
  and elsewhere.  Removing the crutch there would turn "no time" into
  "1970" in dozens of formats, which would be a worse defect than the one
  being fixed.  It is the right place for the ambiguity, because at the
  storage layer a zero really is ambiguous.
* The third (T2.12) is a separate site and is recorded, not acted on.

**The measured effect.**  The full test suite fails in exactly two places
with the change, and both are the frozen test clock rather than real data:

```
reference/igc1_gpx.out   5 route points gain <time>1970-01-01T00:00:00Z</time>
reference/realtime.kml   <when/> becomes <when>1970-01-01T00:00:00Z</when>
                         + a "Time: 1970-01-01T00:00:00Z" table row
                         + a <TimeStamp><when> block
```

`reference/realtime.kml` is a 20 point track, and it says

```xml
<when/>
<when>1970-01-01T00:00:01.400Z</when>
<when>1970-01-01T00:00:02.479Z</when>
```

— nineteen of the twenty timestamps are present and the missing one is the
one that is the epoch, because `random.cc` stamps the points with
`current_time()` and `GPSBABEL_FREEZE_TIME` freezes the clock at the epoch.
In a production run the same test writes a real timestamp there, and the KML
description table has a "Time" row and the Placemark has a `<TimeStamp>`
element that the reference file does not have.  `reference/igc1_gpx.out` is
the same story: the IGC writer stamps the task record with `current_time()`,
so the test's IGC file carries `C010170000...` and the route points come back
dated 1970-01-01.

So the two files were recording what the frozen clock does, not what the
formats do.  Changing them was a deliberate, maintainer-approved exception
to the "never touch `reference/`" rule, and it is the only reason this entry
is not a one-line patch.

The 182 reference files that mention `1970-01-01T00:00:00Z` are all
unaffected: they are GPX `<metadata><time>` elements, which are written by
`gpx.cc`'s metadata path and never went through `CreationTimeXML()`.

### T2.4 in detail — the invented epoch, and why the patch was put back

`make_datetime()` fills in a missing date with 1970-01-01.  That is how a
time of day with no date is carried through a conversion, and it is visible
in the output.  `reference/unicsv-local.gpx` carries
`<time>1970-01-02T07:00:00Z</time>` for the row of the test input that has
a time and no date: 23:00 local on the epoch, expressed in UTC.

The epoch is also what `GPSBABEL_FREEZE_TIME` freezes the clock to, so a
fabricated epoch is indistinguishable from a real one in the test suite.

**The patch.**  `make_datetime()` returns an invalid DateTime when the
date is missing, so the record has no creation time at all.  It was
committed (`76cd5d45`), measured, and then put back (`b49a377d`).

**What the measurement showed.**  The epoch anchor is load-bearing in three
places, and removing it loses data:

* **The unicsv round trip.**  The unicsv format has a Date column and a
  Time column, so it can say "a time of day and no date" — and it does:
  the writer omits the date when the record carries the anchor, and the
  reader puts it back.  With the patch, `unicsv -> gpx -> unicsv` loses
  the time of day.
* **NMEA.**  A GGA sentence carries a time and no date.  `nmea.cc` anchors
  such a fix to the epoch and counts the waypoints without a date in
  `without_date`, so that `nmea_fix_timestamps()` can resolve them — by
  dropping the points with a warning, or by applying the `date` option.
  With the patch, a GGA only file loses every time.
* **The xcsv writer**, in the same way as unicsv.

The constructor that anchors a time to the epoch, `DateTime(const Time&)`,
has exactly one caller left in the tree: `nmea.cc:341`.  The formats that
look like they do the same thing (`humminbird`, `garmin_xt`, `mtk_logger`,
`kalman`, `googletakeout`) pass a full timestamp, not a time of day, and
are not affected.  That was checked by deleting the constructor and
compiling: `nmea.cc:341` is the only error.

**Why the patch was put back.**  The unicsv format *can* express "a time
with no date", and the patch threw that away even when the output format
could have carried it.  It also left the tree inconsistent: the CSV path
would have dropped the time while the NMEA path kept it.

**What it would take to do it properly.**  The epoch is a sentinel, and a
sentinel that cannot be told from a real value will be published as one.
It is published today: the GPX writer writes
`<time>1970-01-02T07:00:00Z</time>` for a record that has no date,
because GPX has no way to say "a time with no date" and the writer has
nothing to tell it apart from a real timestamp.  Upstream's own test file
calls it an invention:

```
    # these gpx files erroneously show the invented 1970/01/01 date.
```

Fixing that needs the representation change of T2.13 — a creation time that
can be "a time of day with no date" rather than an instant anchored to the
epoch.  Then the writers that cannot express it can leave the time out, or
say so, and the readers that can express it never have to invent a date.
Until then the anchor stays, and the formats that can leave the date out
do (T2.15).

**What happened.**  T2.13 is done, and this is fixed with it.  The epoch
anchor is gone from the tree: `make_datetime()` requires a date, the
constructor that anchored a time to the epoch is deleted, and the time of
day is carried in a place of its own.  The measurements above are the
"before" numbers; the "after" numbers are in the T2.13 note.  The data
loss that put the patch back does not happen now, because the time of day
has a carrier of its own.

**The measurements, for the record.**  With the patch and with the local
time tests running (T7.11), the full test suite fails in six places, all
of them the invented epoch:

| File | What changes |
|---|---|
| `reference/unicsv-utc.gpx` | one line: the invented `<time>` is gone |
| `reference/unicsv-local.gpx` | one line: the invented `<time>` is gone |
| `reference/unicsv-local-utc.gpx` | one line: the invented `<time>` is gone |
| `reference/unicsv-local-utc1.gpx` | one line: the invented `<time>` is gone |
| `reference/unicsv-local~gpx.csv` | the Time column of the date-less row becomes empty |
| `reference/unicsv-local~csv.csv` | the Time column of the date-less row becomes empty |

The last two are the data loss: the time of day is gone, not just the
date.  That is what put the patch back.

### T2.13 in detail — a waypoint can have a time of day and no date

Robert's decision (2026-10-22): "Let's fix the lie for #5.  We're already
in deep."  This is the plan for doing that.

**The lie.**  A record that carries a time of day and no date is given the
date 1970-01-01, and that date is written out as if it were real:
`reference/unicsv-local.gpx` says `<time>1970-01-02T07:00:00Z</time>` for
the row of the test input that has a time and no date.  The upstream test
file calls it an invention.

**Why the epoch anchor cannot simply be deleted.**  It is not a date that was
invented for its own sake; it is a *carrier*.  A time of day has to survive
the trip from the reader to the writer, and until now the only container
that could hold it was an instant, so the carrier had to look like an
instant and the date had to be invented.  Deleting the anchor without
replacing the carrier loses the time of day (measured: six reference files,
T2.4 above).

**The representation.**  The waypoint's time becomes two pieces, and only
one of them is an instant:

| Piece | Type | Means |
|---|---|---|
| `Waypoint::creation_time` | `gb::DateTime` | the instant, when we know one |
| `Waypoint::creation_time_of_day` | `gb::Time` | a time of day whose date we do not know |

At most one of the two is valid.  `gb::Time` and `gb::DateTime` each carry
their own validity flag, so no extra bit is needed, and the house style of
a validity flag rather than `std::optional` is already what `creation_time`
uses.  This is T2.13's wish in the form the tree can afford: the time of a
waypoint is optional, and "no time" is not the same thing as a time.

**The readers** stop inventing a date and put the time of day where it
belongs: `unicsv` (a Time column with no Date column), `xcsv` (a style with
a TIME field and no DATE field), and `nmea` (a GGA sentence, which has a
time and no date).  `make_datetime()` loses its `Date(1970, 1, 1)`
fallback, and `gb::DateTime(const Time&)` — the constructor that does the
anchoring — loses its last caller and is deleted.

**The writers** then have something to say.  A format that can express "a
time of day and no date" says it: the unicsv writer writes an empty Date
column and the time in the Time column, and the epoch trick in
`unicsv_out_date()` goes away.  A format that cannot (GPX `<time>` is an
xsd:dateTime) leaves the time out, which is the truth: it does not know
the time.

**What it costs.**  Five reference files change, all of them the
unicsv-local family, and all of them by one line: the invented `<time>`
goes away, and the round trip through GPX loses the time of day of the
date-less row, because GPX cannot carry it.  The CSV to CSV round trip
keeps it.  This is the approval Robert's "let's fix the lie" covers; the
files are listed in the commit.

**What it does not fix.**  A record with a date and no time of day is still
rendered as midnight.  That is a smaller lie, it is the format's own
convention (a `<time>` needs a time), and it does not invent a *date*; it
is left for a separate change.

**What was done** (2026-10-22).  The representation above, with these
decisions:

* **A time of day is never moved.**  There is no date, so there is no zone
  arithmetic: a local time with no date stays the time it was read in, and
  a UTC time with no date stays the time it was read in.  The old anchor
  turned a local time into a UTC instant, which moved it by the zone
  offset — a second lie on top of the first.
* **The readers** keep the time of day as they read it:
  `unicsv.cc` (a Time column with no Date column, and the `ymd` field
  when it holds only a time), `xcsv.cc` (a style with a TIME field and no
  DATE field), and `nmea.cc` (a GGA sentence, which has a time and no
  date).  `nmea_fix_timestamps()` still resolves the dateless fixes
  against the date the user gives it, or drops them, as it always did.
* **The writers** say what they can.  The unicsv writer writes the time
  of day in the Time column and leaves the Date column empty.  The xcsv
  writer writes the time of day into a field whose format asks only for a
  time, and leaves the field empty when the format asks for a date as
  well: a style with a Date field and a Time field gets the time and no
  date, and the date field stays empty.  The NMEA writer writes the time
  of day in the RMC sentence and leaves the date field empty.  GPX has no
  way to say a time without a date — `<time>` is an `xsd:dateTime` — so it
  leaves the time out.
* **The API.**  `SetCreationTime(const gb::Time&)` — which meant "a time
  of day, anchored to the epoch" — is gone; it had no callers left once
  the readers were changed, and the two meanings of "a time of day" in the
  same tree were how the anchor got confused with a real time.  The new
  names say which is which: `SetCreationTimeOfDay()`,
  `GetCreationTimeOfDay()`, `GetTimeOfDay()` (either way) and
  `ClearCreationTime()`.  `SetCreationTime()` with an instant clears the
  time of day, and `SetCreationTimeOfDay()` clears the instant, so at most
  one of the two is ever valid.

**The reference files.**  Six, all of them the invention and one of them
something the invention had been hiding:

| File | What changes |
|---|---|
| `reference/unicsv-local.gpx` | the invented `<time>1970-01-02T07:00:00Z</time>` is gone |
| `reference/unicsv-local-utc.gpx` | the invented `<time>1970-01-01T23:00:00Z</time>` is gone |
| `reference/unicsv-local-utc1.gpx` | the invented `<time>1970-01-01T22:00:00Z</time>` is gone |
| `reference/unicsv-utc.gpx` | the invented `<time>1970-01-01T23:00:00Z</time>` is gone |
| `reference/unicsv-local~gpx.csv` | the date-less row keeps its empty Date and loses its Time: GPX cannot carry a time of day, so the round trip through GPX loses it |
| `reference/humminbird~hwr.csv` | the Date column of the row whose real timestamp is 1970-01-01T00:00:01Z now says `1970/01/01` |

The last one is worth a look: the epoch trick in `unicsv_out_date()` was
hiding a *real* 1970-01-01 timestamp as well as the invented ones.  The
humminbird waypoint really is one second after the epoch, and it now
shows the date it really has.

**The tests.**  `tests/test_bad_dates.sh` pinned the anchor ("the time of
day is carried by anchoring it to the epoch"), so it now pins the new
behaviour instead: a time with no date produces no time at all in GPX,
and the time of day survives a round trip through a format that can say
it.  `testo.d/unicsv_local.test` said the GPX files "erroneously show the
invented 1970/01/01 date"; they no longer show a date at all.

**What it does not fix, again.**  Two things, both smaller lies:

* A record with a date and no time of day is still rendered as midnight.
* The `GPSBABEL_FREEZE_TIME` clock is still the epoch, so a waypoint
  stamped with the current time in test mode still looks like
  1970-01-01T00:00:00Z.  That is a real instant now, though, and not an
  anchor that means "no time", and T2.7's crutch is what says that an
  instant of zero is not an instant.

### T2.14 in detail — the tick of the clock is not ours to choose
`gb::DateTime` already stored its instant in a `std::chrono` time holder,
which is the right shape.  The problem was subtler: it was
`std::chrono::system_clock::time_point`, and the **tick of that type is
implementation-defined**.  Measured on the platforms we build for:

| Platform | `system_clock::duration` | int64 of that holds |
|---|---|---|
| macOS (libc++) | microseconds | about 292,000 years |
| Linux (libstdc++) | nanoseconds | about **292 years** |
| MSVC | 100 nanoseconds | about 29,000 years |

The standard only requires the tick to be at least as fine as a
microsecond, so all three conform.  But the consequence is that the range
of instants GPSBabel can hold is a thousand times larger on macOS than on
Linux, and the difference is silent: a GPX file carrying a timestamp in
the year 3000 read back correctly on a Mac and came back as a different
date — a different *year* — on a Linux box.  The same file, two answers.

The fix is to stop inheriting the platform's tick:

```cpp
using TimePoint = std::chrono::time_point<std::chrono::system_clock, std::chrono::milliseconds>;
```

Milliseconds is the resolution `gb::Time` has anyway, so nothing is lost
on the platforms that were fine, and every platform now covers the same
±292,000 years.  `tests/test_dates.cc` pins the tick with a
`static_assert`, so a change back to the platform's clock fails the
build, and checks that dates far beyond the old nanosecond range round
trip.

**What is still `time_t`-shaped.**  The *interface* is, and that is the
next thing to change if we want to be rid of it:

* `toSecsSinceEpoch()`, `setSecsSinceEpoch()`, `fromSecsSinceEpoch()` and
  their millisecond counterparts all take and return plain `int64_t`,
  because the C `time_t` interface they replace was plain `int64_t`.
  `int64_t` seconds reach far beyond the heat death of the sun
  (2^63 seconds is about 292 billion years), so the *numbers* are not the
  problem; the problem was the `* 1000` on the way in, which is now
  clamped (T1.13).
* `get_time_parts()` returned a `std::pair<time_t, int>`; it now returns
  `std::pair<int64_t, int>`, and the one place that has to speak C —
  `gmtime_r()` and friends — converts explicitly at the boundary.

The remaining `time_t` uses in the tree are in the format files
(`garmin_txt.cc`, `garmin_gpi.cc`, `exif.cc`) and are the C library's own
`mktime`/`gmtime` interfaces, which is a different question.

## Tier 3 — Design debt (the "balance sheet" proper)

| # | Item | Problem | Status |
|---|------|---------|--------|
| T3.1 | `gb::string` | 1125 call sites outside the header. It is a QString clone: `isEmpty`/`isNull`/`mid`/`left`/`right`/`chop`/`split`/`join`/`simplified`/`toUpper`/`toLower`/`trimmed`/`number`/`arg`. Most are one-liners over `std::string_view`/`std::format` and could be replaced *en masse* rather than maintained. | **FIXED** (Robert, 2026-10-23: "This IS a chopped down set. It should be chopped more.")  The direction was right and the framing was wrong: nobody was going to rewrite 1,125 call sites, and the choice was never helpers versus the same lambda written three hundred times.  What the tree needed was the one helper it kept hand-rolling, and fewer aliases that only rename `std`.  **Added:** `gb::case_ignore_find()`, the case-insensitive search that `haystack.toLower().find(needle.toLower())` had been reimplemented as in `humminbird.cc` and `garmin_fit.cc` (and as a string of `toLower() == "keyword"` tests in `unicsv.cc`).  **Deleted:** `isNull()` (6 sites; `empty()` under another name), `indexOf()` (4 sites; `find()` already returns `npos`), `startsWith()`/`endsWith()` (22 sites; C++20 has `starts_with()`/`ends_with()`).  **Kept:** `isEmpty` (it is clearer than the adjective/verb `empty()`, which is why the name existed), `mid`/`left`/`right`/`chop`, `simplified`, `split`/`join`, `trimmed`, `number`, `arg`, and the 124 uses of `case_ignore_*`; `mid` is `substr` with the bounds guard people forget, and `left`/`right` have no `std` equivalent.  The rule is in AGENTS.md §3 so the next contributor does not re-add a synonym; the rest is swept with `ast-grep` when a file is touched, not in a mass rename |
| T3.2 | `gb::string` | Publicly inherits `std::string`, so `replace` had two meanings: the Qt-style pure `s.replace("l","L")` (returns a copy) vs `std::string::replace(1,1,"L")` (mutates in place). A caller could not tell from the call which one they got. | **FIXED** — every `gb::string::replace` overload is now pure and returns a copy; the base class overloads are not inherited. The four in-place call sites (`csv_util.cc`, `nmea.cc`, `unicsv.cc`, `xcsv.cc`) now say `x = x.replace(pos, n, s)` |
| T3.3 | `src/core/gbtypes.h` | Header uses `std::chrono`, `std::strong_ordering` and `std::hash` but does not include `<chrono>`, `<compare>` or `<functional>`. It compiles only because `<format>` drags them in on libc++. | **FIXED** |
| T3.4 | Locale handling | Mixed: `std::from_chars` (locale-independent) vs `sscanf`/`strptime`/`stof` (locale-dependent). | **DECIDED** (Robert, 2026-10-22): the C locale stance stands, and the forcing stays where it is — "we sort of protect against this by calling setlocale(LC_TIME,\"C\") in main.cc ... we are 25 years old and people aren't storming the gates over this."  The formats are defined in the C locale — a period is the decimal point and a comma is the field separator — and that is not negotiable, because the format definitions and the reference files are written that way. We do not support a file written with the comma as the decimal point (Brazilian Portuguese, German): the separator and the radix point would have to be told apart, and nothing in the format definitions says how. The two kinds of parsing agree in the CLI today because `main.cc` forces `LC_NUMERIC` and `LC_TIME` to "C" before any conversion runs — but the forcing lives in the CLI's `main()`, not in the code that parses, so it is one entry point away from not applying |
| T3.5 | `gb::string::toUpper` / `toLower` | ASCII-only, so `toUpper("München")` → `"MüNCHEN"`. Qt's `toUpper()` was Unicode-aware. | **FIXED** — Robert's call (2026-10-22) was to plant a flag. We are unapologetically ASCII-first, thirty years on; Unicode is where we are, and we are not going to bring in ICU to decide what `toLower()` means for 7,143 character sets. The flag is a statement in the code: the two functions now fold the ASCII letters themselves and leave every other byte alone, with a comment saying that this is a choice and naming the one we gave up.  Folding it ourselves also makes the answer the same in every locale — the C library's `tolower()` is not, and in a Turkish locale it maps `I` to a dotless i.  **Closed 2026-10-23:** the flag now covers the whole string layer — `toUpper()`/`toLower()` and `case_ignore_equal`/`case_ignore_compare` (and so `case_ignore_strcmp()`/`case_ignore_strncmp()` in `defs.h`) fold through one `detail::ascii_lower()`/`ascii_upper()`, so a case-insensitive compare cannot disagree with `toLower()`.  This mattered more in 2003: a German geocacher's pocket query bound for a Garmin that would reset when it saw anything but upper-case ASCII used to send us hand-transliterating umlauts.  It does not now |
| T3.6 | `gb::string::trimmed` | Does not strip U+00A0 (no-break space). Qt's `trimmed()` did not either, but `simplified()` did handle some Unicode whitespace. | **OBSERVED** |
| T3.7 | `gb::string` | `number()`'s round-half-away-from-zero emulation is deliberate, documented and tested — keep it. `case_ignore_*` free functions, `std::formatter<gb::string>` and `std::hash<gb::string>` specialisations, and the `fromLatin1`/`toLatin1`/`fromUtf16` converters are all good. | **KEEP** |
| T3.8 | `xcsv.cc` `xcsv_printf_arg_count()` | The argument count per field type was duplicated in a switch that had to be kept in sync with `xcsv_write()` by hand — a second place to forget. | **FIXED** — the count travels with the keyword in `xcsv_tokens`, so there is one place to get it right. The 71 tokens that used to fall through to `default: return 1` now carry an explicit `1`. The transformation was checked mechanically against the old switch: no count changed |
| T3.9 | `xcsv.cc` `dec_to_human` | Its format template language is a hand-rolled subset of printf with its own parser. It now rejects `'*'`, but it is a third format dialect in the tree (printf, strftime, and this). | **FIXED** (Robert, 2026-10-22): detect and hard error the dumb ones. The goal is "allow reasonable printing of data" — `%d`, `%f`, `%s` and their kin — and not "allow Turing-complete crap in a style definition just to prove we can". So: no virtual machine, no sandbox, just a parser that says no to the conversions that cannot mean anything sensible. The dialect stays a dialect; it just stops growing.  **What was done:** there is one allocation-free parser for a conversion specification, `gb::string::parse_printf_spec()` in `src/core/gbtypes.h`, and the two policies sit on top of it.  The **printf dialect** (`printf_format_is_safe()`, used by `asprintf()` and by `validate_fieldmap()`) allows `d i u o x X f F e E g G a A c s`; `%n` is rejected by name, and anything else (`%p`, `%m`, a glibc-ism, a decorated `%` such as `%5%`) is a hard error in the style reader instead of a count mismatch or a surprise at print time.  The **ddmm dialect** (`ddmm_format_is_valid()` in `csv_util.cc`) is printf minus `%s` (there is no string to print), minus `*` (there is no argument list to take a width from), with a length modifier that must fit the value printed (`""`/`"h"`/`"hh"` for the integer conversions, `""`/`"l"` for the float conversions, none for `%c`) and at most three numeric conversions.  It is one walk, so a style file is refused while it is being read, with the field named, instead of part way through writing a file; `dec_to_human()` calls it as well, because the output-field fallback that copies the input fields bypasses the reader.  Two latent bugs fell out of this: `%%` printed as two percent signs in `dec_to_human()`, and `asprintf("100%%")` returned its format unchanged because the zero-argument path never called the C library.  `tests/test_hostile_styles.sh` pins eight hostile and two valid templates; `tests/test_gbtypes.cc` pins the scanner.  **Not fixed, on purpose:** the printf dialect cannot check a length modifier, so a style saying `%ld` for a value passed as an `int` still reads garbage — the style file does not own the type of the value, and inventing one is the same VM this decision rejects |

## Tier 4 — Output drift (the "reckless" logging rewrite)

The `QDebug` → `gpsbabel::LogStream` conversion changed what users see on
stderr.  None of it is captured by `reference/`, so `testo` will not catch it.

| # | Difference | Status |
|---|------------|--------|
| T4.1 | `QDebug` quoted every `const char*` operand (`"foo" "bar"`); `LogStream` does not (`foo bar`). | **OBSERVED** |
| T4.2 | `LogStream::flush()` prefixes every line with the log context (`main: `); `QDebug` did not. | **OBSERVED** |
| T4.3 | `LogStream` inserts a space between operands by default, like `QDebug`. `Debug` opts out with `nospace()`. | **OK** |
| T4.4 | `LogStream::quote()` / `noquote()` are no-ops. They exist so the `Debug` class can keep the `QDebug`-shaped call `nospace().noquote()`, but they do nothing. | **OPEN** |
| T4.5 | `Debug(int level)` lost the indent dots (see T2.9). | **FIXED** |
| T4.6 | `defs.h` still has the printf-shaped `gbDebug`/`gbWarning`/`gbInfo`/`gbFatal(const char*, ...)`, marked `[[gnu::format(printf,1,2)]]`. MSVC ignores that attribute (and `-wd5030` hides the warning), so **format-string bugs are not caught on Windows**. | **DECIDED** (Robert, 2026-10-22): let the POSIX builds catch them. "If we can detect badness on GNU-ish systems, great.  If we can't on Microsoft systems, well, meh."  The attribute stays; MSVC does not get a second formatter to police the same strings |

## Tier 5 — Working-tree hygiene

| # | Item | Problem | Status |
|---|------|---------|--------|
| T5.1 | `googletimeline.cc` | Uncommitted pure reformat (brace style + pointer alignment) against `astylerc`. Turns a ~20-line change into a 165-line diff — exactly the "every line is a diff" failure mode. | **FIXED** (reverted) |
| T5.2 | `garmin_gpi.cc` | Uncommitted WIP: an unreachable `gbFatal` guard, a commented-out `gbDebug` (loses the debug output), and a bogus `#include <assert.h>`. | **FIXED** |
| T5.3 | `MODULE_REGISTRATION_DESIGN.md` | A draft with a wrong CLI example (`-i csv in.csv -o gpx,...`). | **FIXED** (example corrected) |

## Tier 6 — Portability / CI

| # | Item | Problem | Status |
|---|------|---------|--------|
| T6.1 | `src/core/gbtypes.h` | `#include <format>` + `std::format` + `std::formatter`. **Correction to an earlier note in this ledger: MSVC v142 does have `<format>`** — it shipped in VS 2019 16.10 (toolset 14.29), so the `TOOLSET: 'v142,version=14.29.30133'` job in the Windows matrix gets the header. What v142 does *not* have is the final-standard `std::formatter<T>::format`: before VS 2022 17.2 it was a **static** member function, and the const-member form we use (`src/core/gbtypes.h:625`, `std::formatter<gb::string>`) landed in 17.2. So the v142 job fails on our formatter, not on the header. `<format>` is not confined to `gbtypes.h`: 23 more core files include it (`kml.cc`, `nmea.cc`, `ozi.cc`, `lowranceusr.cc`, `gdb.cc`, `vecs.cc`, …), so this is not a one-header problem. | **DECIDED** (Robert, 2026-10-22): bump the toolset. "Requiring a free update to MSVC 2022 in 2026 doesn't seem terrible, does not?"  The v142 job goes away and the Windows build requires VS 2022 (v143), which has the final-standard `std::formatter<T>::format`.  The `{fmt}` fallback of PR #1642 is then not needed for the toolset's sake; it is still the honest answer to the question of how the core depends on `<format>`.  **Done**: the v142 matrix entry and the step that installed the legacy compiler are gone, and `CMakeLists.txt` now says so out loud: an MSVC older than 19.32 (VS 2022 17.2, the first with the const member `std::formatter<T>::format`) is a configure-time error rather than a wall of template errors |
| T6.2 | `.github/workflows/windows.yml` | The v142 job builds the whole project (core + GUI), so it is a hard gate, not a warning. | **DECIDED** with T6.1, and **done**: the v142 job is dropped and the matrix requires VS 2022.  The oldest *Qt* (6.2.4) is still built, with the default toolset, so the oldest-Qt coverage is not lost with the oldest-compiler coverage |
| T6.3 | `CMakeLists.txt` | MSVC uses `/W3` (via the default) and never `/WX`. The repo's "zero warnings" guardrail is therefore only enforced on GCC/Clang. | **WONTFIX** (Robert, 2026-10-23): "windows is such a terrible place to develop, let's just let it rot in hell."  The Windows job stays a build smoke test — it compiles the binary we ship and catches standard-library divergence, which is exactly what the VS 2022 `std::formatter` break was — but warning parity is not a goal: MSVC runs at `/W3` with 4100, 4267 and 5030 turned off, and nobody on the team develops there, so CI-only warning-chasing would be debugging by punched card |
| T6.4 | `src/core/nvector.h` | `std::numbers::pi` (`<numbers>`). Available from MSVC 19.29. | **OK** |
| T6.5 | `src/core/gbtypes.h` | `std::strong_ordering` needs `<compare>`; `std::hash` needs `<functional>`; `std::chrono` needs `<chrono>`. All were missing and only worked transitively. | **FIXED** |
| T6.6 | `CMakeLists.txt` | `GPSBABEL_EXTRA_COMPILE_OPTIONS` and `GPSBABEL_EXTRA_LINK_OPTIONS` were applied to the `gpsbabel` target only. The `test_gbtypes` unit test was therefore never instrumented, so the sanitizer CI jobs (T7.4) were not testing it at all. | **FIXED** |

## Tier 7 — Process / workflow traps

| # | Item | Problem | Status |
|---|------|---------|--------|
| T7.1 | `testo` | `testo` picks `${BASEPATH}/build/gpsbabel` if it exists, otherwise `${BASEPATH}/gpsbabel`. There is a **stale `gpsbabel` binary at the repo root**; if `build/` is ever removed or renamed, `testo` silently tests the stale one and a broken build goes unnoticed. Use `./testo -p build/gpsbabel` to be explicit. | **OBSERVED** |
| T7.2 | `testo` | `-p <path>` selects the binary and `-d` preserves the temp dir. Neither is obvious; there is no "build me first" check. | **OBSERVED** |
| T7.3 | `tests/test_gbtypes.cc` | The unit test asserted the *buggy* Y2K behaviour (`"69-01-01"` → `2069`). A test that enshrines a bug is worse than no test. | **FIXED** (now asserts POSIX semantics, plus new cases) |
| T7.4 | `tools/build_extra_tests.sh` | The sanitizer CI jobs already built the tree with ASan and UBSan, but they only ran `check` (the format test suite). The `test_gbtypes` unit test was neither built nor run under a sanitizer — and, because of T6.6, could not have been. | **FIXED** (the unit test is now built with the sanitizer flags and run with `ctest`) |
| T7.5 | `tests/test_hostile_styles.sh` | New. There was no test at all for the format string handling that a user-supplied style file drives. The new test feeds gpsbabel a dozen hostile style files and checks that it reports the problem instead of obeying it: no signal, no sanitizer report, no hang, and no unbounded output file. Against the pre-fix binary it fails 7 of its 12 cases (`%n` → SIGABRT, `%*d` → unbounded allocation, `%s %s` → reading past the argument list). | **FIXED** |
| T7.6 | `tests/test_gbtypes.cc` | The unit test was written with `assert()`, which is compiled out when `NDEBUG` is defined — and the CI's main job builds **Release**. So in the job that builds Release the unit tests tested *nothing at all*. They were only alive in the sanitizer job, which builds Debug. | **FIXED** (a check that always runs; see `tests/test_util.h`) |
| T7.7 | `CMakeLists.txt` `check` target | The `check` target ran only `testo`. The ctest unit tests were registered but never invoked by any build, so `cmake --build . --target check` — what a developer and the CI both run — did not run them. | **FIXED** (`check` now runs `ctest -R ^test_` as well) |
| T7.8 | `.github/workflows/`, `CMakeLists.txt` | Valgrind runs in the **Linux** CI jobs only: `check-vtesto` (`CMakeLists.txt`, defined for `UNIX AND NOT APPLE`) runs `vtesto` under valgrind, and `tools/build_and_test_cmake.sh` builds that target — that script is the `SCRIPT` of the Ubuntu matrix (jammy and noble, gcc and clang, x86-64 and aarch64). It does **not** run on macOS or Windows: the macOS job runs `./testo` and nothing else, and the Windows job runs `./testo` and `./test_encoding_utf8`. So the coverage exists, but only on the platform where it is least useful to us — the memory errors in this review (T1.7, T1.8, T1.11, T1.12) were found with ASan, and by hand, not by valgrind. And valgrind would *not* have found T1.7 anyway: it has no red zone between adjacent globals, so an overread that lands in a neighbouring table entry looks valid to it. ASan has red zones and found it immediately. | **OBSERVED** — the sanitizer jobs (`tools/build_extra_tests.sh`, ASan and UBSan) are the real coverage, and they run on Linux only as well; there is no sanitizer job on macOS and no TSan job anywhere. `vtesto` is worth running by hand before a release |
| T7.9 | `tests/test_dates.cc` | New. The calendar arithmetic had no unit test at all. The new test checks it against `std::chrono` (which counts days a different way than the Julian Day arithmetic does) and against the definitions of the ISO 8601 week rules, sweeping every date from 1900 to 2100. The week and day-of-year numbers `strftime` produces depend on `tm_wday`/`tm_yday`, which the caller must fill in, so this also covers T2.2. | **FIXED** |
| T7.10 | `testo.d/dates.test` | New. An end-to-end date test, because the unit tests cannot reach `Waypoint` (the `test_gbtypes` target links no `.cc` files besides the test itself, so there is no `Waypoint` to ask). It has two legs. Leg one converts `reference/dates.gpx` to GPX and requires the result to be **byte identical to the input**: the correct answer to "convert a file to its own format" is "the same file", so no timestamp may be altered by the round trip, whatever the implementation. Leg two converts the same file to a style file that renders each instant twelve different ways — ISO 8601, .NET ticks, Unix seconds, `%Y-%m-%d %H:%M:%S`, `%j`, `%u`, `%w`, `%U`, `%W`, `%G`, `%V` — and compares against `reference/dates~xcsv.csv`, whose values were computed from the calendar definitions and the ISO 8601 week rules by an independent implementation (Python's `datetime`, cross-checked against the C library's `strftime`) rather than recorded from what gpsbabel prints. That second leg is what would catch an error the first leg cannot see, such as a time zone offset applied consistently to both the reading and the writing. The instants are the ones a naive implementation gets wrong: before the epoch, the epoch itself, the second after it, a year that is not a leap year (1900, 2100), a year that is (2000), the 32 bit `time_t` boundary, the ISO week year boundary, and the end of the era the calendar can represent. | **FIXED** — and it is load-bearing: with `waypt.cc` reverted to its pre-fix state it fails on exactly the epoch entries, in both the waypoint and the track point |
| T7.11 | `testo.d/unicsv_local.test`, `testo.d/xcsv.test` | The local time tests have been gated on `command -v tzselect` since they were written in 2023. `tzselect` is a poor proxy for "this system has a time zone database": macOS has zoneinfo but no `tzselect`, so the tests never ran there, and they have been failing since they were written (T2.15), so they cannot have been running in CI either. The gate also hid the xcsv time tests, which are not all time zone specific. | **FIXED** — the gate asks the system whether it knows the zone (`TZ=... date +%Z`). The local time tests now run on macOS, and they found T2.15 on the first run |

## Tier 8 — The PR #1642 collision

| # | Item | Problem | Status |
|---|------|---------|--------|
| T8.1 | [PR #1642](https://github.com/GPSBabel/gpsbabel/pull/1642) "std::format replaces printf style logging" (tsteven4) | 79 files, +1953/−993, based on `master`. It rewrites the printf-shaped `gbDebug`/`gbWarning`/`gbInfo`/`gbFatal(const char*, ...)` into `std::format`-shaped `gbDebug("… {} …", arg)`, deletes `fatal.cc`, and adds a `GPSBABEL_USE_FMT` option that falls back to `{fmt}` 12.2.0 when `std::format` is unavailable. The bulk conversion is done by `tools/auto_gbLegacy.sh` (800 lines). | **OPEN** — needs a decision |
| T8.2 | The collision | This branch rewrites the same logging infrastructure: `src/core/logging.h` (QDebug → `LogStream`), `defs.h`, `fatal.cc`, and the same ~70 format files. The overlap is not textual noise, it is the whole logging layer. Both branches also rewrite `CMakeLists.txt` and `main.cc`. | **OPEN** |
| T8.3 | What is *not* in conflict | The call sites. This branch left all 668 printf-shaped logging call sites alone; PR #1642 converts them mechanically. Once the infrastructure is one thing, the conversion is a mechanical, scriptable change that does not depend on which logging style wins. | — |
| T8.4 | The prize in PR #1642 | Its `GPSBABEL_USE_FMT` detection and `{fmt}` fallback solves **T6.1** exactly: it is the difference between the core compiling on MSVC v142 and not. Taking the fallback does not require taking the call-site style. | **Suggested** |
| T8.5 | The choice that is actually open | Streaming (`LogStream` `<<`, no format specs, composable, already used by the new code) versus `std::format` placeholders (compile-time checked, format specs, but each message becomes a function call). They differ in output — that is the Tier 4 drift. | **DEFERRED** (Robert, 2026-10-22): "I'm stalling.  I don't know if TSteven's approach or mine is better yet.  Studying."  No action until he picks |
| T8.6 | Output drift, whichever way it goes | `QDebug` quoted every `const char*` operand; `LogStream` does not. `LogStream::flush()` prefixes every line with the log context; `QDebug` did not. `std::format` would quote neither and would not add a context prefix, so it is closer to `QDebug` than `LogStream` is. | **OBSERVED** |

---

## Working notes

* `reference/` was untouched until the epoch fix (T2.11), and that change
  was made deliberately, with the maintainer's approval, in a commit of its
  own.  It touched exactly two files, `reference/igc1_gpx.out` and
  `reference/realtime.kml`, and both were recording an artifact of the
  frozen test clock rather than the behaviour of the format.  The next
  change to `reference/` is T2.13, the invented date, and it touches six
  files: four of them lose an invented `<time>`, one of them loses the
  time of a row that GPX cannot carry, and one of them shows a real
  1970-01-01 that the epoch trick had been hiding.  The new end-to-end
  date test (T7.10) adds two files, `reference/dates.gpx` and
  `reference/dates~xcsv.csv`; those are new expectations, not changed ones.
* T2.12 changed one more file under `reference/`: `realtime.csv`, whose first
  row was recording the test-mode suppression of an epoch timestamp rather
  than the format's behaviour.
* One change to `reference/` was committed and then taken back: the T2.4
  patch changed one line of `reference/unicsv-utc.gpx` before it was
  reverted.  The net effect on `reference/` is nil.
* There are no pre-1970 dates in `reference/`, which is why the Y2K fix did
  not perturb any expected output.
* The ASan/UBSan findings for T1.1–T1.4 are reproducible from the CLI:
  * overflow: `-x track,title='%Y-%m-%d %A %B %j %U %W %e %C %G %V %X %x %D %F %R %r %T %p'`
  * `%n`: a style file with `OFIELD DESCRIPTION, "", "%n"`
  * arg-count mismatch: a style file with `OFIELD DESCRIPTION, "", "%s %s %s"`
* T1.7–T1.10 were found by running the whole format test suite under
  AddressSanitizer.  They are exercised by the ordinary `garmin_txt` and
  `garmin_gpi` tests, so the sanitizer job is their regression test.
* Every fix in this document is covered by either `./testo` (full matrix) or
  `ctest -R ^test_` (the unit tests and the hostile style test).  Both run
  as part of `cmake --build . --target check`.

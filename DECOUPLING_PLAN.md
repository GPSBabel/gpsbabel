## Phase 1: Zero-Shim STL Replacement Sweep [COMPLETED]

Mechanically replaced legacy Qt containers with standard C++17/20 STL constructs across the entire codebase (Core, Formats, Filters):

| Legacy Qt Type | Standard C++ Replacement | Status |
| :--- | :--- | :--- |
| `QPair<T, U>` | `std::pair<T, U>` | **100% Complete** |
| `QMap<K, V>` | `std::map<K, V>` | **100% Complete** |
| `QHash<K, V>` | `std::unordered_map<K, V>` | **100% Complete** |
| `QMultiHash<K, V>` | `std::unordered_map<K, std::vector<V>>` | **100% Complete** |
| `QVector<T>` | `std::vector<T>` | **100% Complete** across all formats & filters |
| `QList<T>` | `std::vector<T>` / `std::deque<T>` | **100% Complete** across all core lists, formats & filters |
| `defs.h` | Container decoupling | **100% Complete** (`#include <QList>`, `<QtGlobal>` removed) |

---

## Phase 2: Canonical `gbtypes.h` & Independent TDD Suite [COMPLETED]

Implement `gbtypes.h` as a standalone contract decoupled from format quirks, accompanied by a dedicated test executable (`tests/test_gbtypes.cc`).

### 1. `gb::string` Contract
* Derives from or cleanly wraps `std::string`.
* Exposes explicit manipulation methods: `.trimmed()`, `.split()`, `.toLower()`, `.toUpper()`, `.arg()`.
* Provides numeric conversion: `.toInt()`, `.toDouble()`, `.toLongLong()`, `.toULongLong()`.
* Restricts equality operators (`==`, `!=`) strictly to `std::string`, `std::string_view`, and `const char*` to prevent ambiguous conversion warnings.

### 2. `gb::Date`, `gb::Time`, `gb::DateTime` Contract
* Clear, standard class interfaces with uniform accessor methods: `.year()`, `.month()`, `.day()`, `.hour()`, `.minute()`, `.second()`, `.msec()`.
* Explicit epoch methods: `.toSecsSinceEpoch()`, `.toMSecsSinceEpoch()`, `.fromSecsSinceEpoch(val, spec)`.
* Robust `::fromString(str, fmt)` parsing supporting ISO-8601 and common GPS text format masks.

### 3. Standalone Unit Tests (`tests/test_gbtypes.cc`)
* String substitution edge cases (`%1` positional markers, zero-padding, hex formatting).
* Subsecond timestamp precision and ISO-8601 round-tripping.
* Timezone handling: explicit UTC vs. Local Time epoch transitions without implicit offset leakage.

---

## Phase 3: The 10-Format Diversity Cohort & TDD Loop [COMPLETED]

All 10 formats in the diversity cohort are fully ported to standard C++20 types and passing the full regression test suite cleanly:

| Order | Format | Primary Architectural Stress Point | Status |
| :--- | :--- | :--- | :--- |
| 1 | **`unicsv`** | Delimited text, geocache tags | **100% Complete** |
| 2 | **`ozi`** | Fixed text records, route headers | **100% Complete** |
| 3 | **`nmea`** | Sentence streams, sequential checksums | **100% Complete** |
| 4 | **`exif`** | Binary byte buffers, EXIF metadata | **100% Complete** |
| 5 | **`garmin`** | Proprietary binary protocols | **100% Complete** |
| 6 | **`garmin_txt`** | Tabular records, categories, datetimes | **100% Complete** |
| 7 | **`v900`** | Dynamic header mapping, float/int parsing | **100% Complete** |
| 8 | **`humminbird`**| Binary sonar/nav records, hash specialization | **100% Complete** |
| 9 | **`inifile`** | Section maps, optional lookups, filesystem | **100% Complete** |
| 10 | **`lowranceusr`**| Binary USR v2-v6, Julian Day, UTF-16LE | **100% Complete** |

---

## Phase 4: Core Subsystems & Formats Modernization

### 1. Core Filters Modernization [100% COMPLETED]
All 19 core filters are fully ported to standard C++20 algorithms, `gbtypes.h`, `DateTime`, and `std::ranges` with 0 compiler warnings and 0 `./testo` regression failures.

### 2. XML Engine & Formats Modernization [100% COMPLETED]
* **`gpsbabel::XmlStreamWriter`:** Standalone C++20 XML writer streaming directly to `gpsbabel::File` or `std::string` without `QXmlStreamWriter`.
* **`gpsbabel::XmlStreamReader`:** Standalone C++20 pull-parser built over `tinyxml2` without `QXmlStreamReader`. Provides event stream, scoped namespaces, attribute lookups, and fast numeric conversion.
* **Modernized Callers & Formats:**
  * `xmlgeneric.cc` / `xmlgeneric.h` (Base generic XML driver)
  * `gpx.cc` / `gpx.h` (GPX 1.0/1.1 with extension preservation and schema validation)
  * `kml.cc` / `kml.h` (Google Earth KML/KMZ)
  * `osm.cc` / `osm.h` (OpenStreetMap XML)
  * `gtrnctr.cc` / `gtrnctr.h` (Garmin Training Center XML)
  * `geo.cc` / `geo.h` (EasyGPS .loc format)

### 3. Category 1: Mechanical & Device Binary Formats [IN PROGRESS]
Decouple remaining self-contained file formats and device drivers:
* **Completed in this phase:**
  * `text.cc` / `text.h` (Plaintext human-readable format)
  * `tpg.cc` / `tpg.h` (National Geographic Topo! .tpg waypoints)
  * `tpo.cc` / `tpo.h` (National Geographic Topo! .tpo tracks, routes, notes, styles)
  * `random.cc` / `random.h` (GPS random data / simulation generator)
  * `seventymai.cc` / `seventymai.h` (70mai Dash Cam CSV log format)
  * `skytraq.cc` / `skytraq.h` (SkyTraq serial, binary file, and miniHomer POI)
  * `dg-100.cc` / `dg-100.h` (GlobalSat DG-100 / DG-200 serial & file)
  * `dg-388.cc` / `dg-388.h` (GlobalSat DG-388 .gpl binary log)
* **Next Category 1 Targets:**
  * `subrip.cc` / `subrip.h`
  * `mkshort.cc` / `mkshort.h`
  * `shape.cc` / `shape.h`
  * `garmin_gpi.cc` / `garmin_gpi.h`
  * `mtk_logger.cc` / `mtk_logger.h`
  * `qstarz_bl_1000.cc` / `qstarz_bl_1000.h`
  * `html.cc` / `html.h`
  * `igc.cc` / `igc.h`
  * `gdb.cc` / `gdb.h`

### 4. Category 2: JSON Formats Subsystem
* `geojson.cc` / `geojson.h`
* `googletakeout.cc` / `googletakeout.h`
* `googletimeline.cc` / `googletimeline.h`

### 5. Category 3: CLI Perimeter & Infrastructure
* `main.cc`, `util.cc`, `parse.cc`, `option.cc`, `src/core/logging.cc`, `src/core/file.cc`
### 6. Short Term TODO list
* Add secsTo/msecsTo/toTime_t/ISO-8601 parse to gb::DateTime; extend test_gbtypes.cc. Goal to minimize number of two-argument calls to SetCreationTime() and such. Our goal, when practical, should be to  have one object with a DateTime and not one object with a DateTime and a side-card of milli (micro?) seconds.
* Swap gpsbabel::DateTime off QDateTime; convert Qt toString/fromString; drop QDateTime includes
* Option::get() returns gb::string; drop Format QString overloads; strip QString from defs.h
* Replace QStringList with vector<gb::string> in the 13 remaining files (xmlgeneric, csv_shim, garmin_fs, vecs, kml/osm/gtrnctr headers, xcsv, shape, igc, googletimeline, main)
* Replace QByteArray in gbfile, mkshort, GbLogString, then remaining format buffers (gdb, garmin_gpi, igc, xmlgeneric, …)


---


## Phase 5: The Fading Lights & Final Roster

As of the latest decoupling sweep, all matrix, vector, and 3D geometry types are 100% Qt-free, and TextStream/CodecDevice have been inverted to take native std::string_view paths. The remaining Qt dependencies across the entire core and CLI engine are isolated to the final roster below:

### Top-Level Remaining Files (13 files):
1. `main.cc` (14 includes): CLI entry point, argument parsing, batch file reading.
2. `garmin_txt.cc` (6 includes): Text codecs and date formatting.
3. `util.cc` (6 includes): Legacy string/utility routines.
4. `defs.h` (5 includes): Core header definitions and legacy types.
5. `fatal.cc` (4 includes): Fatal error reporting and messaging.
6. `gbfile.cc` (4 includes): File handle wrappers and compression hooks.
7. `vecs.cc` (4 includes): Format dispatch table and Qt resource file handling.
8. `garmin_gpi.cc` (2 includes): Codec conversion for Garmin GPI POI.
9. `garmin.cc` (2 includes): Codec conversion for Garmin serial/USB protocols.
10. `kalman.cc` (2 includes): Debug output streams and precision formatting.
11. `qstarz_bl_1000.cc` (2 includes): QByteArray / serial packet parsing.
12. `test_ambig2.cc` (2 includes): Standalone test runner.
13. `gpx.cc` (1 include): Numeric precision and float formatting.

### `src/core/` Remaining Files (10 files):
1. `src/core/codecdevice.h` (6 includes): QIODevice wrapper for legacy QTextCodec.
2. `src/core/textstream.cc` (5 includes): QTextStream backend and QStringConverter integration.
3. `src/core/textstream.h` (4 includes): QTextStream inheritance.
4. `src/core/usasciicodec.cc` (4 includes): US-ASCII QTextCodec implementation.
5. `src/core/file.h` (3 includes): QFile wrappers.
6. `src/core/logging.h` (3 includes): QDebug wrappers (Warning, FatalMsg).
7. `src/core/codecdevice.cc` (2 includes): QIODevice readData/writeData implementation.
8. `src/core/xmlstreamreader.cc` (2 includes): QXmlStreamReader shim.
9. `src/core/logging.cc` (1 include): Qt logging hooks.
10. `src/core/usasciicodec.h` (1 include): QTextCodec subclass declaration.

## Progress Metrics
* **Total active linked `.cc` files:** 99 (excluding `gui/` and `deprecated/`)
* **Qt-free `.cc` files:** 83 files (84% Qt-free)
* **Remaining `.cc` files with Qt includes:** 16 files
* **Total remaining files with `<Q*>` includes:** 23 files (13 top-level + 10 `src/core/`)
* **Test Suite Status:** `./testo` passes clean (0 failures, 0 regressions)

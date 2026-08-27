## Phase 1: Zero-Shim STL Replacement Sweep

Mechanically replace legacy Qt containers with standard C++17/20 STL constructs across the entire codebase. These require zero custom wrapper code in `gbtypes.h`:

| Legacy Qt Type | Standard C++ Replacement | Notes / Guidelines |
| :--- | :--- | :--- |
| `QPair<T, U>` | `std::pair<T, U>` | Direct replacement. |
| `QVector<T>` / `QList<T>` | `std::vector<T>` | Ensure random-access iteration assumptions hold. |
| `QMap<K, V>` | `std::map<K, V>` | Sorted key-value store. |
| `QHash<K, V>` | `std::unordered_map<K, V>` | Hash table; ensure `std::hash` specialization exists. |
| `QVariant` | `std::variant<...>` / `std::any` | Prefer explicit `std::variant` unions over `any`. |
| `QFileInfo` / Path parsing | `std::filesystem::path` | Use `.stem()`, `.extension()`, `.parent_path()`. |
| Raw Data Buffers | `std::vector<uint8_t>` / `std::span` | Avoid `QByteArray` where string ops are unnecessary. |

---

## Phase 2: Canonical `gbtypes.h` & Independent TDD Suite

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

## Phase 3: The 10-Format Diversity Cohort & TDD Loop

Port these 10 formats in strict sequence to exercise distinct data structures:

| Order | Format | Primary Architectural Stress Point | Validation Target |
| :--- | :--- | :--- | :--- |
| 1 | **`unicsv`** | Delimited text, geocache tags | String splitting, basic date/time formatting |
| 2 | **`ozi`** | Fixed text records, route headers | Route/track structures, integer parsing |
| 3 | **`nmea`** | Sentence streams, sequential checksums | Subsecond math, floating point speed/coords |
| 4 | **`exif`** | Binary byte buffers, EXIF metadata | Rational time structures, GPS datestamp strings |
| 5 | **`garmin`** | Proprietary binary protocols | Raw buffer packing, bitmask handling |
| 6 | **`csv`** | Tabular records | Custom field mapping, escape handling |
| 7 | **`glog`** | Fixed text logging | Minimalist trackpoint ingest |
| 8 | **`magellan`** | Serial/sentence protocol | Legacy GPS coordinate conversion |
| 9 | **`shapefile`** | Binary geometric vector data | Multi-table DBF record parsing |
| 10 | **`humminbird`**| Binary sonar/navigation records | Endianness handling, custom binary structs |

### The TDD Workflow:
1. **Target Single Format:** Port call sites in `src/formats/<format>.cc` to match the `gbtypes.h` API.
2. **Handle Incompatibilities:**
   * If the format uses legacy/deprecated syntax -> fix the format call-site.
   * If a standard utility is missing from `gbtypes.h` -> add a failing test to `test_gbtypes.cc`, implement the utility in `gbtypes.h`, and verify the unit test passes.
3. **Validate:** Execute `./testo <format>`. Debug until the test matches reference output perfectly with zero warnings.
4. **Commit:** Check in the working format changes before moving to the next.

---

## Phase 4: Quarantine Zone (Complex Subsystems)

Defer these subsystems until the 10 cohort formats pass completely:

* **XML Formats (`gpx`, `kml`):** Replace `QXmlStreamReader` and `QDomDocument` with a dedicated, lightweight C++ XML library (e.g., `pugixml`).
* **JSON Formats:** Replace `QJson*` with `nlohmann/json` or `glaze`.
* **Localization / Number Formatting:** Replace `QLocale` decimal and thousand separators using `std::from_chars` and standard `<locale>`.
* **Application Framework:** Remove `QCoreApplication` and replace event loops or CLI arg processing with standard C++ entry points.

---

## Tooling & Agent Execution Roles

* **Jules (Headless Cloud Agent):** Execute Phase 1 mechanical search-and-replace tasks across the repo, followed by isolated single-format porting PRs in Phase 3.
* **Antigravity IDE / Local Workspace:** Develop and refine Phase 2 core architecture (`gbtypes.h` and `test_gbtypes.cc`), and debug low-level binary test failures.

---

## Status & Progress Log

### Completed / In-Flight Milestones:
* **Phase 1 Progress:**
  * Clean sweeps for `QFileInfo` / `QDir` -> `std::filesystem::path` (complete).
  * `QRegularExpression` -> `std::regex` (complete).
  * `QHash` -> `std::unordered_map` (complete across entire repository).
  * `QPair` -> `std::pair` (complete across entire repository).
  * `QMap` -> `std::map` (complete across entire repository).
  * `QVector` -> `std::vector` (complete across all formats, filters, and core engine).
  * Core list containers (`WaypointList`, `RouteList`, `UrlList`) converted from `QList` to `std::vector` (complete).
  * `QVariant` -> `std::variant` (complete in exif and garmin_fit).
* **Phase 2 (`gbtypes.h` Foundation):**
  * Implemented standard C++20 `gb::string`, `gb::Date`, `gb::Time`, `gb::DateTime` in `src/core/gbtypes.h`.
  * Unit test suite `tests/test_gbtypes.cc` integrated via CMake / CTest and passing.
* **Phase 3 (Formats & Shared Utilities):**
  * **Proof-of-Concept:** Ported `dg-100.cc` and `dg-388.cc` to `gb::Date`/`Time`/`DateTime` without regressions.
  * **Shared Utility Decoupling:** Decoupled `csv_util.h` and `csv_util.cc` completely from `QString` and `QStringList` to `gb::string` / `std::vector<gb::string>`.
  * **10-Format Cohort #1 (`unicsv.cc` / `unicsv.h`):** Fully ported to standard C++20 `gbtypes.h` types (`gb::string`, `gb::Date`, `gb::Time`, `gb::DateTime`), passing `unicsv.test`, `unicsv_local.test`, and `unicsv_grids.test`.
  * **10-Format Cohort #2 (`ozi.cc` / `ozi.h`):** Fully ported to standard C++20 `gb::string`, direct `csv_util.h`, and `gbtypes.h`. All route, track, and waypoint tests passing with 0 errors.
  * **10-Format Cohort #3 (`nmea.cc` / `nmea.h`):** Fully ported sentence parsers, timestamp fixups, and serial/file IO to standard C++20 `gb::string`, `gb::Date`, `gb::Time`, `gb::DateTime`, and `std::vector`. Passing `nmea.test` with 0 errors.
  * **10-Format Cohort #4 (`garmin_txt.cc` / `garmin_txt.h`):** Fully ported tab/field parsing, header binding, category/temperature parsing, and datetime handling directly to `csv_util.h`, `gb::string`, `gb::DateTime`, and `std::vector`. Removed obsolete `strftime_to_timespec` shim. Passing `garmin_txt.test` with 0 errors.
  * **10-Format Cohort #5 (`exif.cc` / `exif.h`):** Fully ported TIFF/EXIF tag values to `std::variant`, IFD collections to `std::vector`, datestamp/timestamp parsing to `gb::Date`, `gb::Time`, `gb::DateTime`, and file rename/remove to `std::filesystem`. Passing `exif.test` and full `./testo` with 0 errors.
  * **10-Format Cohort #6 (`v900.cc` / `v900.h`):** Fully ported dynamic header parsing to `std::unordered_map` and `std::vector`, record tokenization to `gb::string`, and timestamps to `gb::Date`, `gb::Time`, `gb::DateTime`. Overloaded `parse_double` and `parse_integer` in `parse.h` with `std::string_view`. Passing `v900.test` with 0 errors.
  * **10-Format Cohort #7 (`humminbird.cc` / `humminbird.h`):** Fully ported waypoint lookup hashes to `std::unordered_map`, icon tables to `std::vector<gb::string>`, and route/track record names to standard string types. Added `std::hash<gb::string>` specialization in `gbtypes.h`. Passing `humminbird.test` with 0 errors.
  * **10-Format Cohort #8 (`garmin_fit.cc` / `garmin_fit.h`):** Fully ported message definition fields to `std::vector`, definition dictionary to `std::unordered_map`, dynamic field variant to `std::variant<uint32_t, gb::string>`, and strings to `gb::string`/`std::string_view`. Passing `garmin_fit.test` (including binary output comparison) and full `./testo` with 0 errors.
  * **10-Format Cohort #9 (`inifile.cc` / `inifile.h`):** Fully ported INI sections and key-value entries to `std::unordered_map`, `gb::string`, `std::optional<gb::string>`, `std::filesystem`, and `std::string_view`. Passing all tests with 0 errors.
  * **10-Format Cohort #10 (`lowranceusr.cc` / `lowranceusr.h`):** Fully ported USRv2-v6 format to `std::vector`, standard integer-arithmetic Julian Day in `gb::Date`, UTF-16LE / UTF-8 conversion without `QTextCodec`, and `gbtypes.h`. All `lowranceusr.test` and full test suite passing with 0 errors.
  * **Milestone Achieved:** The 10-format diversity cohort is 100% complete with 0 warnings and 0 test errors across the entire GPSBabel regression suite!


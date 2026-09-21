# `byebyeqtcore-v2` Merge Burndown

*Permanent Progress Report & Roadmap to `main`*  
*Branch: `byebyeqtcore-v2`*  
*Author/Lead: Robert Lipe*  

---

## Milestone 0: Baseline Decoupling & Dead Code Whacking (COMPLETED)
- [x] **Zero QtCore Includes**: All `.cc` and `.h` files across core, formats, and filters are 100% free of Qt headers (`./qcount` clean).
- [x] **Zero Dynamic Linkage to Qt**: Core `gpsbabel` executable target links strictly to native system libraries (`libc++`, `IOKit`, `CoreFoundation`, etc.).
- [x] **Jeeps Protocol Sarcophagi**: Turned down obsolete A400 (proximity waypoint) and A500 (almanac upload) transfer code as zero-cost `#if UNUSED` / `#if 0` blocks. Kept GPS date repair logic alive.
- [x] **NVector & Matrix Preservation**: Guarded unreferenced NVector and Matrix helpers with scarlet-letter `#if UNUSED` without deleting partner SDF's code.
- [x] **Cassini Duplicate Cleaned**: Removed/guarded dead duplicate Cassini projection definitions in `jeeps/gpsproj.cc` and declarations in `jeeps/gpsproj.h`.
- [x] **TextStream `readLineInto()` Deleted**: Eliminated dead, risky `readLineInto(gb::string*)` method.
- [x] **XmlStreamWriter / XmlGenericReader Cleanup**: Removed uncalled `stackNamespace`, `xml_readstring`, `xml_readprefixstring`, and `xml_readunicode`.
- [x] **Linker Map Tool Modernized**: Updated `tools/find_dead_functions-mac.py` to filter string literals and exception tables, isolating true dead code to ~89 functions (~18 KB).

---

## Milestone 1: Cross-Platform Endianness & Memory Safety (IN PROGRESS)
*Goal: Ensure 100% portability and alignment safety across macOS (Apple Silicon/Intel), Windows (x64/ARM64), Linux (x86_64, ARM, RISC-V, PowerPC, SPARC).*
- [x] **Unaligned & Overflow-Safe Endian Primitives**:
  - Reimplemented `be_read16/32`, `be_readu16`, `be_write16/32`, `le_read16/32`, `le_readu16/32`, `le_write16/32` in `util.cc` using `std::memcpy`, `byteswap`, and `if constexpr (i_am_little_endian)`.
  - Fixes undefined behavior on signed 32-bit shift overflows (`i[0] << 24` with MSB set).
  - Eliminates `SIGBUS` unaligned access traps on strict-alignment architectures (SPARC, UltraSPARC, PowerPC).
  - Verified against binary formats: `garmin_fit`, `gdb`, `humminbird`, `tpo`.
- [x] **Audit remaining binary struct unpacks**: Verified binary format parsers (`garmin_fit`, `gdb`, `humminbird`, `tpo`, `skytraq`) safely route multi-byte reads through endian primitives (`le_read16/32`, `be_read16/32`).

---

## Milestone 2: String Representation & Span Hygiene (COMPLETED)
*Goal: Eliminate redundant string bridging, extraneous allocations, and boilerplate overloads.*
- [x] **Modernize Text Utility Signatures**:
  - Convert `strip_html` and `strip_nastyhtml` in `defs.h` / `util.cc` from `const gb::string&` to `std::string_view`.
  - Update `osm_strip_html` in `osm.h` / `osm.cc` to accept `std::string_view` directly, eliminating intermediate `gb::string` allocations from XML tokens.
- [x] **Streamline `TextStream` String Overloads**:
  - Remove redundant `operator<<(const std::string&)` and `operator<<(const gb::string&)` overloads in `src/core/textstream.h`; rely on `operator<<(std::string_view)`.
- [x] **Unify `parse_coordinates`**:
  - Modernize `parse_coordinates` in `defs.h` / `parse.cc` to take `std::string_view`, dropping the inline `const gb::string&` wrapper overload.
- [x] **Clean `gbfile` & `gdb` String Reading**:
  - Directly construct `std::string` in `gbfgetcstr` without intermediate `xmalloc`/`xfree` or `gbfgetcstr_old`.
  - Modernize `gdb.cc` string reading and excise dead `#if 0` blocks.
- [x] **Audit `UrlLink`**:
  - Validated sink-parameter pattern (`UrlLink(gb::string)`) moving into members; enables clean single-conversion semantics at call sites (`wpt->AddUrlLink(str)`) without double user-conversion errors.
- [x] **Standardize `unicsv_parse_date` and `unicsv_parse_time` overloads**:
  - Streamlined in `unicsv.h` / `unicsv.cc` to single `std::string_view` implementations using `str.remove_prefix(consumed)` and dropping redundant wrapper overloads.

---

## Milestone 3: Core Header & Utility Cleanup (`defs.h`, `util.cc`) (COMPLETED)
*Goal: Vacuum dead macros, obsolete members, and maintain include hygiene.*
- [x] **Modernize `arglist_t` & Option Definitions**:
  - Excised `char* unused;` from `struct arglist_t` in `defs.h`.
  - Removed top-level `const` qualifiers from `arglist_t` members to restore standard regular value semantics (assignable and swappable).
  - Modernized all 314 option definitions across 49 format and filter headers using C++20 designated initializers (`.argstring = ...`).
  - Obsoleted `ARG_NOMINMAX` across all active format headers by relying on default member initializers (`minvalue{nullptr}`, `maxvalue{nullptr}`).
- [x] **Vacuum Dead Helper Functions**:
  - Sarcophagized dead Cartesian and Molodensky conversion routines in `jeeps/gpsmath.cc` (`_To_WGS84_C`, `_To_Known_Datum_C`, `_To_UKOSMap_M/C`, `_To_INGEN`, degree/minute helpers) and unreferenced `nvector.cc` helpers with `#if UNUSED`.
  - Verified `util.cc` contains 0 dead functions. Total dead code dropped from ~18.5 KB down to 4.1 KB (strictly standard class APIs).
- [x] **Include Alphabetization & IWYU**:
  - All touched headers and source files strictly adhere to alphabetized includes and clean include hygiene.

---

## Milestone 4: Final Merge Readiness & Validation (COMPLETED)
- [x] Zero compiler warnings with `-Wall -Wextra -Werror` on Apple Clang.
- [x] `./testo` full test suite passes with **0 errors**.
- [x] `ctest --test-dir build -R test_gbtypes` passes 100%.
- [x] Git commit history clean, atomic, and thoroughly documented.

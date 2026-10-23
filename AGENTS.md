# GPSBabel Agent Guardrails & Operating Contract

## 1. Golden Rules
  - **Reference Files Are Sacred:** Files under `reference/` are immutable ground truth. NEVER modify a reference file to make a failing test pass. If output does not match `reference/`, your code is wrong.
  - **Zero Warnings:** All builds must compile clean with `-Wall -Wextra -Werror` (or zero compiler warnings).
  - **Never commit trailing whitespace** in any source files.
  - **Stay out of `gui/` and `deprecated/`**, and never modify `reference/`.
  - **QtCore is Dead in Core & CLI:** Core GPSBabel and all formats/filters have zero Qt dependencies. Never re-introduce `QString`, `QVector`, `QDateTime`, `QFile`, or other Qt types outside `gui/`.
  - **NO TINY/KEYHOLE READS:** For any file under 800 lines, ALWAYS view the ENTIRE file in a single shot.
  - **Use grown-up code navigation tools:** `cscope`, `ast-grep`, `tree-sitter`, `ripgrep`/`grep`.

## 2. Build & Test Commands
- **Build Core & Formats:** `cmake --build build -j$(sysctl -n hw.ncpu 2>/dev/null || nproc)`
- **Run Specific Format Test:** `./testo <format_name>` (e.g., `./testo unicsv ozi nmea exif`)
- **Run Standalone Core Unit Tests:** `ctest --test-dir build -R test_gbtypes --output-on-failure`
- **Full Test Suite:** `./testo` (1m22s on a M1-MBP)
- **Full Torture Test Suite:** `./vtesto` (valgrind: many tens of minutes - best left to CI)
- **Dead Function Audit (macOS):** `python3 tools/find_dead_functions-mac.py build/gpsbabel.map`

## 3. C++20 Idioms & Code Conventions
- Use `std::filesystem::path` for all file/path manipulation instead of string slicing or `QFileInfo`.
- Use `std::string_view` for read-only parameter passing.
- Prefer standard algorithms (`std::ranges`, `<algorithm>`) over hand-rolled loops.
- **Format Options (`arglist_t`):** Always use C++20 designated initializers (`.argstring = ...`). `arglist_t` is a strict aggregate—never add user-declared constructors. `unused` and `ARG_NOMINMAX` are extinct; omit `.minvalue` and `.maxvalue` for non-bounded options.
- **Dead Code Policy:** When auditing unreferenced functions, do not aggressively delete domain math or historical implementations (e.g., in `jeeps/` or `nvector/`); sarcophagize them with `#if UNUSED` instead.
- **String helpers:** `gb::string` keeps the helpers that express something `std` does not (`isEmpty`, `mid`/`left`/`right`/`chop`, `simplified`, `split`/`join`, `trimmed`, `number`, `arg`) and the free `case_ignore_*` family. It does not keep aliases that only rename a `std` call: use `find()` not `indexOf()`, `starts_with()`/`ends_with()` not `startsWith()`/`endsWith()`, `empty()` not `isNull()`. Add a helper only when the alternative is the same three-line lambda a third time, never for a synonym. Case-insensitive matching is ASCII-only on purpose (T3.5): use `gb::case_ignore_equal/find/starts_with/...`, not `toLower()` followed by `find()`.
- **Invented values:** a reader may supply a value the input lacks only when it is the identity element of that field (midnight for a time, never an arbitrary clock reading), deterministic, and not presented as an observation. Lossy conversion into a less expressive format is fine; the invariants are that a round trip never gains data and that A→B→A→B equals A→B.
- **`ast-grep` Nuances:** `.h` files default to C in `ast-grep` unless mapped via `languageGlobs: cpp: ["*.h"]`. Tree-sitter CST parses raw un-preprocessed code; top-level `{ ... }` parses as `compound_statement`, so match `initializer_list` via context and selector.

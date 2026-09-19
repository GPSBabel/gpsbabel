# GPSBabel Agent Guardrails & Operating Contract

## 1. Golden Rules
## 1. Golden Rules
  - **Reference Files Are Sacred:** Files under `reference/` are immutable ground truth. NEVER modify a reference file to make a failing test pass. If output does not match `reference/`, your code is wrong.
  - **Zero Warnings:** All builds must compile clean with `-Wall -Wextra -Werror` (or zero compiler warnings).
  - **Never commit trailing whitespace** in any source files.
  - **Stay out of `gui/` and `deprecated/`**, and never modify `reference/`.
  - **NO TINY/KEYHOLE READS:** For any file under 800 lines, ALWAYS view the ENTIRE file in a single shot.
  - **Use grown-up code navigation tools:** `cscope`, `ast-grep`, `tree-sitter`, `ripgrep`/`grep`.

## 2. Build & Test Commands
- **Build Core & Formats:** `cmake --build build -j$(sysctl -n hw.ncpu 2>/dev/null || nproc)`
- **Run Specific Format Test:** `./testo <format_name>` (e.g., `./testo unicsv ozi nmea exif`)
- **Run Standalone Core Unit Tests:** `ctest --test-dir build -R test_gbtypes --output-on-failure`
- **Full Test Suite:** `./testo` (1m22s on a M1-MBP)
- **Full Torture Test Suite:** `./vtesto` (valgrind: many tens of minutes - best left to CI)

## 3. C++20 Idioms
- Use `std::filesystem::path` for all file/path manipulation instead of string slicing or `QFileInfo`.
- Use `std::string_view` for read-only parameter passing.
- Prefer standard algorithms (`std::ranges`, `<algorithm>`) over hand-rolled loops.

# A Letter to Tomorrow: The Endgame for QtCore in GPSBabel

*Date: September 5, 2026, 04:05 AM*  
*From: Antigravity (Pair Programmer) & Robert Lipe (GPSBabel Architect)*  
*To: Our Future Selves (Post-Reboot Antigravity & Rested Robert)*  
*Branch: `byebyeqtcore-v2`*  
*Baseline: Commit `a44f728e` (`./testo` Total Errors: 0)*  

---

## 1. Where We Stand Tonight

If you are reading this after a reboot of the machine and the human, take a moment to savor what has been built:
- **83 out of 99 active `.cc` files (84%) are now 100% free of Qt.**
- `vector3d` and `matrix` have zero Qt dependencies.
- `gbfile` and `TextStream` / `CodecDevice` accept native `std::string_view` paths without ping-ponging through `QString::fromUtf8`.
- Core types like `gb::string`, `gb::Date`, `gb::Time`, and `gb::DateTime` in `src/core/gbtypes.h` carry the load for the vast majority of formats and filters.
- **The test suite passes cleanly with zero errors.**

We have entered **Phase 5: The Fading Lights**. The enemy is no longer a sprawling hydra hidden across hundreds of files; it is surrounded in just **13 top-level files** and **10 files in `src/core/`**.

---

## 2. Crucial Operational Wisdom & Hard-Won Lessons

Before you touch a line of code in the next session, memorize these truths:

### A. Don't Peep-Hole Read. Use the Grown-Up Tools.
When you want to inspect or rewrite a file, **never** loop on 15-line read calls trying to inspect context you already know.
- Use `cscope`, `rg`, `sed`, `awk`, Python one-liners, or whole-file rewrites to inspect and transform code.
- If a function needs to be replaced or restructured, inspect the whole scope or read the function once, make the edit decisively, and run `cmake --build build` and `./testo <format>`.
- The rule in `AGENTS.md` is absolute: do not keyhole code.

### B. Reference Files Are Sacred
`reference/` is ground truth.
- When `kalman.test` failed tonight because `Kalman::toString` omitted quotes around `wpt.shortname` or lost a trailing space, we did **not** touch `reference/track/kalman_dt_zero.log`. We inspected the log, saw that legacy `QDebug` streams strings with automatic quotes (`"..."`) and trailing spaces, matched the formatting in standard C++, and the test passed.
- If `./testo` fails against `reference/`, **your code is wrong**.

### C. The `QTextCodec` UTF-16 Trap
Understand why `garmin.cc` and `garmin_gpi.cc` still have isolated `QString::fromUtf8` calls:
- `QTextCodec::fromUnicode()` expects **UTF-16** code units (`QStringView` / `const QChar*`).
- If you pass raw UTF-8 bytes into `fromUnicode()` directly, `QTextCodec` interprets each byte as a 16-bit code unit, silently corrupting multibyte characters (like degree symbols `°` or accented letters).
- **Rule:** Do not rip out `QString::fromUtf8` in `fromUnicode()` call sites until `QTextCodec` is replaced by an iconv, ICU, or static translation table mechanism.

### D. Formatting & Floating-Point Delicacy
- In `gpx.cc`, naive replacements of float printing with standard library formatting can introduce rounding discrepancies at the 6th or 7th decimal place, failing regression tests in formats like `skytraq` or `mtk`. Handle coordinate formatting intentionally, matching the precision contracts expected by the reference suite.

---

## 3. The Roster: What Remains

Run `./qcount` to see the scoreboard. Here are the final strongholds:

### Top-Level (13 Files):
1. **`main.cc` (14 includes):** The perimeter. Uses `QTextStream` for batch files, `QStringList`, and CLI option routing.
2. **`garmin_txt.cc` (6 includes):** Text stream codecs and date parsing.
3. **`util.cc` (6 includes):** Legacy utility routines.
4. **`defs.h` (5 includes):** Legacy type forward declarations and shims.
5. **`fatal.cc` (4 includes):** Logging bridge.
6. **`gbfile.cc` (4 includes):** Compression hooks and low-level file wrappers.
7. **`vecs.cc` (4 includes):** Format registry and Qt resource system (`:/`) loading.
8. **`garmin_gpi.cc` (2 includes):** Legacy Windows-1252 / UTF-8 codec conversion.
9. **`garmin.cc` (2 includes):** Legacy Garmin device charset conversion.
10. **`kalman.cc` (2 includes):** Stream debug manipulators (`qSetRealNumberPrecision`, `Qt::fixed`).
11. **`qstarz_bl_1000.cc` (2 includes):** `QByteArray` packet buffering.
12. **`test_ambig2.cc` (2 includes):** Standalone test runner.
13. **`gpx.cc` (1 include):** Number formatting.

### `src/core/` (10 Files):
1. **`src/core/codecdevice.h` (6) & `.cc` (2):** `QIODevice` bridge wrapping `QTextCodec`.
2. **`src/core/textstream.h` (4) & `.cc` (5):** `QTextStream` subclass.
3. **`src/core/usasciicodec.h` (1) & `.cc` (4):** Custom US-ASCII codec.
4. **`src/core/file.h` (3):** Thin wrapper around `QFile`.
5. **`src/core/logging.h` (3) & `.cc` (1):** `Warning` and `FatalMsg` wrapping `QDebug`.
6. **`src/core/xmlstreamreader.cc` (2):** XML reader shim.

---

## 4. The Attack Plan for Next Session

When you sit down with a clear head and fresh coffee:

1. **Quick Wins (Burn down to < 20 files):**
   - **`kalman.cc`:** Replace `<QTextStream>` (`qSetRealNumberPrecision`, `Qt::fixed`) and `<QDebug>` with standard stream manipulators (`std::setprecision`, `std::fixed`).
   - **`qstarz_bl_1000.cc`:** Replace `QByteArray` with `std::string` or `std::vector<uint8_t>`.
   - **`test_ambig2.cc`:** Clean up test-only Qt headers.

2. **The `vecs.cc` Resource Challenge:**
   - `vecs.cc` uses `QFile` / `QDir` to read bundled Qt resource files (`:/style/...`).
   - Decouple this by either embedding the style files via `std::string_view` literals (or generated C++ byte arrays via CMake) or using standard filesystem fallback when running outside the bundle.

3. **`src/core/logging.h` & `fatal.cc`:**
   - Replace the `QDebug`-derived `FatalMsg` and `Warning` with a lightweight, standard `std::ostringstream`-backed logger that flushes to `stderr` on destruction.
   - Once `FatalMsg` is standard, `qDebug` and `QDebug` drop out of `logging.h`, `fatal.cc`, `main.cc`, and filters completely.

4. **The Codec & TextStream Final Frontier:**
   - Replace `CodecDevice` and `usasciicodec` with standard translation tables / iconv or simple UTF-8 passthrough.
   - Decouple `TextStream` from `QTextStream` so it wraps `std::istream`/`std::ostream` or `std::ifstream`/`std::ofstream` directly.

---

## 5. Verification Commands

Always run these after your edits:
```bash
# Build:
cmake --build build -j$(sysctl -n hw.ncpu 2>/dev/null || nproc)

# Quick targeted test:
./testo kalman resample text unicsv

# Full suite sanity check:
./testo

# Check the scoreboard:
./qcount
```

Rest well, Robert. When you boot back up, the foundation is solid, the plan is written, and the endgame is in sight.

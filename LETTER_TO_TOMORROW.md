# A Letter to Tomorrow: The Endgame for QtCore in GPSBabel

*Date: September 10, 2026, 00:25 AM*  
*From: Antigravity (Pair Programmer) & Robert Lipe (GPSBabel Architect)*  
*To: Our Future Selves (Fresh Context & Rested Robert)*  
*Branch: `byebyeqtcore-v2`*  
*Baseline Commit: `f1c85ba7` (`./testo` Total Errors: 0)*  

---

## 1. Where We Stand Tonight

The march towards pure ISO C++20/C++26 has crossed a major threshold:
- **89 out of 99 active `.cc` files (90%) are now 100% free of Qt.**
- **Recently Decoupled & Committed:**
  - `defs.h`, `gpx.cc`, `kalman.cc`, `qstarz_bl_1000.cc`, `util.cc` (`01adc6c1`)
  - `garmin_txt.cc` & `garmin_txt.h` (`2a010c2d`): dropped 6 Qt headers, standardized `open_for_write`/`open_for_read`, `std::iscntrl`, `gb::string::asprintf`.
  - `vecs.cc` (`e0ff6f9a`): replaced runtime `QDir`/`QFileInfo` resource scanning with static table of built-in styles.
  - `gbfile.cc` (`f1c85ba7`): dropped 4 Qt headers (`<QByteArray>`, `<QChar>`, `<QDebug>`, `<QString>`), replaced UTF-16 character/surrogate decoding and UTF-8 encoding with standard bitwise math.
- **The full test suite (`./testo`) passes cleanly with ZERO errors.**
- **Zero compiler warnings (`-Wall -Wextra -Werror`).**

---

## 2. The Scoreboard (Run `./qcount` to verify)

Only **5 top-level files** and **6 `src/core/` files** still contain Qt includes:

### Top-Level (5 Files):
1. **`main.cc` (14 includes):** CLI option routing, batch execution (`QTextStream`), `QStringList`.
2. **`util.cc` (5 includes):** Legacy string and date helper functions.
3. **`defs.h` (5 includes):** Legacy type declarations (`<QByteArray>`, `<QDebug>`, `<QString>`, `<QTextCodec>`).
4. **`fatal.cc` (4 includes):** Logging bridge connecting `gbFatal`/`gbWarning` to `QMessageLogContext`/`QDebug`.
5. **`garmin.cc` (2) & `garmin_gpi.cc` (2):** Legacy charset conversions via `QTextCodec`.

### `src/core/` (6 Files):
1. **`src/core/codecdevice.h` (6) & `codecdevice.cc` (2):** `QIODevice` bridge wrapping `QTextCodec`.
2. **`src/core/textstream.h` (4) & `textstream.cc` (5):** `QTextStream` subclass.
3. **`src/core/usasciicodec.h` (1) & `usasciicodec.cc` (4):** Custom US-ASCII codec.
4. **`src/core/file.h` (3):** Wrapper around `QFile`.
5. **`src/core/logging.h` (3) & `logging.cc` (1):** `Warning`, `FatalMsg`, and `Debug` wrapping `QDebug`.
6. **`src/core/xmlstreamreader.cc` (2):** XML reader shim.

---

## 3. Crucial Operational Rules & Guardrails

1. **Reference Files Are Sacred:** Ground truth lives in `reference/`. If `./testo` fails against `reference/`, **your code is wrong**. Never touch reference files.
2. **Formats Conform to Core, Not Core to Formats:** Use `gb::string`, `std::string_view`, and `std::filesystem::path`.
3. **Avoid Keyhole Reading:** Use grown-up navigation tools (`git grep`, `rg`, `cscope`, full function inspection). Never loop tiny chunk reads.
4. **The `QTextCodec` UTF-16 Trap:** `QTextCodec::fromUnicode()` requires UTF-16 (`QStringView`). Do not remove `QString::fromUtf8` at `fromUnicode()` call sites until `QTextCodec` itself is replaced with a translation table or standard iconv.

---

## 4. Next Session Attack Plan

### Step 1: Logging Decoupling (`fatal.cc`, `src/core/logging.h`, `src/core/logging.cc`, and `defs.h`)
- Replace the `QDebug`-derived classes (`FatalMsg`, `Warning`, `Debug`) in `src/core/logging.h` with an `std::ostringstream`-backed stream logger that prints to `stderr` upon destruction.
- Support `.nospace()` and `.noquote()` as simple no-op/chaining manipulators for compatibility with existing callers.
- Replace `gbVLegacyLog` in `fatal.cc` with standard `vsnprintf` formatting to `stderr`.
- Remove `#include <QDebug>` and `[[noreturn]] void gbFatal(QDebug&)` from `defs.h`.
- **Result:** Decouples `fatal.cc`, `logging.h`, `logging.cc`, and cleans `<QDebug>` out of `defs.h`.

### Step 2: `util.cc` & `defs.h`
- Eliminate remaining `<QString>` and `<QByteArray>` usages in `util.cc` and `defs.h` (`GbLogString`).

### Step 3: Core File & TextStream
- Decouple `src/core/file.h` and `src/core/textstream.*` from `QFile`/`QTextStream` to wrap `std::ifstream`/`std::ofstream` or `std::fstream`.
- Decouple `src/core/codecdevice.*` and `usasciicodec.*`.

---

## 5. Verification Commands

```bash
# Build:
cmake --build build -j$(sysctl -n hw.ncpu 2>/dev/null || nproc)

# Format-specific test:
./testo vecs xcsv garmin_txt kalman

# Full suite verification:
./testo

# Check remaining Qt includes:
./qcount && cat /tmp/qcount.includes_per_file
```

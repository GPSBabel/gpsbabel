#!/usr/bin/env bash
# rebuild-codeindex.sh — Rebuild code navigation indexes for GPSBabel
#
# Produces:
#   cscope.out  — cross-reference DB (callers, callees, definitions)
#   tags        — Universal Ctags tag file (classes, functions, members)
#
# Also ensures GPSBABEL_ENABLE_PCH=OFF is set in the build so that
# build/compile_commands.json is usable directly by clang-query.
#
# Usage: ./tools/rebuild-codeindex.sh [build-dir]

set -euo pipefail
REPO_ROOT="$(cd "$(dirname "$0")/.." && pwd)"
BUILD_DIR="${1:-${REPO_ROOT}/build}"
UCTAGS="$(command -v /opt/homebrew/Cellar/universal-ctags/6.2.1/bin/ctags 2>/dev/null || command -v ctags)"

cd "$REPO_ROOT"

# Ensure PCH is off so clang-query can use build/compile_commands.json directly.
# cmake is idempotent; this is fast (~2s) when nothing else has changed.
echo "==> Ensuring GPSBABEL_ENABLE_PCH=OFF..."
cmake -S . -B "${BUILD_DIR}" -DGPSBABEL_ENABLE_PCH=OFF 2>&1 \
  | grep -E '^(CMake Warning|CMake Error|--.*done|.*Error)' || true
echo "    done"

echo "==> Rebuilding cscope database..."
find . \( -name "*.cc" -o -name "*.cpp" -o -name "*.h" \) \
     -not -path "./build/*" \
     -not -path "./deprecated/*" \
     -not -path "./gui/*" \
     -not -path "./gemini-tmp/*" \
     > /tmp/gpsbabel_cscope.files
cscope -b -q -i /tmp/gpsbabel_cscope.files -f "${REPO_ROOT}/cscope.out"
echo "    cscope.out written ($(wc -l < /tmp/gpsbabel_cscope.files | tr -d ' ') files)"

echo "==> Rebuilding ctags database..."
"$UCTAGS" \
  --languages=C++ \
  --c++-kinds=+pf \
  --fields=+iaSnzt \
  --extras=+q \
  --tag-relative=never \
  --recurse \
  --exclude=build \
  --exclude=deprecated \
  --exclude=gui \
  --exclude=gemini-tmp \
  -f "${REPO_ROOT}/tags" \
  .
echo "    tags written ($(wc -l < "${REPO_ROOT}/tags" | tr -d ' ') entries)"

echo ""
echo "==> Done. Quick reference:"
echo ""
echo "  cscope -dL -f cscope.out -1 <sym>   # definition"
echo "  cscope -dL -f cscope.out -3 <sym>   # callers"
echo "  grep \$'^<sym>\\t' tags               # tag lookup"
echo ""
echo "  echo 'match functionDecl(hasName(\"foo\"))' | clang-query -p build foo.cc"

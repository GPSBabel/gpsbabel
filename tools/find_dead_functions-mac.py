#!/usr/bin/env python3
"""
Find dead-stripped functions in macOS linker map files.

Uses Apple ld64 / ld-prime linker map files generated with:
    -Wl,-dead_strip,-map,<mapfile>

Copyright (C) 2026 Robert Lipe, gpsbabel.org
SPDX-License-Identifier: GPL-2.0-or-later
"""

import argparse
from pathlib import Path
import re
import subprocess
import sys
from typing import Dict, List, NamedTuple, Tuple


class DeadSymbol(NamedTuple):
    size: int
    object_file: str
    mangled: str
    demangled: str


def ensure_map_file(map_path: Path, build_dir: Path) -> None:
    """Verify the linker map file exists, or instruct how to generate it."""
    if map_path.exists():
        return

    raise RuntimeError(
        f"Map file '{map_path}' not found.\n"
        f"Please generate it by running:\n"
        f"  cmake -B {build_dir} -DGPSBABEL_EXTRA_LINK_OPTIONS=\"-Wl,-map,{map_path.resolve()}\"\n"
        f"  cmake --build {build_dir}"
    )


def parse_map_file(map_path: Path) -> Tuple[Dict[int, str], set[str], List[Tuple[int, int, str]]]:
    """Parse object files, live symbols, and dead-stripped symbols from an Apple ld map file."""
    object_files: Dict[int, str] = {}
    live_symbols: set[str] = set()
    raw_dead_symbols: List[Tuple[int, int, str]] = []

    current_section = ""

    with open(map_path, "r", encoding="utf-8", errors="replace") as f:
        for line in f:
            line = line.rstrip("\r\n")

            if line.startswith("# Object files:"):
                current_section = "objects"
                continue
            elif line.startswith("# Sections:"):
                current_section = "sections"
                continue
            elif line.startswith("# Symbols:"):
                current_section = "symbols"
                continue
            elif line.startswith("# Dead Stripped Symbols:"):
                current_section = "dead"
                continue
            elif line.startswith("#"):
                continue

            if current_section == "objects":
                m = re.match(r"\[\s*(\d+)\]\s+(.*)", line)
                if m:
                    object_files[int(m.group(1))] = m.group(2)
            elif current_section == "symbols":
                # Line format: 0xADDRESS \t 0xHEX \t [ IDX] SYMBOL
                m = re.match(r"0x[0-9a-fA-F]+\s+0x[0-9a-fA-F]+\s+\[\s*\d+\]\s+(\S+)", line)
                if m:
                    live_symbols.add(m.group(1))
            elif current_section == "dead":
                # Line format: <<dead>> \t 0xHEX \t [ IDX] MANGLED_SYMBOL
                m = re.match(r"<<dead>>\s+0x([0-9a-fA-F]+)\s+\[\s*(\d+)\]\s+(.*)", line)
                if m:
                    size = int(m.group(1), 16)
                    obj_idx = int(m.group(2))
                    mangled = m.group(3)
                    raw_dead_symbols.append((size, obj_idx, mangled))

    return object_files, live_symbols, raw_dead_symbols


def demangle_symbols(mangled_list: List[str]) -> List[str]:
    """Demangle a list of symbols in batch using c++filt."""
    if not mangled_list:
        return []

    proc = subprocess.Popen(
        ["c++filt"],
        stdin=subprocess.PIPE,
        stdout=subprocess.PIPE,
        text=True,
    )
    stdout, _ = proc.communicate("\n".join(mangled_list))
    return stdout.splitlines()


def is_noise_symbol(demangled: str) -> bool:
    """Filter out standard library templates, RTTI/vtables, and compiler ABI stubs."""
    noise_prefixes = (
        "typeinfo ",
        "typeinfo name for ",
        "vtable for ",
        "VTT for ",
        "non-virtual thunk to ",
        "virtual thunk to ",
        "___clang_call_terminate",
        "__cxx_global_var_init",
        "lJTI",
        "literal string:",
        "cstring:",
        "GCC_except_table",
        "___block_descriptor",
        "l_.str",
        ".L",
    )
    if demangled.startswith(noise_prefixes):
        return True

    if "std::__1::" in demangled or "std::" in demangled:
        return True

    return False


def collect_dead_functions(
    object_files: Dict[int, str],
    live_symbols: set[str],
    raw_dead_symbols: List[Tuple[int, int, str]],
    include_all_objects: bool = False,
    min_size: int = 0,
) -> List[DeadSymbol]:
    """Filter and demangle dead stripped functions."""
    filtered_items: List[Tuple[int, str, str]] = []

    for size, obj_idx, mangled in raw_dead_symbols:
        if size < min_size:
            continue
        if mangled in live_symbols:
            continue
        obj_path = object_files.get(obj_idx, "")
        if not include_all_objects and "CMakeFiles/gpsbabel.dir/" not in obj_path:
            continue

        clean_obj = obj_path.replace("CMakeFiles/gpsbabel.dir/", "")
        filtered_items.append((size, clean_obj, mangled))

    mangled_names = [item[2] for item in filtered_items]
    demangled_names = demangle_symbols(mangled_names)

    dead_symbols: List[DeadSymbol] = []
    for (size, obj, mangled), demangled in zip(filtered_items, demangled_names):
        if is_noise_symbol(demangled):
            continue
        dead_symbols.append(DeadSymbol(size=size, object_file=obj, mangled=mangled, demangled=demangled))

    dead_symbols.sort(key=lambda s: s.size, reverse=True)
    return dead_symbols


def main() -> None:
    parser = argparse.ArgumentParser(
        description="Find dead-stripped functions in GPSBabel using Apple ld map files."
    )
    parser.add_argument(
        "--map",
        type=Path,
        default=Path("build/gpsbabel.map"),
        help="Path to linker map file (default: build/gpsbabel.map)",
    )
    parser.add_argument(
        "--build-dir",
        type=Path,
        default=Path("build"),
        help="Path to build directory (default: build)",
    )
    parser.add_argument(
        "--min-size",
        type=int,
        default=32,
        help="Minimum symbol size in bytes to report (default: 32)",
    )
    parser.add_argument(
        "--top",
        type=int,
        default=50,
        help="Number of top functions to display (0 for all, default: 50)",
    )
    parser.add_argument(
        "--filter",
        type=str,
        default="",
        help="Sub-string filter matching symbol or object file name",
    )
    parser.add_argument(
        "--all-objects",
        action="store_true",
        help="Include vendored/third-party static libraries (default: only GPSBabel objects)",
    )

    args = parser.parse_args()

    try:
        ensure_map_file(args.map, args.build_dir)
    except Exception as e:
        print(f"Error ensuring map file: {e}", file=sys.stderr)
        sys.exit(1)

    object_files, live_symbols, raw_dead = parse_map_file(args.map)
    dead_symbols = collect_dead_functions(
        object_files,
        live_symbols,
        raw_dead,
        include_all_objects=args.all_objects,
        min_size=args.min_size,
    )

    if args.filter:
        flt = args.filter.lower()
        dead_symbols = [
            s for s in dead_symbols
            if flt in s.object_file.lower() or flt in s.demangled.lower()
        ]

    total_dead_bytes = sum(s.size for s in dead_symbols)
    print(f"Found {len(dead_symbols)} dead functions ({total_dead_bytes:,} bytes dead code)")
    print("=" * 100)
    print(f"{'Size (B)':>8}  {'Object File':<30}  {'Function Symbol'}")
    print("-" * 100)

    display_list = dead_symbols if args.top == 0 else dead_symbols[: args.top]
    for s in display_list:
        obj_disp = s.object_file
        if len(obj_disp) > 30:
            obj_disp = "..." + obj_disp[-27:]
        print(f"{s.size:8d}  {obj_disp:<30}  {s.demangled}")

    if args.top and len(dead_symbols) > args.top:
        print(f"... and {len(dead_symbols) - args.top} more (use --top 0 to show all)")


if __name__ == "__main__":
    main()

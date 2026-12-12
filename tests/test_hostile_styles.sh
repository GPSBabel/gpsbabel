#!/bin/sh
#
# Check that a hostile xcsv style file is reported, not obeyed.
#
# A style file names the printf format string used to print each output
# field, so as far as the formatter is concerned it is untrusted input.
# The cases below try to make the formatter read or write outside of the
# arguments it was given.  gpsbabel must reject such a style, or at worst
# ignore the offending field, but it must never crash and it must never
# print anything that looks like a sanitizer report.
#
# usage: test_hostile_styles.sh <path to gpsbabel>
#
# Run from the source directory; it uses reference/arc-project.gpx as input.

set -u

GPSBABEL=${1:-}
if [ -z "$GPSBABEL" ] || [ ! -x "$GPSBABEL" ]; then
	echo "usage: $0 <path to gpsbabel>" >&2
	exit 2
fi

INPUT=reference/arc-project.gpx
if [ ! -r "$INPUT" ]; then
	echo "$0: cannot read $INPUT; run this from the source directory." >&2
	exit 2
fi

WORK=$(mktemp -d "${TMPDIR:-/tmp}/gpsbabel-hostile.XXXXXX") || exit 2
trap 'rm -rf "$WORK"' EXIT INT TERM

# Poll often enough that a case does not cost a second of wall clock, but
# fall back to whole seconds where sleep(1) does not take a fraction.
if sleep 0.1 2>/dev/null; then
	POLL=0.1
else
	POLL=1
fi

checks=0
failures=0

# run_with_timeout <seconds> <command> ...
#
# A style file that makes the formatter read a width out of the argument
# list can ask for an absurdly wide field, so bound how long a case may
# run and how large the output file may get.  Exit status 124 means the
# command was killed for running too long.
run_with_timeout() {
	secs=$1
	shift
	(
		# 204800 blocks of 512 bytes is 100MB.  A runaway field must not
		# fill the disk.
		ulimit -f 204800 2>/dev/null
		exec "$@"
	) &
	pid=$!
	waited=0
	while kill -0 "$pid" 2>/dev/null; do
		if [ "$waited" -ge $((secs * 10)) ]; then
			kill -TERM "$pid" 2>/dev/null
			wait "$pid" 2>/dev/null
			return 124
		fi
		sleep "$POLL"
		waited=$((waited + 1))
	done
	wait "$pid"
}

# make_style <name> <format string>
#
# A style file with a single DESCRIPTION output field printed with the
# given format string.
make_style() {
	cat >"$WORK/$1.style" <<EOF
DESCRIPTION	Hostile style
OFIELD	DESCRIPTION, "", "$2"
EOF
}

# make_field_style <name> <field type> <format string>
#
# A style file with a single output field of the given type printed with
# the given format string.
make_field_style() {
	cat >"$WORK/$1.style" <<EOF
DESCRIPTION	Hostile style
OFIELD	$2, "", "$3"
EOF
}

# run_case <name> <reject|accept> <style file>
run_case() {
	name=$1
	expect=$2
	style=$3

	checks=$((checks + 1))
	out="$WORK/$name.out"
	run_with_timeout 30 "$GPSBABEL" -i gpx -f "$INPUT" -o "xcsv,style=$style" \
		-F "$WORK/$name.csv" >"$out" 2>&1
	rc=$?

	if [ "$rc" -eq 124 ]; then
		echo "FAIL $name: gpsbabel did not finish within 30 seconds"
		failures=$((failures + 1))
		return
	fi
	if [ "$rc" -ge 128 ]; then
		echo "FAIL $name: gpsbabel died from signal $((rc - 128))"
		sed 's/^/    /' "$out"
		failures=$((failures + 1))
		return
	fi
	if grep -qE 'Sanitizer|runtime error:|Segmentation fault|stack smashing' "$out"; then
		echo "FAIL $name: the run produced a sanitizer or crash report"
		sed 's/^/    /' "$out"
		failures=$((failures + 1))
		return
	fi

	case "$expect" in
	reject)
		if [ "$rc" -eq 0 ]; then
			echo "FAIL $name: expected gpsbabel to reject the style, but it succeeded"
			failures=$((failures + 1))
		fi
		;;
	accept)
		if [ "$rc" -ne 0 ]; then
			echo "FAIL $name: expected gpsbabel to accept the style, but it failed with $rc"
			sed 's/^/    /' "$out"
			failures=$((failures + 1))
		fi
		;;
	esac
}

# '%n' writes through a pointer that the caller never supplied.
make_style percent_n '%n'
run_case percent_n reject "$WORK/percent_n.style"

# More conversions than the field has arguments: the formatter would read
# past the end of the argument list.
make_style too_many '%s %s'
run_case too_many reject "$WORK/too_many.style"

make_style way_too_many '%s %s %s %s %s'
run_case way_too_many reject "$WORK/way_too_many.style"

# A '*' takes its width from the argument list, so it consumes two
# arguments where the field has one.  These two are the most destructive
# cases, so run them last: a formatter that reads a width out of the
# argument list can be asked for an absurdly wide field.
make_style star_width '%*d'
make_style star_precision '%.*f'

# A '%n' hiding behind a width.
make_style width_then_n '%10n'
run_case width_then_n reject "$WORK/width_then_n.style"

# A conversion that cannot mean anything here.  A pointer is not data, the
# glibc errno extension is not a conversion we print a waypoint with, and a
# strftime conversion belongs to a different dialect entirely.
make_style pointer '%p'
run_case pointer reject "$WORK/pointer.style"

make_style errno '%m'
run_case errno reject "$WORK/errno.style"

make_style strftime_in_printf '%H:%M:%S'
run_case strftime_in_printf reject "$WORK/strftime_in_printf.style"

# The human readable fields are printed by dec_to_human(), which has a
# dialect of its own: no string to print, no width from the argument
# list, and no length modifier that would ask for a wider value than the
# one it prints.
make_field_style ddmm_pointer LAT_DDMMDIR '%p'
run_case ddmm_pointer reject "$WORK/ddmm_pointer.style"

make_field_style ddmm_string LAT_DDMMDIR '%s'
run_case ddmm_string reject "$WORK/ddmm_string.style"

make_field_style ddmm_length LAT_DDMMDIR '%ld'
run_case ddmm_length reject "$WORK/ddmm_length.style"

make_field_style ddmm_star LAT_DDMMDIR '%*f'
run_case ddmm_star reject "$WORK/ddmm_star.style"

# A sane human readable format is accepted.
make_field_style ddmm_sane LAT_DDMMDIR '%08.3f%c'
run_case ddmm_sane accept "$WORK/ddmm_sane.style"

# An escaped percent sign is one percent sign, not two.
make_field_style ddmm_literal_percent LAT_DDMMDIR '%%=%08.3f%c'
run_case ddmm_literal_percent accept "$WORK/ddmm_literal_percent.style"
checks=$((checks + 1))
if grep -q '%%' "$WORK/ddmm_literal_percent.csv" 2>/dev/null; then
	echo "FAIL ddmm_literal_percent: an escaped percent sign printed two percent signs"
	sed 's/^/    /' "$WORK/ddmm_literal_percent.csv"
	failures=$((failures + 1))
elif ! grep -q '%[^%]' "$WORK/ddmm_literal_percent.csv" 2>/dev/null; then
	echo "FAIL ddmm_literal_percent: an escaped percent sign printed nothing"
	failures=$((failures + 1))
fi

# A literal percent is not a conversion at all.
make_style literal_percent '100%%'
run_case literal_percent accept "$WORK/literal_percent.style"

# A single conversion is what the field supplies.
make_style one_conversion '%s'
run_case one_conversion accept "$WORK/one_conversion.style"

# A trailing percent is not a conversion either.  It is meaningless, but it
# must not crash.
make_style trailing_percent 'abc%'
run_case trailing_percent accept "$WORK/trailing_percent.style"

# A field type that does not exist is not a format string at all; the
# field is ignored.
make_style unknown_field 'BOGUS_FIELD, "", "%n"'
run_case unknown_field accept "$WORK/unknown_field.style"

# An input field's format string is a strptime format string and is never
# used as a printf format string, so '%n' there is inert.
cat >"$WORK/ifield.style" <<'EOF'
DESCRIPTION	Hostile style
IFIELD	DESCRIPTION, "", "%n"
EOF
run_case ifield_percent_n accept "$WORK/ifield.style"

# A style file with no field type at all is rejected.
cat >"$WORK/no_field.style" <<'EOF'
DESCRIPTION	Hostile style
OFIELD	, "", "%s"
EOF
run_case no_field reject "$WORK/no_field.style"

# The two runaway cases come last so that they cannot disturb the rest.
run_case star_width reject "$WORK/star_width.style"
run_case star_precision reject "$WORK/star_precision.style"

if [ "$failures" -ne 0 ]; then
	echo "$failures of $checks hostile style cases failed."
	exit 1
fi
echo "All $checks hostile style cases passed."
exit 0

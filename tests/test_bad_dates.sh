#!/bin/sh
#
# Check that a date that is not a date is reported, not guessed.
#
# A date that does not exist -- 2023-02-29, 2024-02-31 -- used to be
# accepted and rolled over into the next month, so bad input came out
# as a plausible looking date.  It is now an error.
#
# A time with no date is a different thing.  We carry it as a time of
# day, which is not an instant.  We do not invent a date for it, so the
# formats that can only say an instant say nothing at all, and the
# formats that can say a time of day say it.  See the T2.4 entry in
# BALANCE_SHEET.md, so the behaviour is pinned here rather than left to
# drift.
#
# usage: test_bad_dates.sh <path to gpsbabel>
#
# The style files and the input are written to a temporary directory, so
# this does not need to be run from the source directory.

set -u

# Fix the time zone so that the times we read are the times we write,
# everywhere this is run.
TZ=UTC
export TZ

GPSBABEL=${1:-}
if [ -z "$GPSBABEL" ] || [ ! -x "$GPSBABEL" ]; then
	echo "usage: $0 <path to gpsbabel>" >&2
	exit 2
fi

WORK=$(mktemp -d "${TMPDIR:-/tmp}/gpsbabel-baddates.XXXXXX") || exit 2
trap 'rm -rf "$WORK"' EXIT INT TERM

checks=0
failures=0

fail() {
	echo "FAIL $1: $2"
	failures=$((failures + 1))
}

# The times of the waypoints, and not the time of the file.
#
# A GPX file has a <time> in its metadata that says when the conversion
# happened.  It is always there and it is not what this test is about.
wpt_times() {
	awk '
		/<wpt[ >]/ { inwpt = 1 }
		/<\/wpt>/ { inwpt = 0 }
		inwpt && /<time>/ { print }
	' "$1"
}

# make_style <name> <field directive>
#
# A style file with a latitude, a longitude and one date or time field.
make_style() {
	cat >"$WORK/$1.style" <<EOF
DESCRIPTION	Bad dates
FIELD_DELIMITER	COMMA
RECORD_DELIMITER	NEWLINE

IFIELD	LAT_DECIMAL, "", "%.6f"
IFIELD	LON_DECIMAL, "", "%.6f"
IFIELD	$2
EOF
}

# run_case <name> <field directive> <field value>
#
# Runs gpsbabel over a one line CSV and leaves the GPX it wrote in
# $WORK/$name.gpx.
run_case() {
	name=$1
	make_style "$name" "$2"
	printf '1.0,2.0,%s\n' "$3" >"$WORK/$name.csv"
	rm -f "$WORK/$name.gpx"
	"$GPSBABEL" -i "xcsv,style=$WORK/$name.style" -o gpx \
		"$WORK/$name.csv" "$WORK/$name.gpx" >"$WORK/$name.out" 2>&1
	return $?
}

# expect_failure <name> <field directive> <field value>
#
# The date is not a date, so gpsbabel must say so and must not write a
# date that it invented.
expect_failure() {
	name=$1
	checks=$((checks + 1))
	run_case "$name" "$2" "$3"
	rc=$?
	if [ "$rc" -eq 0 ]; then
		fail "$name" "expected gpsbabel to reject the date, but it succeeded"
		sed 's/^/    /' "$WORK/$name.out"
		return
	fi
	if ! grep -q "couldn't parse date" "$WORK/$name.out"; then
		fail "$name" "expected a message about the date, got:"
		sed 's/^/    /' "$WORK/$name.out"
		return
	fi
	if [ -f "$WORK/$name.gpx" ] && [ -n "$(wpt_times "$WORK/$name.gpx")" ]; then
		fail "$name" "gpsbabel wrote a time for a date that is not a date:"
		wpt_times "$WORK/$name.gpx" | sed 's/^/    /'
	fi
}

# expect_no_time <name> <field directive> <field value>
#
# There is no date in the input, so there must be no date in the output.
# In particular there must be no 1970-01-01, which is both a date nobody
# wrote down and what GPSBABEL_FREEZE_TIME freezes the clock to.
expect_no_time() {
	name=$1
	checks=$((checks + 1))
	run_case "$name" "$2" "$3"
	rc=$?
	if [ "$rc" -ne 0 ]; then
		fail "$name" "expected gpsbabel to succeed, but it failed with $rc"
		sed 's/^/    /' "$WORK/$name.out"
		return
	fi
	if [ -n "$(wpt_times "$WORK/$name.gpx")" ]; then
		fail "$name" "gpsbabel invented a time for a record with no date:"
		wpt_times "$WORK/$name.gpx" | sed 's/^/    /'
	fi
}

# expect_time <name> <field directive> <field value> <expected time>
#
# The control: a date that does exist comes out as that date.
expect_time() {
	name=$1
	checks=$((checks + 1))
	run_case "$name" "$2" "$3"
	rc=$?
	if [ "$rc" -ne 0 ]; then
		fail "$name" "expected gpsbabel to succeed, but it failed with $rc"
		sed 's/^/    /' "$WORK/$name.out"
		return
	fi
	if ! wpt_times "$WORK/$name.gpx" | grep -q "<time>$4</time>"; then
		fail "$name" "expected a time of $4, got:"
		wpt_times "$WORK/$name.gpx" | sed 's/^/    /'
	fi
}

# expect_time_of_day <name> <field directive> <field value> <expected time>
#
# A time with no date is carried as a time of day.  A format that can
# say a time of day says it; a format that can only say an instant says
# nothing.  We do not invent a date to fill the gap.
expect_time_of_day() {
	name=$1
	checks=$((checks + 1))
	make_style "$name" "$2"
	cat >>"$WORK/$name.style" <<EOF
OFIELD	LAT_DECIMAL, "", "%.6f"
OFIELD	LON_DECIMAL, "", "%.6f"
OFIELD	$2
EOF
	printf '1.0,2.0,%s\n' "$3" >"$WORK/$name.csv"
	"$GPSBABEL" -i "xcsv,style=$WORK/$name.style" -f "$WORK/$name.csv" \
		-o "xcsv,style=$WORK/$name.style" -F "$WORK/$name.out.csv" \
		>"$WORK/$name.out" 2>&1
	rc=$?
	if [ "$rc" -ne 0 ]; then
		fail "$name" "expected gpsbabel to succeed, but it failed with $rc"
		sed 's/^/    /' "$WORK/$name.out"
		return
	fi
	if ! tail -1 "$WORK/$name.out.csv" | grep -q ",$4\$"; then
		fail "$name" "expected a time of day of $4, got:"
		sed 's/^/    /' "$WORK/$name.out.csv"
	fi
}

# 2023 was not a leap year.  2024 was.  1900 was not, and 2000 was.
expect_failure feb29_2023 'GMT_TIME, "", "%Y%m%d"' 20230229
expect_failure feb31_2024 'GMT_TIME, "", "%Y%m%d"' 20240231
expect_failure apr31_2024 'GMT_TIME, "", "%Y%m%d"' 20240431
expect_failure feb29_1900 'GMT_TIME, "", "%Y%m%d"' 19000229
expect_failure yyyymmdd_bad 'YYYYMMDD_TIME, "", "%Y%m%d"' 20230229

# A date that is not a date at all is not an error, it is a field we
# cannot read, so the record simply has no date.
expect_no_time month13 'GMT_TIME, "", "%Y%m%d"' 20231301

# The control: the same field with a date that exists.
expect_time feb28_2023 'GMT_TIME, "", "%Y%m%d"' 20230228 '2023-02-28T00:00:00Z'
expect_time feb29_2024 'GMT_TIME, "", "%Y%m%d"' 20240229 '2024-02-29T00:00:00Z'
expect_time feb29_2000 'GMT_TIME, "", "%Y%m%d"' 20000229 '2000-02-29T00:00:00Z'

# A time with no date is a time of day, not an instant.  GPX can only
# say an instant, so it says nothing: there is no date in the output,
# and in particular no 1970-01-01.
expect_no_time time_only 'LOCAL_TIME, "", "%H:%M:%S"' '12:34:56'

# The time of day itself is not lost: a format that can say a time of
# day says it.
expect_time_of_day time_only_xcsv 'LOCAL_TIME, "", "%H:%M:%S"' '12:34:56' '12:34:56'

if [ "$failures" -ne 0 ]; then
	echo "$failures of $checks bad date cases failed."
	exit 1
fi
echo "All $checks bad date cases passed."
exit 0

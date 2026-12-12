/*
    Copyright (C) 2002 Alex Mottram (geo_alexm at cox-internet.com)
    Copyright (C) 2002-2014 Robert Lipe

    This program is free software; you can redistribute it and/or modify
    it under the terms of the GNU General Public License as published by
    the Free Software Foundation; either version 2 of the License, or
    (at your option) any later version.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details.

    You should have received a copy of the GNU General Public License
    along with this program; if not, write to the Free Software
    Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA  02110-1301, USA.

 */

#ifndef CSV_UTIL_H_INCLUDED_
#define CSV_UTIL_H_INCLUDED_

#include <string>                       // for string
#include <string_view>                  // for std::string_view
#include <vector>                       // for vector

#include "defs.h"
#include "src/core/gbtypes.h"          // for gb::string"


/* function prototypes */

gb::string
csv_stringclean(const gb::string& source, const gb::string& to_nuke);

gb::string
csv_stringtrim(const gb::string& string, const gb::string& enclosure, int strip_max);
gb::string
csv_enquote(const gb::string& str, const gb::string& enclosure);
gb::string
csv_dequote(const gb::string& string, const gb::string& enclosure);

enum class CsvQuoteMethod {historic, rfc4180};

std::vector<gb::string>
csv_linesplit(const gb::string& string, const gb::string& delimited_by,
              const gb::string& enclosed_in, int line_no, CsvQuoteMethod method = CsvQuoteMethod::historic,
              bool* delimiter_detected = nullptr);

int
dec_to_intdeg(double d);

double
intdeg_to_dec(int ideg);

double
decdir_to_dec(const char* decdir);

double
ddmmdir_to_degrees(const char* ddmmdir);

void
human_to_dec(const gb::string& instr, double* outlat, double* outlon, int which, int line_no = 0);

gb::string
dec_to_human(std::string_view format, std::string_view dirs, double val);

// True if format is a template dec_to_human() can honor.  This is the one
// place the rules of the ddmm dialect live: the style reader calls it so
// that a bad template is reported while the style is being read, and
// dec_to_human() calls it so that a template from anywhere else is checked
// too.  On failure, *reason (if given) is set to a phrase that fits in
// "the format string <reason>".
bool
ddmm_format_is_valid(std::string_view format, std::string* reason);


#endif // CSV_UTIL_H_INCLUDED_

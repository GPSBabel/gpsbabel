/*

    Format converter module skeleton.

    Steps to create a new format.

    1) Copy format_skeleton.h, format_skeleton.cc to <your_format_name>.h,
       <your_format_name>.cc
    2) Rename all format_skeleton tokens to <your_format_name>.
    3) Replace the fictional name and address in the Copyright section below.
       ** As your work is likely built on the work of others, please retain
       the original line. **
    4) Create a new entry in vec_list in vecs.cc. You are strongly encouraged
       to use
       a dynamic format, i.e. one that uses &fmtfactory<FormatSkeletonFormat>.
       Add the include for your .h file.
       An example entry in vec_list would be:
    {
      nullptr,
      "skel",
      ".skel",
      "Format Skeleton",
      nullptr,
      &fmtfactory<FormatSkeletonFormat>
    },
    5) Add entries to SOURCES, HEADERS and TESTS in CMakeLists.txt
    6) Add a small test script for your format to
       testo.d/<your_format_name>.test.  Add sample files (it's better when
       they're created by the "real" application and not our own output) to
       reference/ along with files of expected output in a well supported
       (preferably non-binary) format.  Note that 'now' timestamps are
       suppressed or locked to Jan 1, 1970 so they're reproducible.  This
       allows users of different OSes and hardware to exercise your module.
       You can either run testo directly or build the check target (cmake
       --build <dir> --target check).  If you did an out of source build
       and you use the testo script you will need to use the -p option to
       tell it where the gpsbabel executable you built is.
    7) It will be necessary to update some of the reference files of the
       serailization.test for your format and any options your format defined.
       If you pass testo the -d flag it will save the test output which can
       be useful to update the associated reference file.
    8) Add documentation in xmldoc/formats/<your_format_name>.xml and
       for each option in your format
       xmldoc/formats/options/<your_format_name>-<option-name>.xml.
       You can build the target gpsbabel.pdf (cmake --build <dir> --target
       gpsbabel.pdf) and check the assembled document.  If you build
       gpsbabel.pdf the build will create properly named empty files for
       your format in the source tree xmldoc/formats and each option in
       xmldoc/format/options if they don't already exist, then you can
       fill them in.  Make sure your information appears in the document.
       If you create a file with an unexpected name it will not be used!

    Copyright (C) YYYY John Doe, anybody@wherever.com
    Copyright (C) 2001-YYYY Robert Lipe, robertlipe+source@gpsbabel.org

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

#include "format_skeleton.h"

#include <QString>

#include "defs.h"


/*******************************************************************************
* %%%        global callbacks called by gpsbabel main process              %%% *
*******************************************************************************/

void FormatSkeletonFormat::rd_init(std::string_view fname)
{
//	fin = gbfopen(fname, "r");
}

void FormatSkeletonFormat::rd_deinit()
{
//	gbfclose(fin);
}

void FormatSkeletonFormat::read()
{
//	your special code to extract waypoint, route and track
//	information from gbfile "fin"
//
// Sample text-file read code:
//	char *s;
//	while ((s = gbfgetstr(fin))) {
//		do_anything(s);
//	}
//
//
// For waypoints:
//         while (have waypoints) {
//                 waypoint = new waypoint
//                 populate waypoint
//                 waypt_add(waypoint);
//         }
//
// For routes:
//
//         route = new route_head;
//         populate struct route_hdr
//	   route_add_head(route);
//         while (have more routepoints) {
//                 waypoint = new waypoint
//                 populate waypoint
//                 route_add_wpt(route, waypoint)
//         }
//
// Tracks are just like routes, except the word "track" replaces "routes".
//
}

void FormatSkeletonFormat::wr_init(std::string_view fname)
{
//	fout = gbfopen(fname, "w");
}

void FormatSkeletonFormat::wr_deinit()
{
//	gbfclose(fout);
}

void FormatSkeletonFormat::write()
{
// Here is how you register callbacks for all waypoints, routes, tracks.
// waypt_disp_all(waypt)
// route_disp_all(head, tail, rtept);
// track_disp_all(head, tail, trkpt);
// You can use lambdas to connect to non-static member functions.
// For example, if track_hdr, track_tlr, and track_disp
// are non-static member functions of your format, you can utilize them
// like this:
//  auto track_hdr_lambda = [this](const route_head* rte)->void {
//    track_hdr(rte);
//  };
//  auto track_tlr_lambda = [this](const route_head* rte)->void {
//    track_tlr(rte);
//  };
//  auto track_disp_lambda = [this](const Waypoint* waypointp)->void {
//    track_disp(waypointp);
//  };
//  track_disp_all(track_hdr_lambda, track_tlr_lambda, track_disp_lambda);
}

void
FormatSkeletonFormat::exit(void)		/* optional */
{
}

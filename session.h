/*

    GPSBabel session (format session) management
    Copyright (C) 2008 Olaf Klein, o.b.klein@gpsbabel.org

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

#ifndef SESSION_H_INCLUDED_
#define SESSION_H_INCLUDED_

#include <utility>

#include "src/core/gbtypes.h"

struct session_t {
public:
  gb::string name;					/* in normal case the name of a format */
  gb::string filename;			/* used file within format */

public:
  session_t(gb::string name_p, gb::string filename_p) : name{std::move(name_p)}, filename{std::move(filename_p)} {}
};

void session_init();
void session_exit();

void start_session(const gb::string& name, const gb::string& filename);
const session_t* curr_session();

#endif  // SESSION_H_INCLUDED_

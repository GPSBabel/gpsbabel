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

#include <vector>

#include "defs.h"
#include "session.h"


static std::vector<session_t> session_list;

void
session_init()
{
  session_list.clear();
}

void
session_exit()
{
  session_list.clear();
}

void
start_session(const gb::string& name, const gb::string& filename)
{
  session_list.emplace_back(name, filename);
}

const session_t*
curr_session()
{
  if (!session_list.empty()) {
    return &session_list.back();
  } else {
    gbFatal("Attempt to fetch session outside of session range.\n");
  }
}

/* non public functions */


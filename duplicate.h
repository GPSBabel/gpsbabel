/*
    exact duplicate point filter utility.

    Copyright (C) 2002-2023 Robert Lipe, robertlipe+source@gpsbabel.org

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

#ifndef DUPLICATE_H_INCLUDED_
#define DUPLICATE_H_INCLUDED_

#include <vector>   // for std::vector

#include "defs.h"    // for ARGTYPE_BOOL, Waypoint (ptr only)
#include "filter.h"  // for Filter
#include "option.h"  // for OptionBool

#if FILTERS_ENABLED

class DuplicateFilter:public Filter
{
public:
  std::vector<arglist_t>* get_args() override
  {
    return &args;
  }
  void init() override;
  void process() override;

private:
  OptionBool snopt;
  OptionBool lcopt;
  OptionBool purge_duplicates;
  OptionBool correct_coords;

  std::vector<arglist_t> args = {
    { .argstring = "shortname", .argval = &snopt, .helpstring = "Suppress duplicate waypoints based on name", .defaultvalue = nullptr, .argtype = ARGTYPE_BEGIN_REQ | ARGTYPE_BOOL },
    { .argstring = "location", .argval = &lcopt, .helpstring = "Suppress duplicate waypoint based on coords", .defaultvalue = nullptr, .argtype = ARGTYPE_END_REQ | ARGTYPE_BOOL },
    { .argstring = "all", .argval = &purge_duplicates, .helpstring = "Suppress all instances of duplicates", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "correct", .argval = &correct_coords, .helpstring = "Use coords from duplicate points", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
  };

};
#endif
#endif // DUPLICATE_H_INCLUDED_

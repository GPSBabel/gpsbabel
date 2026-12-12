/*
    Inside/Outside polygon filter

    Copyright (C) 2002 Robert Lipe, robertlipe+source@gpsbabel.org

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

#ifndef POLYGON_H_INCLUDED_
#define POLYGON_H_INCLUDED_

#include <vector>   // for std::vector

#include "defs.h"    // for arglist_t, ARGTYPE_BOOL, ARGTYPE_FILE
#include "filter.h"  // for Filter
#include "option.h"  // for OptionBool, OptionString

#if FILTERS_ENABLED

class PolygonFilter:public Filter
{
public:
  std::vector<arglist_t>* get_args() override
  {
    return &args;
  }
  void process() override;

private:
  /* Types */

  struct extra_data {
    unsigned short state;
    unsigned short override;
  };

  /* Member Functions */

  static void polytest(double lat1, double lon1,
                       double lat2, double lon2,
                       double wlat, double wlon,
                       unsigned short* state, bool first, bool last);

  /* Data Members */

  OptionString polyfileopt;
  OptionBool exclopt;

  std::vector<arglist_t> args = {
    { .argstring = "file", .argval = &polyfileopt, .helpstring = "File containing vertices of polygon", .defaultvalue = nullptr, .argtype = ARGTYPE_FILE | ARGTYPE_REQUIRED },
    { .argstring = "exclude", .argval = &exclopt, .helpstring = "Exclude points inside the polygon", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
  };

};
#endif // FILTERS_ENABLED
#endif // POLYGON_H_INCLUDED_

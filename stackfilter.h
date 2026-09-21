/*
    Stack filter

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

#ifndef STACKFILTER_H_INCLUDED_
#define STACKFILTER_H_INCLUDED_

#include <vector>   // for std::vector

#include "defs.h"    // for ARGTYPE_BOOL, ARGTYPE_BEGIN_EXCL
#include "filter.h"  // for Filter
#include "option.h"  // for OptionBool, OptionString

#if FILTERS_ENABLED

class StackFilter:public Filter
{
public:
  std::vector<arglist_t>* get_args() override
  {
    return &args;
  }
  void init() override;
  void process() override;
  void deinit() override;
  void exit() override;

private:
  OptionBool opt_push;
  OptionBool opt_copy;
  OptionBool opt_pop;
  OptionBool opt_append;
  OptionBool opt_discard;
  OptionBool opt_replace;
  OptionBool opt_swap;
  OptionInt opt_depth;
  OptionBool nowarn;
  int  warnings_enabled = 1;
  int  swapdepth = 0;

  std::vector<arglist_t> args = {
    { .argstring = "push", .argval = &opt_push, .helpstring = "Push waypoint list onto stack", .defaultvalue = nullptr, .argtype = ARGTYPE_BEGIN_EXCL | ARGTYPE_BEGIN_REQ | ARGTYPE_BOOL },
    { .argstring = "pop", .argval = &opt_pop, .helpstring = "Pop waypoint list from stack", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "swap", .argval = &opt_swap, .helpstring = "Swap waypoint list with <depth> item on stack", .defaultvalue = nullptr, .argtype = ARGTYPE_END_EXCL | ARGTYPE_END_REQ | ARGTYPE_BOOL },
    { .argstring = "copy", .argval = &opt_copy, .helpstring = "(push) Copy waypoint list", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "append", .argval = &opt_append, .helpstring = "(pop) Append list", .defaultvalue = nullptr, .argtype = ARGTYPE_BEGIN_EXCL | ARGTYPE_BOOL },
    { .argstring = "discard", .argval = &opt_discard, .helpstring = "(pop) Discard top of stack", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL },
    { .argstring = "replace", .argval = &opt_replace, .helpstring = "(pop) Replace list (default)", .defaultvalue = nullptr, .argtype = ARGTYPE_END_EXCL | ARGTYPE_BOOL },
    { .argstring = "depth", .argval = &opt_depth, .helpstring = "(swap) Item to use (default=1)", .defaultvalue = nullptr, .argtype = ARGTYPE_INT, .minvalue = "0", .maxvalue = nullptr },
    { .argstring = "nowarn", .argval = &nowarn, .helpstring = "Suppress cleanup warning", .defaultvalue = nullptr, .argtype = ARGTYPE_BOOL | ARGTYPE_HIDDEN },
  };

  struct stack_elt
  {
    WaypointList waypts;
    RouteList routes;
    RouteList tracks;
    stack_elt* next{nullptr};
  };
  stack_elt* stack = nullptr;

};
#endif // FILTERS_ENABLED
#endif // STACKFILTER_H_INCLUDED_

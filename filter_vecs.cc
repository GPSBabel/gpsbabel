/*
    Describe vectors containing filter operations.

    Copyright (C) 2002-2014 Robert Lipe, robertlipe+source@gpsbabel.org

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

#include "filter_vecs.h"

#include <algorithm>        // for sort
#include <cassert>          // for assert
#include <cstdio>           // for printf
#include <format>
#include <iostream>
#include <string_view>      // for string_view
#include <type_traits>      // for is_base_of
#include <vector>           // for vector

#include "csv_util.h"       // for csv_linesplit

#include "arcdist.h"        // for ArcDistanceFilter
#include "bend.h"           // for BendFilter
#include "defs.h"           // for arglist_t, CSTR, xfree, ARGTYPE_HIDDEN, gbFatal, global_options, global_opts, ARGTYPE_REQUIRED
#include "discard.h"        // for DiscardFilter
#include "duplicate.h"      // for DuplicateFilter
#include "filter.h"         // for Filter
#include "gbversion.h"      // for kWebDocDir
#include "height.h"         // for HeightFilter
#include "inifile.h"        // for inifile_readstr
#include "interpolate.h"    // for InterpolateFilter
#include "kalman.h"         // for KalmanFilter
#include "nukedata.h"       // for NukeDataFilter
#include "polygon.h"        // for PolygonFilter
#include "position.h"       // for PositionFilter
#include "radius.h"         // for RadiusFilter
#include "resample.h"       // for ResampleFilter
#include "reverse_route.h"  // for ReverseRouteFilter
#include "smplrout.h"       // for SimplifyRouteFilter
#include "sort.h"           // for SortFilter
#include "stackfilter.h"    // for StackFilter
#include "swapdata.h"       // for SwapDataFilter
#include "trackfilter.h"    // for TrackFilter
#include "transform.h"      // for TransformFilter
#include "validate.h"       // for ValidateFilter
#include "vecs.h"           // for Vecs

template <typename T>
Filter* fltfactory()
{
  static_assert(std::is_base_of_v<Filter, T>, "T must be derived from Filter");
  return new T();
}

struct FilterVecs::Impl {
  StackFilter stackfilt;

  const std::vector<fl_vecs_t> filter_vec_list = {
#if FILTERS_ENABLED
    {
      nullptr,
      "arc",
      "Include Only Points Within Distance of Arc",
      &fltfactory<ArcDistanceFilter>
    },
    {
      nullptr,
      "bend",
      "Add points before and after bends in routes",
      &fltfactory<BendFilter>
    },
    {
      nullptr,
      "discard",
      "Remove unreliable points with high hdop or vdop",
      &fltfactory<DiscardFilter>
    },
    {
      nullptr,
      "duplicate",
      "Remove Duplicates",
      &fltfactory<DuplicateFilter>
    },
    {
      nullptr,
      "interpolate",
      "Interpolate between trackpoints",
      &fltfactory<InterpolateFilter>
    },
    {
      nullptr,
      "kalman",
      "Kalman track filter",
      &fltfactory<Kalman>
    },
    {
      nullptr,
      "nuketypes",
      "Remove all waypoints, tracks, or routes",
      &fltfactory<NukeDataFilter>
    },
    {
      nullptr,
      "polygon",
      "Include Only Points Inside Polygon",
      &fltfactory<PolygonFilter>
    },
    {
      nullptr,
      "position",
      "Remove Points Within Distance",
      &fltfactory<PositionFilter>
    },
    {
      nullptr,
      "radius",
      "Include Only Points Within Radius",
      &fltfactory<RadiusFilter>
    },
    {
      nullptr,
      "resample",
      "Resample Track",
      &fltfactory<ResampleFilter>
    },
    {
      nullptr,
      "simplify",
      "Simplify routes",
      &fltfactory<SimplifyRouteFilter>
    },
    {
      nullptr,
      "sort",
      "Rearrange waypoints, routes and/or tracks by resorting",
      &fltfactory<SortFilter>
    },
    {
      &stackfilt,
      "stack",
      "Save and restore waypoint lists",
      nullptr
    },
    {
      nullptr,
      "reverse",
      "Reverse stops within routes",
      &fltfactory<ReverseRouteFilter>
    },
    {
      nullptr,
      "track",
      "Manipulate track lists",
      &fltfactory<TrackFilter>
    },
    {
      nullptr,
      "transform",
      "Transform waypoints into a route, tracks into routes, ...",
      &fltfactory<TransformFilter>
    },
    {
      nullptr,
      "height",
      "Manipulate altitudes",
      &fltfactory<HeightFilter>
    },
    {
      nullptr,
      "swap",
      "Swap latitude and longitude of all loaded points",
      &fltfactory<SwapDataFilter>
    },
    {
      nullptr,
      "validate",
      "Validate internal data structures",
      &fltfactory<ValidateFilter>
    }
#elif defined (MINIMAL_FILTERS)
    {
      nullptr,
      "track",
      "Manipulate track lists",
      &fltfactory<TrackFilter>
    }
#endif
  };
};

FilterVecs& FilterVecs::Instance()
{
  static Impl impl;
  static FilterVecs instance(&impl);
  return instance;
}

void FilterVecs::prepare_filter(const fltinfo_t& fltdata)
{
  std::vector<arglist_t>* args = fltdata->get_args();

  Vecs::validate_options(fltdata.options, args, fltdata.fltname);

  /* step 1: initialize by inifile or default values */
  if (args && !args->empty()) {
    for (auto& arg : *args) {
      auto temp = inifile_readstr(global_opts.inifile, std::string_view(fltdata.fltname), std::string_view(arg.argstring ? arg.argstring : ""));
      if (!temp.has_value()) {
        temp = inifile_readstr(global_opts.inifile, "Common filter settings", std::string_view(arg.argstring ? arg.argstring : ""));
      }
      if (!temp.has_value()) {
        Vecs::assign_option(fltdata.fltname, arg, arg.defaultvalue ? std::optional<std::string_view>(arg.defaultvalue) : std::nullopt, true);
      } else {
        Vecs::assign_option(fltdata.fltname, arg, *temp, true);
      }
    }
  }

  /* step 2: override settings with command-line values */
  if (!fltdata.options.empty()) {
    if (args && !args->empty()) {
      for (auto& arg : *args) {
        const auto opt = Vecs::get_option(fltdata.options, arg.argstring);
        if (opt.has_value()) {
          Vecs::assign_option(fltdata.fltname, arg, *opt, false);
        }
      }
    }
  }

  if (global_opts.debug_level >= 1) {
    Vecs::disp_vec_options(fltdata.fltname, args);
  }

}

FilterVecs::fltinfo_t FilterVecs::find_filter_vec(const gb::string& fltargstring)
{
  auto options = csv_linesplit(fltargstring, ",", "", 0);
  if (options.empty()) {
    gbFatal("A filter name is required.\n");
  }
  const gb::string fltname = options.front();
  options.erase(options.begin());

  for (const auto& vec : d_ptr_->filter_vec_list) {
    if (!gb::case_ignore_equal(fltname, vec.name)) {
      continue;
    }

    return {vec.vec, vec.name, options, vec.factory};
  }

  /*
   * Not found.
   */
  return {};
}

void FilterVecs::free_filter_vec(Filter* flt)
{
  Vecs::free_options(flt->get_args());
}

void FilterVecs::init_filter_vec(Filter* flt, const gb::string& fltname)
{
  std::vector<arglist_t>* args = flt->get_args();
  if (args && !args->empty()) {
    for (auto& arg : *args) {
      if (arg.argval != nullptr) {
        arg.argval->reset();
        gb::string id = gb::string::asprintf("%s(%s)", fltname, arg.argstring);
        arg.argval->init(id);
      }
    }
  }
}

void FilterVecs::init_filter_vecs()
{
  for (const auto& vec : d_ptr_->filter_vec_list) {
    if (vec.vec != nullptr) {
      init_filter_vec(vec.vec, vec.name);
    }
  }
}

void FilterVecs::exit_filter_vec(Filter* flt)
{
    (flt->exit)();
    Vecs::free_options(flt->get_args());
}

void FilterVecs::exit_filter_vecs()
{
  for (const auto& vec : d_ptr_->filter_vec_list) {
    if (vec.vec != nullptr) {
      exit_filter_vec(vec.vec);
    }
  }
}

/*
 *  Display the available formats in a format that's easy for humans to
 *  parse for help on available command line options.
 */
void FilterVecs::disp_filter_vec(const gb::string& vecname) const
{
  for (const auto& vec : d_ptr_->filter_vec_list) {
    /*
     * Display info for all filter is vecname is empty,
     * otherwise just display info for the matching filter.
     */
    if (!vecname.empty() && !gb::case_ignore_equal(vecname, vec.name)) {
      continue;
    }
    Filter* flt = (vec.factory != nullptr)? vec.factory() : vec.vec;
    std::cout << std::format("\t{:<20.20}  {:<50.50}\n",
                             vec.name, vec.desc);
    const std::vector<arglist_t>* args = flt->get_args();
    if (args) {
      for (const auto& arg : *args) {
        if (!(arg.argtype & ARGTYPE_HIDDEN)) {
          std::cout << std::format("\t  {:<18.18}    {:<.50} {}\n",
                                   arg.argstring ? arg.argstring : "",
                                   arg.helpstring ? arg.helpstring : "",
                                   (arg.argtype & ARGTYPE_REQUIRED) ? "(required)" : "");
        }
      }
    }
    if (vec.factory != nullptr) {
      delete flt;
    }
  }
}

void FilterVecs::disp_help_url(const fl_vecs_t& vec, const arglist_t* arg)
{
  std::cout << std::format("\t{}/filter_{}.html", gpsbabel::kWebDocDir, vec.name);
  if (arg) {
    std::cout << std::format("#fmt_{}_o_{}", vec.name, arg->argstring ? arg->argstring : "");
  }
}

void FilterVecs::disp_v1(const fl_vecs_t& vec)
{
  Filter* flt = (vec.factory != nullptr)? vec.factory() : vec.vec;
  disp_help_url(vec, nullptr);
  std::cout << '\n';
  const std::vector<arglist_t>* args = flt->get_args();
  if (args) {
    for (const auto& arg : *args) {
      if (!(arg.argtype & ARGTYPE_HIDDEN)) {
        std::cout << std::format("option\t{}\t{}\t{}\t{}\t{}\t{}\t{}",
                                 vec.name,
                                 arg.argstring ? arg.argstring : "",
                                 arg.helpstring ? arg.helpstring : "",
                                 Vecs::name_option(arg.argtype),
                                 arg.defaultvalue ? arg.defaultvalue : "",
                                 arg.minvalue ? arg.minvalue : "",
                                 arg.maxvalue ? arg.maxvalue : "");
        disp_help_url(vec, &arg);
        std::cout << '\n';
      }
    }
  }
  if (vec.factory != nullptr) {
    delete flt;
  }
}

/*
 *  Display the available formats in a format that's easy to machine
 *  parse.   Typically invoked by programs like graphical wrappers to
 *  determine what formats are supported.
 */
void FilterVecs::disp_filters(int version) const
{
  auto sorted_filter_vec_list = d_ptr_->filter_vec_list;

  auto alpha = [](const fl_vecs_t& a, const fl_vecs_t& b)->bool {
    return gb::case_ignore_compare(a.desc, b.desc) < 0;
  };

  std::sort(sorted_filter_vec_list.begin(), sorted_filter_vec_list.end(), alpha);

  switch (version) {
  case 0:
  case 1:
    for (const auto& vec : sorted_filter_vec_list) {
      if (version == 0) {
        std::cout << std::format("{}\t{}\n", vec.name, vec.desc);
      } else {
        std::cout << std::format("{}\t{}", vec.name, vec.desc);
        disp_v1(vec);
      }
    }
    break;
  default:
    ;
  }
}

bool FilterVecs::validate_filter_vec(const fl_vecs_t& vec)
{
  Filter* flt = (vec.factory != nullptr)? vec.factory() : vec.vec;
  bool ok = Vecs::validate_args(vec.name, flt->get_args());
  if (vec.factory != nullptr) {
    delete flt;
  }

  return ok;
}

bool FilterVecs::validate_filters() const
{
  bool ok = true;

  for (const auto& vec : d_ptr_->filter_vec_list) {
    ok = validate_filter_vec(vec) && ok;
  }

  return ok;
}

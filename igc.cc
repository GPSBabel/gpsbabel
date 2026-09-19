/*
 * FAI/IGC data format translation.
 *
 * Refer to Appendix 1 of
 * http://www.fai.org:81/gliding/gnss/tech_spec_gnss.asp for the
 * specification of the IGC data format.  This translation code was
 * written when the latest amendment list for the specification was AL6.
 *
 * Copyright (C) 2004 Chris Jones
 *
 * This program is free software; you can redistribute it and/or modify it
 * under the terms of the GNU General Public License as published by the
 * Free Software Foundation; either version 2 of the License, or (at your
 * option) any later version.
 *
 * This program is distributed in the hope that it will be useful, but
 * WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
 * General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License along
 * with this program; if not, write to the Free Software Foundation, Inc.,
 * 51 Franklin Street, Fifth Floor, Boston, MA  02110-1301, USA.
 */

#include "igc.h"

#include <cassert>              // for assert
#include <charconv>
#include <cmath>                // for fabs, lround
#include <cstdio>               // for sscanf, printf, snprintf, size_t
#include <cstdlib>              // for labs, ldiv, ldiv_t, abs
#include <cstring>              // for strcmp, strlen, strtok, strcat, strchr, strcpy, strncat
#include <format>
#include <iterator>             // for reverse_iterator, operator==, prev, next
#include <optional>             // for optional
#include <tuple>                // for std::make_tuple

#include "formspec.h"           // for FormatSpecificData, kFsIGC
#include "gbfile.h"             // for gbfprintf, gbfclose, gbfopen, gbfputs, gbfgetstr, gbfile
#include "grtcirc.h"            // for RAD, gcdist, radtometers
#include "src/core/logging.h"



#define HDRMAGIC "IGCHDRS"
#define HDRDELIM "~"
#define DATEMAGIC "IGCDATE"

/*
 * See if two lat/lon pairs are approximately equal.
 * @param  lat1  The latitude of coordinate pair 1
 * @param  lon1  The longitude of coordinate pair 1
 * @param  lat2  The latitude of coordinate pair 2
 * @param  lon2  The longitude of coordinate pair 2
 * @retval  1  The coordinates are approximately equal
 * @retval  0  The coordinates are significantly different
 */
bool IgcFormat::coords_match(double lat1, double lon1, double lat2, double lon2)
{
  return (fabs(lat1 - lat2) < 0.0001 && fabs(lon1 - lon2) < 0.0001);
}

/*************************************************************************************************
 * Input file processing
 */

/*
 * Get an IGC record from the input file
 * @param  rec  Caller allocated storage for the record.  At least kMaxRecLen chars must be allocated.
 * @return the record type.  rec_none on EOF, rec_bad on fgets() or parse error.
 */
IgcFormat::igc_rec_type_t IgcFormat::get_record(char** rec) const
{
  char* c;
retry:
  *rec = c = gbfgetstr(file_in);
  if (c == nullptr) {
    return rec_none;
  }

  size_t len = strlen(c);

  /* Trackwiev writes (bogus) blank links between each record */
  if (len == 0) {
    goto retry;
  }

  if (len < 3 || c[0] < 'A' || c[0] > 'Z') {
    gbWarning("bad input record: '%s'\n", c);
    return rec_bad;
  }
  return (igc_rec_type_t) c[0];
}

void IgcFormat::rd_init(std::string_view fname)
{
  char* ibuf;

  file_in = gbfopen(fname, "r");
  // File must begin with a manufacturer/ID record
  if (get_record(&ibuf) != rec_manuf_id || sscanf(ibuf, "A%3[A-Z]", manufacturer) != 1) {
    gbFatal(FatalMsg() << fname << " is not an IGC file");
  }
}

void IgcFormat::rd_deinit()
{
  gbfclose(file_in);
}

/**
 * Handle pre- or post-flight task declarations.
 * A route is created for each set of waypoints in a task declaration.
 * @param rec A single task record
 */
void IgcFormat::TaskRecordReader::igc_task_rec(const char* rec)
{
  unsigned int lat_deg;
  unsigned int lat_min;
  unsigned int lat_frac;
  unsigned int lon_deg;
  unsigned int lon_min;
  unsigned int lon_frac;
  char lat_hemi[2];
  char lon_hemi[2];
  char tmp_str[kMaxRecLen];

  // First task record identifies the task to follow
  if (state_t::id == state) {
    char task_num[5];
    char flight_date[7];
    char task_desc[kMaxRecLen];
    task_desc[0] = '\0';
    int day;
    int month;
    int year;
    int hour;
    int minute;
    int second;
    if (sscanf(rec, "C%2d%2d%2d%2d%2d%2d%6[0-9]%4c%2u%78[^\r]\r\n",
               &day, &month, &year,
               &hour, &minute, &second,
               flight_date, task_num, &num_tp, task_desc) < 9) {
      gbFatal("task id (C) record parse error A. \n'%s'\n", rec);
    }
    task_num[4] = '\0';
    if (year < 70) {
      year += 2000;
    } else {
      year += 1900;
    }
    creation = gb::DateTime(gb::Date(year, month, day), gb::Time(hour, minute, second));
    if (!creation.isValid()) {
      gbFatal("bad date time\n%s\n", rec);
    }

    // Create a route to store the task data in.
    rte_head = new route_head;
    rte_head->rte_name = task_num;
    rte_head->rte_desc = std::format("{}{}: {}", DATEMAGIC, static_cast<const char*>(flight_date), static_cast<const char*>(task_desc));
    route_add_head(rte_head);
    state = state_t::takeoff;
    return;
  }
  // Get the waypoint
  tmp_str[0] = '\0';
  if (sscanf(rec, "C%2u%2u%3u%1[NS]%3u%2u%3u%1[WE]%78[^\r]\r\n",
             &lat_deg, &lat_min, &lat_frac, lat_hemi,
             &lon_deg, &lon_min, &lon_frac, lon_hemi, tmp_str) < 8) {
    gbFatal("task waypoint (C) record parse error\n%s\n", rec);
  }

  auto* wpt = new Waypoint;
  wpt->latitude = ('N' == lat_hemi[0] ? 1 : -1) *
                  (lat_deg + (lat_min * 1000 + lat_frac) / 1000.0 / 60);

  wpt->longitude = ('E' == lon_hemi[0] ? 1 : -1) *
                   (lon_deg + (lon_min * 1000 + lon_frac) / 1000.0 / 60);

  wpt->SetCreationTime(creation);
  wpt->description = tmp_str;

  // Name the waypoint according to the order of the task record
  switch (state) {
  case state_t::takeoff:
    wpt->shortname = "TAKEOFF";
    state = state_t::start;
    break;

  case state_t::start:
    wpt->shortname = "START";
    tp_ct = 0;
    state = state_t::turnpoint;
    break;

  case state_t::turnpoint:
    if (++tp_ct == num_tp) {
      state = state_t::finish;
    }
    wpt->shortname = std::format("TURN{:02d}", tp_ct);
    break;

  case state_t::finish:
    wpt->shortname = "FINISH";
    state = state_t::landing;
    break;

  case state_t::landing:
    wpt->shortname = "LANDING";
    state = state_t::id;
    break;

  default:
    gbFatal("task id (C) record internal error B\n%s\n", rec);
    break;
  }

  // Zero lat and lon indicates an unknown waypoint
  if (coords_match(wpt->latitude, wpt->longitude, 0.0, 0.0)) {
    delete wpt;
    return;
  }
  route_add_wpt(rte_head, wpt);
}

void IgcFormat::read()
{
  char* ibuf;
  int hours;
  int mins;
  int secs;
  unsigned int lat_deg;
  unsigned int lat_min;
  unsigned int lat_frac;
  unsigned int lon_deg;
  unsigned int lon_min;
  unsigned int lon_frac;
  char lat_hemi[2];
  char lon_hemi[2];
  char validity;
  route_head* pres_head = nullptr;
  route_head* gnss_head = nullptr;
  int pres_alt;
  int gnss_alt;
  char pres_valid = 0;
  char gnss_valid = 0;
  Waypoint* pres_wpt = nullptr;
  Waypoint* gnss_wpt = nullptr;
  gb::Date date;
  gb::Time prev_tod;
  gb::Time tod;
  char tmp_str[20];
  char* hdr_data;
  char trk_desc[kMaxDescLen + 1];
  TaskRecordReader task_record_reader;
  int current_line = 1; // For error reporting. Line numbering is off by one for some reason.
  std::vector<std::tuple<gb::string, igc_ext_type_t, int, int, double>> ext_types_list;

  strcpy(trk_desc, HDRMAGIC HDRDELIM);

  while (true) {
    if (global_opts.debug_level >= 8) {
      gbDebug("Processing IGC file line %i\n", current_line);
    }
    igc_rec_type_t rec_type = get_record(&ibuf);
    current_line++;
    std::string_view ibuf_sv(ibuf ? ibuf : "");
    switch (rec_type) {
    case rec_manuf_id:
      // Manufacturer/ID record already found in rd_init().
      gbWarning("duplicate manufacturer/ID record\n");
      break;

    case rec_header:
      // Get the header sub type
      if (sscanf(ibuf, "H%*1[FOPS]%3s", tmp_str) != 1) {
        gbFatal("header (H) record parse error\n%s\n%s\n", ibuf, tmp_str);
      }
      // Optional long name of record sub type is followed by a
      // colon.  Actual header data follows that.
      if (nullptr == (hdr_data = strchr(ibuf, ':'))) {
        hdr_data = ibuf + 5;
      } else {
        hdr_data++;
      }

      // Date sub type
      if (strcmp(tmp_str, "DTE") == 0) {
        int day;
        int month;
        int year;
        if (sscanf(hdr_data, "%2d%2d%2d", &day, &month, &year) != 3) {
          gbFatal("date (H) record parse error\n'%s'\n", ibuf);
        }
        if (year < 70) {
          year += 2000;
        } else {
          year += 1900;
        }
        date = gb::Date(year, month, day);
        if (!date.isValid()) {
          gbFatal("bad date\n%s\n", ibuf);
        }
      } else {
        // Store other header data in the track descriptions
        if (strlen(trk_desc) < kMaxDescLen) {
          size_t remain = kMaxDescLen - strlen(trk_desc);
          strncat(trk_desc, ibuf, remain);
          remain = kMaxDescLen - strlen(trk_desc);
          strncat(trk_desc, HDRDELIM, remain);
        }
      }
      break;

    case rec_fix: {
      // Date must appear in file before the first fix record
      if (!date.isValid()) {
        gbFatal("bad date\n");
      }
      // Create a track for pressure altitude waypoints
      if (!pres_head) {
        pres_head = new route_head;
        pres_head->rte_name = kPresTrkName;
        pres_head->rte_desc = trk_desc;
        track_add_head(pres_head);
      }
      // Create a second track for GNSS altitude waypoints
      if (!gnss_head) {
        gnss_head = new route_head;
        gnss_head->rte_name = kGNSSTrkName;
        gnss_head->rte_desc = trk_desc;
        track_add_head(gnss_head);
      }
      // Create a waypoint from the fix record data
      if (sscanf(ibuf,
                 "B%2d%2d%2d%2u%2u%3u%1[NS]%3u%2u%3u%1[WE]%c%5d%5d",
                 &hours, &mins, &secs, &lat_deg, &lat_min, &lat_frac,
                 lat_hemi, &lon_deg, &lon_min, &lon_frac, lon_hemi,
                 &validity, &pres_alt, &gnss_alt) != 14) {
        gbFatal("fix (B) record parse error\n%s\n", ibuf);
      }
      pres_wpt = new Waypoint;

      pres_wpt->latitude = ('N' == lat_hemi[0] ? 1 : -1) *
                           (lat_deg + (lat_min * 1000 + lat_frac) / 1000.0 / 60);

      pres_wpt->longitude = ('E' == lon_hemi[0] ? 1 : -1) *
                            (lon_deg + (lon_min * 1000 + lon_frac) / 1000.0 / 60);

      tod = gb::Time(hours, mins, secs);
      if (!tod.isValid()) {
        gbFatal("bad time\n%s\n", ibuf);
      }

      // Increment date if we pass midnight UTC
      if (prev_tod.isValid() && (tod < prev_tod)) {
        date = date.addDays(1);
      }
      prev_tod = tod;

      /*
       * Parse any extension data present. If no extensions are used (unlikely,
       * but possible in the case of homebrew flight recorders), then skip the
       * whole thing.
      */
      if (!ext_types_list.empty()) {
        auto* fsdata = new igc_fsdata;
        if (global_opts.debug_level >= 7) {
          gbDebug("Record: %.*s\n", static_cast<int>(ibuf_sv.size()), ibuf_sv.data());
        }
        if (global_opts.debug_level >= 6) {
          gbDebug("Adding extension data:");
        }
        std::string dbg_line;
        for (const auto& [name, ext, start, len, factor] : ext_types_list) {
          int raw_val = 0;
          if (start >= 0 && static_cast<size_t>(start + len) <= ibuf_sv.size()) {
            std::from_chars(ibuf_sv.data() + start, ibuf_sv.data() + start + len, raw_val);
          }
          double ext_data = raw_val / factor;

          fsdata->set_value(ext, ext_data, pres_wpt);
          if (global_opts.debug_level >= 6) {
            dbg_line += std::format(" {}:{:f}", name, ext_data);
          }
        }
        if (!dbg_line.empty()) {
          Debug(6) << dbg_line;
        }
        pres_wpt->fs.FsChainAdd(fsdata);
      }

      pres_wpt->SetCreationTime(gb::DateTime(gb::Date(date.year(), date.month(), date.day()),
                                             gb::Time(tod.hour(), tod.minute(), tod.second())));

      // Add the waypoint to the pressure altitude track
      if (pres_alt) {
        pres_valid = 1;
        pres_wpt->altitude = pres_alt;
      } else {
        pres_wpt->altitude = unknown_alt;
      }
      track_add_wpt(pres_head, pres_wpt);
      // Add the same waypoint with GNSS altitude to the second
      // track
      gnss_wpt = new Waypoint(*pres_wpt);

      if (gnss_alt) {
        gnss_valid = 1;
        gnss_wpt->altitude = gnss_alt;
      } else {
        gnss_wpt->altitude = unknown_alt;
      }
      track_add_wpt(gnss_head, gnss_wpt);
      break;
    }

    case rec_task:
      // Create a route for each pre-flight declaration
      task_record_reader.igc_task_rec(ibuf);
      break;

    case rec_log_book:
      // Get the log book sub type
      if (sscanf(ibuf, "L%3s", tmp_str) != 1) {
        gbFatal("log book (L) record parse error\n'%s'\n", ibuf);
      }

      if (strcmp(tmp_str, "PFC") == 0) {
        // Create a route for each post-flight declaration
        task_record_reader.igc_task_rec(ibuf + 4);
        break;
      } else if (global_opts.debug_level >= 5) {
        if (strcmp(tmp_str, "OOI") == 0) {
          gbDebug("Observer Input> %s\n", ibuf + 4);
        } else if (strcmp(tmp_str, "PLT") == 0) {
          gbDebug("Pilot Input> %s\n", ibuf + 4);
        } else if (strcmp(tmp_str, manufacturer) == 0) {
          gbDebug("Manufacturer Input> %s\n", ibuf + 4);
        } else {
          gbDebug("Anonymous Input> %s\n", ibuf + 1);
        }
      }
      break;

    case rec_fix_defn: {
      // We need to scope this, or the compiler complains "transfer of control bypasses initialization of:"
      // Not sure exactly what that means... something something scoping and initialization.
      /*
       * The first three characters define the number of extensions present.
       * We don't particularly care about that. After that, every group of seven
       * bytes is 4 digits followed by three letters, specifying start end end
       * bytes of each extension, and the kind of extension (always three chars)
       * Building the list of (un)supported extensions isn't necessary if we aren't
       * producing debug output, but this case: is only done once per file.
       */

      std::vector<gb::string> unsupported_extensions;  // For determining how often unspported extensions exist
      std::vector<gb::string> supported_extensions;    // For debug output, determining how often supported extensions exist
      std::vector<gb::string> present_extensions;      // List of all extensions present in IGC file

      for (size_t i = 3; i + 7 <= ibuf_sv.size(); i += 7) {
        std::string_view extension_definition = ibuf_sv.substr(i, 7);
        std::string_view ext_type = extension_definition.substr(4, 3);
        present_extensions.emplace_back(ext_type);
        // -1 because IGC records are one-initialized and 0-based indices are used
        int begin = 0;
        int end = 0;
        std::from_chars(extension_definition.data(), extension_definition.data() + 2, begin);
        std::from_chars(extension_definition.data() + 2, extension_definition.data() + 4, end);
        begin -= 1;
        end -= 1;
        int len = end - begin + 1;
        gb::string name(ext_type);
        igc_ext_type_t ext = get_ext_type(ext_type);
        if (ext != igc_ext_type_t::ext_rec_unknown) {
          supported_extensions.push_back(name);
          bool enabled = *ext_option_map.at(ext);
          if (enabled) {
            int factor = get_ext_factor(ext);
            ext_types_list.emplace_back(name, ext, begin, len, factor);
          }
        } else {
          unsupported_extensions.push_back(name);
        }
      }
      if (global_opts.debug_level >= 1) {
        Debug(1) << "I record: " << ibuf_sv;
        Debug(1) << "Extensions present: " << gb::string::join(present_extensions, " ");
      }
      if (global_opts.debug_level >= 2) {
        Debug(2) << "Non-excluded extensions defined in I record:";
        Debug(2) << "(Note: IGC records are one-initialized. Offsets are zero-initialized.)";
        for (const auto& [name, ext, begin, len, factor] : ext_types_list) {
          Debug(2) << "   Extension " << name << " (" << int(ext) << "): Begin: " << begin << "; Length: " << len;
        }
        if (global_opts.debug_level >= 3) {
          Debug(3) << "Unsupported extensions (I will not ingest these, they are unsupported):\t"
                   << gb::string::join(unsupported_extensions, " ");
          Debug(3) << "Supported extensions (These are present in the I record and supported):\t"
                   << gb::string::join(supported_extensions, " ");
        }
      }
    }

    // These record types are discarded
    case rec_diff_gps:
    case rec_event:
    case rec_constel:
    case rec_security:
    case rec_extn_defn:
    case rec_extn_data:
      break;

    // No more records
    case rec_none:

      // Include pressure altitude track only if it has useful
      // altitude data or if it is the only track available.
      if (pres_head && !pres_valid && gnss_head) {
        track_del_head(pres_head);
        pres_head = nullptr;
      }
      // Include GNSS altitude track only if it has useful altitude
      // data or if it is the only track available.
      if (gnss_head && !gnss_valid && pres_head) {
        track_del_head(gnss_head);
      }
      // Dammit I hate early returns. I also hate while(true)
      // TODO: Fix this. (KV)
      return;		// All done so bail

    default:
    case rec_bad:
      gbFatal("failure reading file\n");
      break;
    }
  }
}

/*************************************************************************************************
 * Output file processing
 */

/*************************************************
 * Callbacks used to scan for specific track types
 */

void IgcFormat::detect_pres_track(const route_head* rh)
{
  if (rh->rte_name.startsWith(kPresTrkName)) {
    head = rh;
  }
}

void IgcFormat::detect_gnss_track(const route_head* rh)
{
  if (rh->rte_name.startsWith(kGNSSTrkName)) {
    head = rh;
  }
}

void IgcFormat::detect_other_track(const route_head* rh, int& max_waypt_ct)
{
  if (!head) {
    max_waypt_ct = 0;
  }
  // Find other track with the most waypoints
  if (rh->rte_waypt_ct() > max_waypt_ct &&
      (rh->rte_name.empty() ||
       (!rh->rte_name.startsWith(kPresTrkName) &&
        !rh->rte_name.startsWith(kGNSSTrkName)))) {
    head = rh;
    max_waypt_ct = rh->rte_waypt_ct();
  }
}

/*
 * Identify the pressure altitude and GNSS altitude tracks.
 * @param  pres_track  Set by the function to the pressure altitude track
 *                     head.  NULL if not found.
 * @param  gnss_track  Set by the function to the GNSS altitude track
 *                     head.  NULL if not found.
 */
void IgcFormat::get_tracks(const route_head** pres_track, const route_head** gnss_track)
{
  head = nullptr;
  auto detect_pres_track_lambda = [this](const route_head* rte)->void {
    detect_pres_track(rte);
  };
  track_disp_all(detect_pres_track_lambda, nullptr, nullptr);
  *pres_track = head;

  head = nullptr;
  auto detect_gnss_track_lambda = [this](const route_head* rte)->void {
    detect_gnss_track(rte);
  };
  track_disp_all(detect_gnss_track_lambda, nullptr, nullptr);
  *gnss_track = head;

  head = nullptr;
  int max_waypt_ct{};
  auto detect_other_track_lambda = [this, &max_waypt_ct](const route_head* rte)->void {
    detect_other_track(rte, max_waypt_ct);
  };
  track_disp_all(detect_other_track_lambda, nullptr, nullptr);

  if (!*pres_track && *gnss_track && head) {
    *pres_track = head;
  }

  if (!*gnss_track && head) {
    *gnss_track = head;
  }
}

/*************************************************
 * IGC string formatting functions
 */

gb::string IgcFormat::latlon2str(const Waypoint* wpt)
{
  // We use lround here because it:
  // "Returns the integral value that is nearest to x, with halfway cases rounded away from zero."
  // The halfway rounding cases of *printf are not precisely defined, and can vary with implementation.
  // We don't really care which way the halfway cases go, but we want them to go that way consistently
  // across implementations.
  // We also try to use a minimum of floating point arithmetic to minimize accumulated fp math errors.
  long lat_milliminutes = lround(wpt->latitude * 60000.0);
  long lon_milliminutes = lround(wpt->longitude * 60000.0);
  char lat_hemi = lat_milliminutes < 0 ? 'S' : 'N';
  char lon_hemi = lon_milliminutes < 0 ? 'W' : 'E';
  ldiv_t lat_digits = ldiv(labs(lat_milliminutes), 60000L);
  ldiv_t lon_digits = ldiv(labs(lon_milliminutes), 60000L);

  char str[18];
  if (snprintf(str, sizeof(str), "%02ld%05ld%c%03ld%05ld%c",
               lat_digits.quot, lat_digits.rem, lat_hemi, lon_digits.quot, lon_digits.rem, lon_hemi) != 17) {
    gbFatal("Bad waypoint format '%s'\n", str);
  }
  return str;
}

gb::string IgcFormat::date2str(const gb::DateTime& dt)
{
  gb::string str = dt.toUTC().toString("%d%m%y");
  if (str.size() != 6) {
    gbFatal(FatalMsg() << "Bad date format '" << str << "'");
  }
  return str;
}

gb::string IgcFormat::tod2str(const gb::DateTime& tod)
{
  gb::string str = tod.toUTC().toString("%H%M%S");
  if (str.size() != 6) {
    gbFatal(FatalMsg() << "Bad time of day format '" << str << "'");
  }
  return str;
}

/*
 * Write header records
 */
void IgcFormat::wr_header()
{
  const route_head* pres_track;
  const route_head* track;

  get_tracks(&pres_track, &track);
  if (!track && pres_track) {
    track = pres_track;
  }

  gb::DateTime date;
  if (track != nullptr) {
    // Date in header record is that of the first fix record
    date = track->waypoint_list.front()->GetCreationTime();
    if (!date.isValid()) {
      gbFatal("Bad track timestamp\n");
    }
  } else {
    // This is a bit silly, there aren't any tracks!
    assert(track_count() == 0);
    // During test, creation_time is 0 seconds since epoch
    // which gb::DateTime considers invalid but DateTime considers valid.
    date = current_time();
    assert(date.isValid() || gpsbabel_testmode());
  }

  gbfputs(std::format("HFDTE{}\r\n", date2str(date)), file_out);

  // Other header data may have been stored in track description
  if (track && track->rte_desc.startsWith(HDRMAGIC)) {
    std::string_view desc = std::string_view(track->rte_desc).substr(strlen(HDRMAGIC));
    size_t start = 0;
    while (start < desc.size()) {
      size_t end = desc.find(HDRDELIM, start);
      if (end == std::string_view::npos) {
        end = desc.size();
      }
      if (end > start) {
        gbfprintf(file_out, "%.*s\r\n", static_cast<int>(end - start), desc.data() + start);
      }
      start = end + 1;
    }
  } else {
    // IGC header info not found so synthesise it.
    gb::string pilot;
    // If a waypoint is supplied with a short name of "PILOT", use
    // its description as the pilot's name in the header.
    const Waypoint* wpt = find_waypt_by_name("PILOT");
    if ((nullptr != wpt) && !wpt->description.empty()) {
      pilot = wpt->description;
    } else {
      pilot = "Unknown";
    }
    gbfputs(std::format("HFPLTPILOT:{}\r\n", pilot), file_out);
  }
}

/*************************************************
 * Generation of IGC task declaration records
 */

void IgcFormat::wr_task_wpt_name(const Waypoint* wpt, const char* alt_name)
{
  std::string_view name = !wpt->description.empty() ? std::string_view(wpt->description)
                        : !wpt->shortname.empty()   ? std::string_view(wpt->shortname)
                                                    : std::string_view(alt_name);
  gbfputs(std::format("C{}{}\r\n", latlon2str(wpt), name), file_out);
}

void IgcFormat::wr_task_hdr(const route_head* rte, unsigned int task_num)
{
  unsigned char have_takeoff = 0;
  char flight_date[7] = "000000";
  char task_desc[kMaxRecLen] = "";
  int num_tps = rte->rte_waypt_ct() - 2;

  if (num_tps < 0) {
    gbFatal("Empty task route\n");
  }
  // See if the takeoff and landing waypoints are there or if we need to
  // generate them.
  const Waypoint* wpt = rte->waypoint_list.back();
  if (wpt->shortname.startsWith("LANDING")) {
    num_tps--;
  }
  wpt = rte->waypoint_list.front();
  if (wpt->shortname.startsWith("TAKEOFF")) {
    have_takeoff = 1;
    num_tps--;
  }
  if (num_tps < 0) {
    gbFatal("Too few waypoints in task route\n");
  } else if (num_tps > 99) {
    gbFatal("Too much waypoints (more than 99) in task route.\n");
  }
  // Gather data to write to the task identification (first) record
  gb::DateTime rte_time = wpt->GetCreationTime().isValid() ? wpt->GetCreationTime() : current_time();
  // Either rte_time is valid, or during test, it is 0 seconds since epoch
  // which gb::DateTime considers invalid but DateTime considers valid.
  assert(rte_time.isValid() || gpsbabel_testmode());

  if (!rte->rte_desc.empty()) {
    // desc will be something like "IGCDATE160701: 500KTri"
    sscanf(rte->rte_desc.c_str(), DATEMAGIC "%6[0-9]: %s", flight_date, task_desc);
  }

  gbfputs(std::format("C{}{}{}{:04d}{:02d}{}\r\n", date2str(rte_time),
                      tod2str(rte_time), std::string_view(flight_date), task_num, num_tps, std::string_view(task_desc)), file_out);

  if (!have_takeoff) {
    // Generate the takeoff waypoint
    wr_task_wpt_name(wpt, "TAKEOFF");
  }
}

void IgcFormat::wr_task_wpt(const Waypoint* wpt)
{
  wr_task_wpt_name(wpt, "");
}

void IgcFormat::wr_task_tlr(const route_head* rte)
{
  // If the landing waypoint is not supplied we need to generate it.
  const Waypoint* wpt = rte->waypoint_list.back();
  const auto& sn = wpt->shortname;
//  if (!wpt->shortname || strncmp(wpt->shortname, "LANDIN", 6) != 0) {
  if (sn.empty() || !sn.startsWith("LANDIN")) {
    wr_task_wpt_name(wpt, "LANDING");
  }
}

void IgcFormat::wr_tasks()
{
  unsigned int task_num = 1;
  auto wr_task_hdr_lambda = [this, &task_num](const route_head* rte)->void {
    wr_task_hdr(rte, task_num++);
  };
  auto wr_task_tlr_lambda = [this](const route_head* rte)->void {
    wr_task_tlr(rte);
  };
  auto wr_task_wpt_lambda = [this](const Waypoint* waypointp)->void {
    wr_task_wpt(waypointp);
  };
  route_disp_all(wr_task_hdr_lambda, wr_task_tlr_lambda, wr_task_wpt_lambda);
}

/*
 * Write a single fix record
 */
void IgcFormat::wr_fix_record(const Waypoint* wpt, int pres_alt, int gnss_alt)
{
  gb::DateTime tt = wpt->GetCreationTime();
  if (!tt.isValid()) {
    gbFatal("Bad track timestamp\n");
  }

  if (unknown_alt == pres_alt) {
    pres_alt = 0;
  }
  if (unknown_alt == gnss_alt) {
    gnss_alt = 0;
  }
  gbfputs(std::format("B{}{}A{:05d}{:05d}\r\n", tod2str(tt),
                      latlon2str(wpt), pres_alt, gnss_alt), file_out);
}

/**
 * Attempt to align the pressure and GNSS tracks in time.
 * This is useful when trying to merge a track (lat/lon/time) recorded by a
 * GPS with a barograph (alt/time) recorded by a separate instrument with
 * independent clocks which are not closely synchronised.
 * @return The number of seconds to add to the GNSS track in order to align
 *         it with the pressure track.
 */
int IgcFormat::correlate_tracks(const route_head* pres_track, const route_head* gnss_track)
{
  double alt_diff;
  double speed;

  // Deduce the landing time from the pressure altitude track based on
  // when we last descended to within 10m of the final track altitude.
  WaypointList::const_reverse_iterator wpt_rit = pres_track->waypoint_list.crbegin();
  double last_alt = (*wpt_rit)->altitude;
  do {
    ++wpt_rit;
    if (pres_track->waypoint_list.crend() == wpt_rit) {
      // No track left
      return 0;
    }
    alt_diff = last_alt - (*wpt_rit)->altitude;
    if (alt_diff > 10.0) {
      // Last part of track was ascending
      return 0;
    }
  } while (alt_diff > -10.0);
  gb::DateTime pres_time = (*std::prev(wpt_rit))->GetCreationTime();
  if (global_opts.debug_level >= 1) {
    gbDebug(Debug() << "pressure landing time " << pres_time.toPrettyString() << "\n");
  }

  // Deduce the landing time from the GNSS altitude track based on
  // when the groundspeed last dropped below a certain level.
  wpt_rit = gnss_track->waypoint_list.crbegin();
  do {
    const Waypoint* wpt = *wpt_rit;
    ++wpt_rit;
    if (gnss_track->waypoint_list.crend() == wpt_rit) {
      // No track left
      return 0;
    }
    // Get a crude indication of groundspeed from the change in lat/lon
    int deltat_msec = (*wpt_rit)->GetCreationTime().msecsTo(wpt->GetCreationTime());
    speed = (deltat_msec == 0) ? 0:
            radtometers(gcdist(wpt->position(), (*wpt_rit)->position())) /
            (0.001 * deltat_msec);
    if (global_opts.debug_level >= 2) {
      gbDebug("speed=%.2fm/s\n", speed);
    }
  } while (speed < 2.5);
  gb::DateTime gnss_time = (*std::prev(wpt_rit))->GetCreationTime();
  if (global_opts.debug_level >= 1) {
    gbDebug(Debug() << "gnss landing time " << gnss_time.toPrettyString() << "\n");
  }
  // Time adjustment is difference between the two estimated landing times
  int time_diff = gnss_time.secsTo(pres_time);
  if (15 * 60 < abs(time_diff)) {
    gbWarning("excessive time adjustment %ds\n", time_diff);
  }
  return time_diff;
}

/**
 * Interpolate altitude from a track at a given time.
 * @param  track  The track containing altitude data.
 * @param  time   The time that we are interested in.
 * @return  The altitude interpolated from the track.
 */
double IgcFormat::Interpolater::interpolate_alt(const route_head* track, const gb::DateTime& time)
{
  int time_diff;

  // Start search at the beginning of the track
  if (!prev_wpt.has_value()) {
    prev_wpt = track->waypoint_list.cbegin();
    curr_wpt = track->waypoint_list.cbegin();
  }
  // Find the track points either side of the requested time
  while ((track->waypoint_list.cend() != *curr_wpt) &&
         ((**curr_wpt)->GetCreationTime() < time)) {
    prev_wpt = *curr_wpt;
    curr_wpt = std::next(*prev_wpt);
  }
  if (track->waypoint_list.cend() == *curr_wpt) {
    // Requested time later than all track points, we can't interpolate
    return unknown_alt;
  }

  if (track->waypoint_list.cbegin() == *curr_wpt) {
    if ((**curr_wpt)->GetCreationTime() == time) {
      // First point's creation time is an exact match so use it's altitude
      return (**curr_wpt)->altitude;
    } else {
      // Requested time is prior to any track points, we can't interpolate
      return unknown_alt;
    }
  }
  // Interpolate
  if (0 == (time_diff = (**prev_wpt)->GetCreationTime().secsTo((**curr_wpt)->GetCreationTime()))) {
    // Avoid divide by zero
    return (**curr_wpt)->altitude;
  }
  double alt_diff = (**curr_wpt)->altitude - (**prev_wpt)->altitude;
  return (**prev_wpt)->altitude + (alt_diff / time_diff) * ((**prev_wpt)->GetCreationTime().secsTo(time));
}

/*
 * Pressure altitude and GNSS altitude may be provided in two separate
 * tracks.  This function attempts to merge them into one.
 */
void IgcFormat::wr_track()
{
  const route_head* pres_track;
  const route_head* gnss_track;
  int time_adj;

  // Find pressure altitude and GNSS altitude tracks
  get_tracks(&pres_track, &gnss_track);

  // If both found, attempt to merge them
  if (pres_track && gnss_track) {
    if (timeadj) {
      if (timeadj.get() == "auto") {
        time_adj = correlate_tracks(pres_track, gnss_track);
      } else {
        time_adj = timeadj.toInt();
      }
    } else {
      time_adj = 0;
    }
    if (global_opts.debug_level >= 1) {
      gbDebug("adjusting time by %ds\n", time_adj);
    }
    // Iterate through waypoints in both tracks simultaneously
    Interpolater interpolater;
    for (const Waypoint* wpt : gnss_track->waypoint_list) {
      double pres_alt = interpolater.interpolate_alt(pres_track, wpt->GetCreationTime().addSecs(time_adj));
      wr_fix_record(wpt, pres_alt, wpt->altitude);
    }
  } else {
    if (pres_track) {
      // Only the pressure altitude track was found so generate fix
      // records from it alone.
      for (const Waypoint* wpt : pres_track->waypoint_list) {
        wr_fix_record(wpt, wpt->altitude, unknown_alt);
      }
    } else if (gnss_track) {
      // Only the GNSS altitude track was found so generate fix
      // records from it alone.
      for (const Waypoint* wpt : gnss_track->waypoint_list) {
        wr_fix_record(wpt, unknown_alt, wpt->altitude);
      }
    } else {
      // No tracks found so nothing to do
      return;
    }
  }
}

void IgcFormat::wr_init(std::string_view fname)
{
  file_out = gbfopen(fname, "wb");
}

void IgcFormat::wr_deinit()
{
  gbfclose(file_out);
}

void IgcFormat::write()
{
  gbfputs("AXXXZZZGPSBabel\r\n", file_out);
  wr_header();
  wr_tasks();
  wr_track();
  gbfprintf(file_out, "LXXXGenerated by GPSBabel Version %s\r\n", gpsbabel_version);
  gbfputs("GGPSBabelSecurityRecordGuaranteedToFailVALIChecks\r\n", file_out);
}

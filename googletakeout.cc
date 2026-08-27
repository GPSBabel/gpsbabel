/*
  Support reading Google Takeout Timeline Location History JSON format.

  Copyright (C) 2023 Tyler MacDonald, tyler@macdonald.name
  Copyright (C) 2023 Robert Lipe, robertlipe+source@gpsbabel.org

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
  Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA  02110-1301,
  USA.
*/

#include "googletakeout.h"

#include <QChar>                // for operator==, QChar
#include <filesystem>
#include <QDateTime>            // for QDateTime
#include <QDebug>               // for QDebug
#include <QDir>                 // for QDir
#include <QIODevice>            // for operator|, QIODevice
#include <QJsonArray>           // for QJsonArray, QJsonArray::const_iterator
#include <QJsonDocument>        // for QJsonDocument
#include <QJsonObject>          // for QJsonObject, QJsonObject::const_iterator
#include <QJsonParseError>      // for QJsonParseError, QJsonParseError::NoError
#include <Qt>

#include "src/core/datetime.h"  // for DateTime
#include "src/core/file.h"      // for File
#include "src/core/logging.h"   // for Debug, FatalMsg, Warning


void GoogleTakeoutFormat::takeout_fatal(const QString& message) {
  gbFatal(FatalMsg() << message);
}

void GoogleTakeoutFormat::takeout_warning(const QString& message) {
  Warning() << message;
}

/* create a waypoint from late7/lone7 and optional metadata */
Waypoint* GoogleTakeoutFormat::takeout_waypoint(
  int lat_e7,
  int lon_e7,
  const QString* shortname,
  const QString* description,
  const QString* start_str
)
{
  auto* waypoint = new Waypoint();
  waypoint->latitude = lat_e7 / 1e7;
  waypoint->longitude = lon_e7 / 1e7;
  if (shortname && !shortname->isEmpty()) {
    waypoint->shortname = *shortname;
  }
  if (description && !description->isEmpty()) {
    waypoint->description = *description;
  }
  if (start_str && !start_str->isEmpty()) {
    gpsbabel::DateTime start = QDateTime::fromString(*start_str, Qt::ISODate);
    waypoint->SetCreationTime(start);
  }
  return waypoint;
}

bool GoogleTakeoutFormat::track_maybe_add_wpt(route_head* route, Waypoint* waypoint) {
  if (waypoint->latitude == 0 && waypoint->longitude == 0) {
    if (global_opts.debug_level >= 2) {
      Debug(2) << "Track " << route->rte_name << "@" <<
        waypoint->creation_time.toPrettyString() <<
        ": Dropping point with no lat/long";
    }
    delete waypoint; // as we're dropping it, gpsbabel won't clean it up later
    return false;
  }
  track_add_wpt(route, waypoint);
  return true;
}

std::vector<QJsonObject> GoogleTakeoutFormat::GoogleTakeoutInputStream::readJson(
    const QString& source)
{
  if (global_opts.debug_level >= 2) {
    Debug(2) << "Reading from JSON " << source;
  }
  auto* ifd = new gb::File(source);
  /*
   * Deliberately not QIODevice::Text: it translates line endings on read, so
   * the parser would not see the bytes that are actually on disk. JSON treats
   * CR and LF alike as whitespace, so the translation gains nothing.
   */
  ifd->open(gb::File::ReadOnly);
  /*
   * Hand the bytes to the parser. Decoding to QString and re-encoding with
   * toUtf8() copies the whole buffer an extra time and, worse, launders invalid
   * UTF-8: the decode substitutes U+FFFD, so a corrupt file parses
   * "successfully" and the damage lands silently in the output. Parsing the
   * QByteArray reports QJsonParseError::IllegalUTF8String instead.
   */
  QJsonParseError error{};
  const QJsonDocument doc = QJsonDocument::fromJson(QByteArray::fromStdString(ifd->readAll()), &error);
  if (error.error != QJsonParseError::NoError) {
    takeout_fatal(
      QString("JSON parse error in ") + QString::fromStdString(ifd->fileName()) + ": " +
      error.errorString()
    );
  }

  const QJsonObject root = doc.object();
  const QJsonValue timelineObjectsIn = root.value(TIMELINE_OBJECTS);
  if (timelineObjectsIn.isNull()) {
    takeout_fatal(
      QString::fromStdString(ifd->fileName()) + " is missing required \"" +
      TIMELINE_OBJECTS + "\" section"
    );
  }

  const QJsonArray timelineJson = timelineObjectsIn.toArray();
  std::vector<QJsonObject> timeline;
  for (QJsonValue&& val : timelineJson) {
    if (val.isObject()) {
      timeline.push_back(val.toObject());
    } else {
      takeout_fatal(QString::fromStdString(ifd->fileName()) + " has non-object in timelineObjects");
    }
  }
  ifd->close();
  delete ifd;
  if (timeline.empty()) {
    takeout_warning(QString(source) + " does not contain any timelineObjects");
  }
  if (global_opts.debug_level >= 2) {
    Debug(2) << "Saw " << timeline.size() << " timelineObjects in " << source;
  }
  return timeline;
}

std::vector<QString> GoogleTakeoutFormat::GoogleTakeoutInputStream::readDir(
    const QString& source)
{
  if (global_opts.debug_level >= 2) {
    Debug(2) << "Reading from folder " << source;
  }


  const QString baseName = QString::fromStdString(std::filesystem::path(source.toStdString()).filename().string());
  std::vector<QString> paths;
  /* If a directory's name is a 4-digit number, this is a "year" folder
   * and we will look for YYYY_MONTH.json files.
   * Otherwise, this is the all-time folder that _contains_ the month
   * folders
   */
  if (baseName.length() == 4 && baseName.toInt() > 0) {
    static const std::vector<QString> takeout_month_names{
      "JANUARY", "FEBRUARY", "MARCH", "APRIL", "MAY", "JUNE", "JULY",
      "AUGUST", "SEPTEMBER", "OCTOBER", "NOVEMBER", "DECEMBER"
    };
    for (auto&& month : takeout_month_names) {
      const QString path = source + "/" + baseName + "_" + month + ".json";
      if (std::filesystem::exists(path.toStdString())) {
        if (global_opts.debug_level >= 3) {
          Debug(3) << "Adding file " << path;
        }
        paths.push_back(path);
      } else {
        if (global_opts.debug_level >= 4) {
          Debug(4) << "Did not find " << path;
        }
      }
    }
  } else {
    for (const auto& entry : std::filesystem::directory_iterator(source.toStdString())) {
      const QString path = QString::fromStdString(entry.path().string());
      const QString name = QString::fromStdString(entry.path().filename().string());
      if (name.length() == 4 && name.toInt() > 0) {
        if (global_opts.debug_level >= 3) {
          Debug(3) << "Adding directory " << path;
        }
        paths.push_back(path);
      } else {
        if (entry.is_directory()) {
          takeout_warning(QString("Malformed folder name ") + path);
        }
      }
    }
  }
  if (global_opts.debug_level >= 2) {
    Debug(2) << "Saw " << paths.size() << " paths in " << source;
  }
  return paths;
}

void
GoogleTakeoutFormat::title_case(QString& title)
{
  bool new_word = true;
  for (auto& chr : title) {
    if (chr == '_' || chr == ' ') {
      new_word = true;
      if (chr == '_') {
        chr = ' ';
      }
    } else if (new_word) {
      new_word = false;
      chr = chr.toUpper();
    } else {
      chr = chr.toLower();
    }
  }
}

void
GoogleTakeoutFormat::read()
{
  if (global_opts.debug_level >= 4) {
    Debug(4) << "rd_init(" << fname << ")";
  }
  GoogleTakeoutInputStream inputStream(fname);

  int items = 0;
  int points = 0;
  int place_visits = 0;
  int activity_segments = 0;
  QJsonValue iterator = inputStream.next();

  for (; !iterator.isNull(); iterator = inputStream.next()) {
    ++ items;
    /*
     * A timelineObject is stored in a single-element dictionary.
     * The key will be either a "placeVisit" (waypoint) or
     * "activitySegment" (movement), and the value is another dictionary
     * containing the timelineObject's details.
     *
     */
    const QJsonObject timelineObjectContainer = iterator.toObject();
    int len = timelineObjectContainer.size();
    if (len != 1) {
      takeout_fatal(
        QString("expected a single key dict, got ") + QString::number(len) +
        " keys"
      );
    }
    const QJsonObject::const_iterator timelineObjectIterator =
      timelineObjectContainer.constBegin();
    const QString& timelineObjectType = timelineObjectIterator.key();
    const QJsonObject& timelineObjectDetail =
      timelineObjectIterator.value().toObject();
    if (timelineObjectType == PLACE_VISIT) {
      add_place_visit(timelineObjectDetail);
      ++ place_visits;
      ++ points;
    } else if (timelineObjectType == ACTIVITY_SEGMENT) {
      points += add_activity_segment(timelineObjectDetail);
      ++ activity_segments;
    } else {
      takeout_fatal(
        QString("unknown timeline object type \"") + timelineObjectType +
        "\""
      );
    }
  }
  if (global_opts.debug_level >= 1) {
    Debug(1) << "Processed " << items << " items: " <<
      place_visits << " " << PLACE_VISIT << ", " << activity_segments <<
      " " << ACTIVITY_SEGMENT << " (" << points << " points total)";
  }
}

void
GoogleTakeoutFormat::add_place_visit(const QJsonObject& placeVisit)
{
  /*
   * placeVisits:
   *   one lat/long, will always contain "location.address", may also
   *   contain "location.name"
   *   "duration" contains start and end times
   *
   *  TODO: capture end time/duration
   *  some placeVisits have a simplifiedRawPath.
   *  TODO: do something with simplifiedRawPath
   */
  const QJsonObject& loc = placeVisit[LOCATION].toObject();
  const QString address = loc[ADDRESS].toString();
  const QString timestamp = placeVisit[DURATION][START_TIMESTAMP].toString();
  Waypoint* waypoint;

  if (loc.contains(NAME) && !loc[NAME].toString().isEmpty()) {
    QString name = loc[NAME].toString();
    waypoint = takeout_waypoint(
      loc[LOCATION_LATE7].toInt(),
      loc[LOCATION_LONE7].toInt(),
      !name.isEmpty() ? &name : nullptr,
      &address,
      &timestamp
    );
  } else {
    waypoint = takeout_waypoint(
      loc[LOCATION_LATE7].toInt(),
      loc[LOCATION_LONE7].toInt(),
      nullptr,
      &address,
      &timestamp
    );
  }

  waypt_add(waypoint);
}

/* add an "activitySegment" (track)
 * an activitySegment has at least two points (a start and an end) and
 * may have waypoints in-between.
 *
 * returns the total number of points added
 */
int
GoogleTakeoutFormat::add_activity_segment(const QJsonObject& activitySegment)
{
  /*
   * activitySegment:
   *   one startLocation and one endLocation. there are also waypoints
   *   in the waypointPath array. the "distance" field appears to be in
   *   metres. There is a "duration" section with "startTimestamp" and
   *   "endTimestamp" with "distance" and "duration", "speed" can be
   *   inferred.
   *   "activityType" is stuff like "IN_PASSENGER_VEHICLE", "WALKING", etc
   *
   *   some activitySegments also include a "parkingEvent".
   *   TODO: add parkingEvent as its own waypoint
   *   some activitySegments also have a simplifiedRawPath
   *   TODO: do something with simplifiedRawPath
   */
  int n_points = 0;
  auto* route = new route_head;
  const QJsonObject startLoc = activitySegment[START_LOCATION].toObject();
  const QJsonObject endLoc = activitySegment[END_LOCATION].toObject();
  QString activityType = activitySegment[ACTIVITY_TYPE].toString();
  title_case(activityType);
  route->rte_name = activityType;
  track_add_head(route);
  QString timestamp;
  timestamp = activitySegment[DURATION][START_TIMESTAMP].toString();
  Waypoint* waypoint = takeout_waypoint(
    startLoc[LOCATION_LATE7].toInt(),
    startLoc[LOCATION_LONE7].toInt(),
    nullptr, nullptr,
    &timestamp
  );
  n_points += track_maybe_add_wpt(route, waypoint);
  /* activitySegments give us three sets of waypoints.
   * 1. "waypoints" dict
   *    This is available on all tracks, but only includes the
   *    lat/lon - no timestamp.
   * 2. "simplifiedRawPath" dict
   *    these all have timestamps which provides richer metadata.
   *    This is not available on all tracks.
   * 3. An incredibly detailed "roadSegment" list that includes a
   *    bunch of google placeId's and durations, but no lat/long.
   *    To get the lat/lon you need to query the Google Places API
   *    https://maps.googleapis.com/maps/api/place/details/json with:
   *      placeid=placeId
   *      key=apiKey
   *    and then extract "lat" and "lng" from result.geometry.location
   *    This also costs $17USD per 1,000 location requests
   *    TODO: add an option to query places API, and an option to count
   *    how many Google Places requests it would take to process a file
   *
   *  For now, we use (1)
   */
  const QJsonArray points =
    activitySegment[WAYPOINT_PATH][WAYPOINTS].toArray();
  for (const auto&& pointRef: points) {
    const QJsonObject point = pointRef.toObject();
    waypoint = takeout_waypoint(
      point[LATE7].toInt(),
      point[LONE7].toInt(),
      nullptr,
      nullptr,
      nullptr
    );
    n_points += track_maybe_add_wpt(route, waypoint);
  }
  timestamp = activitySegment[DURATION][END_TIMESTAMP].toString();
  waypoint = takeout_waypoint(
    endLoc[LOCATION_LATE7].toInt(),
    endLoc[LOCATION_LONE7].toInt(),
    nullptr, nullptr, &timestamp
  );
  n_points += track_maybe_add_wpt(route, waypoint);
  if (!n_points) {
    if (global_opts.debug_level >= 2) {
      Debug(2) << "Track " << route->rte_name <<
        ": Dropping track with no waypoints";
    }
    track_del_head(route);
  }
  return n_points;
}

void GoogleTakeoutFormat::GoogleTakeoutInputStream::loadSource(const QString& source) {
  if (std::filesystem::is_directory(source.toStdString())) {
    const auto dir_sources = readDir(source);
    sources.insert(sources.end(), dir_sources.begin(), dir_sources.end());
  } else if (std::filesystem::exists(source.toStdString())) {
    const auto objs = readJson(source);
    timelineObjects.insert(timelineObjects.end(), objs.begin(), objs.end());
  } else {
    takeout_fatal(source + ": No such file or directory");
  }
}

QJsonValue GoogleTakeoutFormat::GoogleTakeoutInputStream::next() {
  if (!timelineObjects.empty()) {
    QJsonValue nextObject = timelineObjects.front();
    timelineObjects.pop_front();
    return nextObject;
  }

  if (!sources.empty()) {
    const QString filename = sources.front();
    sources.pop_front();
    loadSource(filename);
    return next();
  }

  return QJsonValue();
}

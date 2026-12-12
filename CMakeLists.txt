if(APPLE)
  cmake_minimum_required(VERSION 3.21.1)
else()
  cmake_minimum_required(VERSION 3.17)
endif()

include(CMakeDependentOption)
include(CheckIncludeFile)

include(gbversion.cmake)
project(gpsbabel LANGUAGES C CXX VERSION ${GB.VERSION})

if(UNIX AND NOT APPLE)
  include(GNUInstallDirs)
endif()

set(CMAKE_CXX_STANDARD 20)
set(CMAKE_CXX_STANDARD_REQUIRED True)

# Do this after we set up common variables but before creating other
# variables that will be inherited.
add_subdirectory(gui)
add_subdirectory(xmldoc)

# FIXME: When we rearrange the project directory structure everything
# below here should be in it's own CMakeList.txt

configure_file(gbversion.h.in gbversion.h @ONLY NEWLINE_STYLE LF)

# Find includes in corresponding build directories
set(CMAKE_INCLUDE_CURRENT_DIR ON)

add_executable(gpsbabel)

find_package(nlohmann_json 3.11 QUIET)
if(NOT nlohmann_json_FOUND)
  include(FetchContent)
  FetchContent_Declare(
    nlohmann_json
    GIT_REPOSITORY https://github.com/nlohmann/json.git
    GIT_TAG v3.12.0
  )
  FetchContent_MakeAvailable(nlohmann_json)
endif()

# Embed style/*.style into the gpsbabel binary so installed builds can open
# :/style/<name>.style regardless of current working directory.
file(GLOB EMBEDDED_STYLE_FILES CONFIGURE_DEPENDS "${CMAKE_CURRENT_SOURCE_DIR}/style/*.style")
set(EMBEDDED_STYLES_CC "${CMAKE_CURRENT_BINARY_DIR}/embedded_styles.cc")
add_custom_command(
  OUTPUT "${EMBEDDED_STYLES_CC}"
  COMMAND ${CMAKE_COMMAND}
    -DSTYLE_DIR=${CMAKE_CURRENT_SOURCE_DIR}/style
    -DOUTPUT_FILE=${EMBEDDED_STYLES_CC}
    -P ${CMAKE_CURRENT_SOURCE_DIR}/cmake/embed_styles.cmake
  DEPENDS "${CMAKE_CURRENT_SOURCE_DIR}/cmake/embed_styles.cmake" ${EMBEDDED_STYLE_FILES}
  COMMENT "Embedding style/*.style resources"
)

option(GPSBABEL_ENABLE_PCH "enable precompiled headers." ON)
if (GPSBABEL_ENABLE_PCH)
  # This list is from defs.h.
  target_precompile_headers(gpsbabel PRIVATE
    "$<$<COMPILE_LANGUAGE:CXX>:<cmath$<ANGLE-R>>"
    "$<$<COMPILE_LANGUAGE:CXX>:<cstddef$<ANGLE-R>>"
    "$<$<COMPILE_LANGUAGE:CXX>:<cstdint$<ANGLE-R>>"
    "$<$<COMPILE_LANGUAGE:CXX>:<cstdio$<ANGLE-R>>"
    "$<$<COMPILE_LANGUAGE:CXX>:<numbers$<ANGLE-R>>"
    "$<$<COMPILE_LANGUAGE:CXX>:<optional$<ANGLE-R>>"
    "$<$<COMPILE_LANGUAGE:CXX>:<utility$<ANGLE-R>>"
  )
endif()

# RESOURCES
# In CLI gpsbabel, style files are read directly from disk via src/core/file.h
set(RESOURCES)

# MINIMAL_FMTS
set(MINIMAL_FMTS
  garmin.cc
  garmin_tables.cc
  geo.cc
  gpx.cc
  kml.cc
  nmea.cc
)

# ALL_FMTS
set(ALL_FMTS ${MINIMAL_FMTS}
  dg-100.cc
  dg-388.cc
  exif.cc
  garmin_fit.cc
  garmin_gpi.cc
  garmin_txt.cc
  garmin_xt.cc
  gdb.cc
  geocache.cc
  geojson.cc
  globalsat_sport.cc
  googletakeout.cc
  googletimeline.cc
  gtm.cc
  gtrnctr.cc
  html.cc
  humminbird.cc
  igc.cc
  lowranceusr.cc
  mtk_logger.cc
  osm.cc
  ozi.cc
  qstarz_bl_1000.cc
  random.cc
  seventymai.cc
  shape.cc
  skytraq.cc
  subrip.cc
  text.cc
  tpg.cc
  tpo.cc
  unicsv.cc
  v900.cc
  vcf.cc
  xcsv.cc
)

# ALL_FMTS = $$MINIMAL_FMTS

# FILTERS
set(FILTERS
  arcdist.cc
  bend.cc
  discard.cc
  duplicate.cc
  height.cc
  interpolate.cc
  kalman.cc
  nukedata.cc
  polygon.cc
  position.cc
  radius.cc
  resample.cc
  reverse_route.cc
  smplrout.cc
  sort.cc
  stackfilter.cc
  swapdata.cc
  trackfilter.cc
  transform.cc
  validate.cc
)

# JEEPS
set(JEEPS
  jeeps/gpsapp.cc
  jeeps/gpscom.cc
  jeeps/gpsdevice.cc
  jeeps/gpsdevice_ser.cc
  jeeps/gpsdevice_usb.cc
  jeeps/gpsmath.cc
  jeeps/gpsmem.cc
  jeeps/gpsprot.cc
  jeeps/gpsread.cc
  jeeps/gpsrqst.cc
  jeeps/gpssend.cc
  jeeps/gpsserial.cc
  jeeps/gpsusbcommon.cc
  jeeps/gpsusbread.cc
  jeeps/gpsusbsend.cc
  jeeps/gpsutil.cc
)

# SUPPORT
set(SUPPORT
  csv_util.cc
  fatal.cc
  filter_vecs.cc
  formspec.cc
  garmin_fs.cc
  gbfile.cc
  gbser.cc
  globals.cc
  grtcirc.cc
  inifile.cc
  main.cc
  mkshort.cc
  option.cc
  parse.cc
  rgbcolors.cc
  route.cc
  session.cc
  src/core/codec.cc
  src/core/json_shim.cc
  src/core/logging.cc
  src/core/matrix.cc
  src/core/nvector.cc
  src/core/textstream.cc
  src/core/vector3d.cc
  src/core/xmlstreamreader.cc
  src/core/xmlstreamwriter.cc
  src/core/xmltag.cc
  units.cc
  util.cc
  vecs.cc
  waypt.cc
  xmlgeneric.cc
)

# HEADERS
set(HEADERS
  csv_util.h
  defs.h
  dg-100.h
  dg-388.h
  exif.h
  filter.h
  filter_vecs.h
  format.h
  formspec.h
  garmin.h
  garmin_fit.h
  garmin_fs.h
  garmin_gpi.h
  garmin_icon_tables.h
  garmin_tables.h
  gbfile.h
  gbser.h
  gbser_private.h
  garmin_txt.h
  garmin_xt.h
  gdb.h
  geocache.h
  geojson.h
  globalsat_sport.h
  geo.h
  googletakeout.h
  googletimeline.h
  gpx.h
  grtcirc.h
  gtm.h
  gtrnctr.h
  heightgrid.h
  humminbird.h
  html.h
  inifile.h
  kalman.h
  kml.h
  igc.h
  lowranceusr.h
  mkshort.h
  mtk_logger.h
  nmea.h
  osm.h
  ozi.h
  qstarz_bl_1000.h
  random.h
  session.h
  seventymai.h
  shape.h
  skytraq.h
  subrip.h
  text.h
  tpg.h
  tpo.h
  unicsv.h
  units.h
  v900.h
  vcf.h
  vecs.h
  xcsv.h
  xmlgeneric.h
  jeeps/garminusb.h
  jeeps/gps.h
  jeeps/gpsapp.h
  jeeps/gpscom.h
  jeeps/gpsdatum.h
  jeeps/gpsdevice.h
  jeeps/gpsmath.h
  jeeps/gpsmem.h
  jeeps/gpsport.h
  jeeps/gpsprot.h
  jeeps/gpsread.h
  jeeps/gpsrqst.h
  jeeps/gpssend.h
  jeeps/gpsserial.h
  jeeps/gpsusbcommon.h
  jeeps/gpsusbint.h
  jeeps/gpsutil.h
  src/core/codec.h
  src/core/file.h
  src/core/json_shim.h
  src/core/logging.h
  src/core/matrix.h
  src/core/nvector.h
  src/core/textstream.h
  src/core/vector3d.h
  src/core/xmlstreamreader.h
  src/core/xmlstreamwriter.h
  src/core/xmltag.h
)

string(REPLACE .cc .h FILTER_HEADERS "${FILTERS}")
set(HEADERS ${HEADERS} ${FILTER_HEADERS})

if(UNIX)
  set(SOURCES ${SOURCES} gbser_posix.cc)
  set(HEADERS ${HEADERS} gbser_posix.h)
  target_compile_options(gpsbabel PRIVATE -Wall)
endif()

if(WIN32)
  target_compile_definitions(gpsbabel PRIVATE __WIN32__ NOMINMAX)
  if(CMAKE_BUILD_TYPE STREQUAL Debug)
    target_compile_definitions(gpsbabel PRIVATE _DEBUG)
  endif()
  set(SOURCES ${SOURCES} gbser_win.cc)
  set(HEADERS ${HEADERS} gbser_win.h)
  set(JEEPS ${JEEPS} jeeps/gpsusbwin.cc)
  set(LIBS ${LIBS} setupapi shell32)
  set(RESOURCES ${RESOURCES} win32/gpsbabel.rc)
endif()

if(MSVC)
  # We require Visual Studio 2022 (the v143 toolset) and a version of it
  # that has the final standard std::formatter<T>::format, the const member
  # form.  VS 2019's v142 toolset does not: before VS 2022 17.2 it was a
  # static member function, and we use the const member form in
  # src/core/gbtypes.h.  Requiring a free update to a five year old
  # toolchain is not a burden worth carrying.  See the T6.1 entry in
  # BALANCE_SHEET.md.
  if(MSVC_VERSION LESS 1932)
    message(FATAL_ERROR
      "Visual Studio 2022 17.2 or newer is required (MSVC_VERSION is ${MSVC_VERSION}).")
  endif()
  target_compile_definitions(gpsbabel PRIVATE _CRT_SECURE_NO_WARNINGS)
  target_compile_definitions(gpsbabel PRIVATE _CRT_NONSTDC_NO_WARNINGS)
  target_compile_options(gpsbabel PRIVATE /MP /utf-8 -wd4100 -wd4267 -wd5030)
endif()

if(APPLE)
  target_compile_options(gpsbabel PRIVATE -Wall -Wsign-compare)
endif()

include(shapelib.cmake)
include(tinyxml2.cmake)
include(zlib.cmake)
include(libusb.cmake)
include(strptime.cmake)

set(GPSBABEL_EXTRA_LINK_LIBRARIES "" CACHE STRING "extra libraries to link with.")
list(APPEND LIBS ${GPSBABEL_EXTRA_LINK_LIBRARIES})
set(GPSBABEL_EXTRA_INCLUDE_DIRECTORIES "" CACHE STRING "extra directories to include.")
target_include_directories(gpsbabel PRIVATE ${GPSBABEL_EXTRA_INCLUDE_DIRECTORIES})
set(GPSBABEL_EXTRA_COMPILE_OPTIONS "" CACHE STRING "extra compile options.")
# Qt sanitize.conf used:
#   -fsanitize=address -fno-omit-frame-pointer
#   -fsanitize=undefined -fsanitize=float-divide-by-zero -fno-omit-frame-pointer
# For coverage use --coverage
separate_arguments(GPSBABEL_EXTRA_COMPILE_OPTIONS)
target_compile_options(gpsbabel PRIVATE ${GPSBABEL_EXTRA_COMPILE_OPTIONS})
set(GPSBABEL_EXTRA_LINK_OPTIONS "" CACHE STRING "extra link options.")
# Qt sanitize.conf used:
#   -fsanitize=address
#   -fsanitize=undefined -fsanitize=float-divide-by-zero
# For coverage use --coverage
separate_arguments(GPSBABEL_EXTRA_LINK_OPTIONS)
target_link_options(gpsbabel PRIVATE ${GPSBABEL_EXTRA_LINK_OPTIONS})

set(SOURCES
  ${SOURCES} ${ALL_FMTS} ${FILTERS} ${SUPPORT} ${SHAPE} ${ZLIB} ${JEEPS} ${RESOURCES} ${EMBEDDED_STYLES_CC}
)

list(SORT SOURCES)
list(SORT HEADERS)

target_sources(gpsbabel PRIVATE ${SOURCES} ${HEADERS})

# We don't care about stripping things out of the build.  Full monty, baby.
target_compile_definitions(gpsbabel PRIVATE FILTERS_ENABLED)

target_link_libraries(gpsbabel PRIVATE ${LIBS})
target_link_libraries(gpsbabel PRIVATE nlohmann_json::nlohmann_json)

get_target_property(Srcs gpsbabel SOURCES)
message(STATUS "Sources are: \"${Srcs}\"")
get_target_property(DirDefs gpsbabel COMPILE_DEFINITIONS)
message(STATUS "Defines are: \"${DirDefs}\"")
get_target_property(LnkLibs gpsbabel LINK_LIBRARIES)
message(STATUS "Libs are: \"${LnkLibs}\"")
get_target_property(IncDirs gpsbabel INCLUDE_DIRECTORIES)
message(STATUS "Include Directories are: \"${IncDirs}\"")

# In case we ever update the garmin_icons mkicondoc helps
# update the related document table.
add_executable(mkicondoc EXCLUDE_FROM_ALL mkicondoc.cc)

set(TESTS
  arc-project
  arc
  batch
  bend
  classic-2
  classic-3
  dates
  dg100
  dg-388
  dop_filter
  duplicate
  exif
  garmin_fit
  garmin_g1000
  garmin_gpi
  garmin_txt
  garmin_xt
  gbfile
  gdb
  geojson
  geo
  globalsat_sport
  googletakeout
  googletimeline
  gpsdrive
  gpx
  grapheme
  gtm
  gtrnctr
  height
  humminbird
  iblue747
  igc
  interpolate
  kalman
  kml-read
  kml
  lowranceusr
  mkshort
  mtk
  multiurlgpx
  nmea
  osm
  ozi
  polygon
  position
  qstarz_bl_1000
  radius
  realtime
  resample
  route_reverse
  serialization
  seventymai
  shape
  simplify-relative
  simplify
  skytraq
  sort
  stackfilter
  subrip
  swap
  text
  tpg
  tpo
  track-discard
  track
  transform
  unicsv_grids
  unicsv_local
  unicsv
  unitconversion
  v900
  validate_formats
  validate
  vcard
  vecs
  xcsv
)

list(SORT TESTS)

if(UNIX)
  enable_testing()

# The unit tests.
#
# They must be built with the same extra options as the rest of the tree,
# or a sanitizer build would silently leave them uninstrumented.
set(UNIT_TESTS test_gbtypes test_dates)
  foreach(UNITTEST IN LISTS UNIT_TESTS)
    add_executable(${UNITTEST} tests/${UNITTEST}.cc)
    target_compile_features(${UNITTEST} PRIVATE cxx_std_20)
    target_compile_options(${UNITTEST} PRIVATE ${GPSBABEL_EXTRA_COMPILE_OPTIONS})
    target_link_options(${UNITTEST} PRIVATE ${GPSBABEL_EXTRA_LINK_OPTIONS})
    add_test(NAME ${UNITTEST} COMMAND ${UNITTEST})
  endforeach()
add_custom_target(unit_tests DEPENDS ${UNIT_TESTS})

# A style file names the format string used to print each field, so it is
# untrusted input.  This checks that a hostile one is reported, not obeyed.
add_test(NAME test_hostile_styles
         COMMAND ${CMAKE_SOURCE_DIR}/tests/test_hostile_styles.sh $<TARGET_FILE:gpsbabel>
         WORKING_DIRECTORY ${CMAKE_SOURCE_DIR}
        )
# A date that does not exist is not a date, and a time with no date is not a
# time.  Both used to be guessed, quietly.
add_test(NAME test_bad_dates
         COMMAND ${CMAKE_SOURCE_DIR}/tests/test_bad_dates.sh $<TARGET_FILE:gpsbabel>
         WORKING_DIRECTORY ${CMAKE_SOURCE_DIR}
        )
  foreach(TESTNAME IN LISTS TESTS)
    add_test(NAME test-${TESTNAME}
             COMMAND ${CMAKE_SOURCE_DIR}/testo -p $<TARGET_FILE:gpsbabel> ${TESTNAME}
             WORKING_DIRECTORY ${CMAKE_SOURCE_DIR}
            )
  endforeach()
endif()

if(UNIX)
  # The format test suite, and then the unit tests.  The unit tests used
  # to be built but never run, and the ones that did exist were written
  # with assert(), which is compiled out of a release build, so they
  # tested nothing at all in the job that builds Release.
  add_custom_target(check
                    ${CMAKE_SOURCE_DIR}/testo -p $<TARGET_FILE:gpsbabel>
                    COMMAND ${CMAKE_COMMAND} -E chdir ${CMAKE_BINARY_DIR}
                            ${CMAKE_CTEST_COMMAND} --output-on-failure -R ^test_
                    DEPENDS gpsbabel ${UNIT_TESTS}
                    WORKING_DIRECTORY ${CMAKE_SOURCE_DIR}
                    VERBATIM
                    USES_TERMINAL)
endif()
if(UNIX AND NOT APPLE)
  file(MAKE_DIRECTORY ${CMAKE_BINARY_DIR}/testo.d)
  list(JOIN TESTS "\\n" VTESTS)
  add_custom_target(check-vtesto
                    printf "${VTESTS}" |
                    xargs -P 3 -I TESTNAME ${CMAKE_SOURCE_DIR}/vtesto
                    -l -j ${CMAKE_BINARY_DIR}/testo.d/TESTNAME.vglog -p $<TARGET_FILE:gpsbabel> TESTNAME
                    DEPENDS gpsbabel
                    WORKING_DIRECTORY ${CMAKE_SOURCE_DIR}
                    VERBATIM
                    USES_TERMINAL)
endif()
if(_GPSBABEL_INSTALL)
  install(TARGETS gpsbabel RUNTIME)
  install(FILES org.gpsbabel.cli.metainfo.xml DESTINATION ${CMAKE_INSTALL_DATADIR}/metainfo)
endif()

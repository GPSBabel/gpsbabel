/*

    Serial download of track data from GPS loggers with Skytraq chipset.

    Copyright (C) 2008-2019  Mathias Adam, m.adam (at) adamis.de

    2008         J.C Haessig, jean-christophe.haessig (at) dianosis.org
    2009-09-06 | Josef Reisinger | Added "set target location", i.e. -i skytrag,targetlocation=<lat>:<lng>
    2010-10-23 | Josef Reisinger | Added read/write for miniHomer POI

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
#ifndef SKYTRAQ_H_INCLUDED_
#define SKYTRAQ_H_INCLUDED_

#include <cstdint>    // for uint8_t, int32_t, uint32_t, uint16_t, int16_t
#include <vector>     // for std::vector

#include "defs.h"
#include "format.h"              // for Format
#include "gbfile.h"              // for gbfile
#include "option.h"              // for OptionString, OptionBool


class SkytraqBase
{
protected:
  /* Types */

  struct read_state {
    route_head*          route_head_;
    unsigned            wpn, tpn;

    unsigned gps_week;
    unsigned gps_sec;
    long x, y, z;
  };

  struct full_item {
    uint32_t gps_week;
    uint32_t gps_sec;
    int32_t  x;
    int32_t  y;
    int32_t  z;
  };

  struct compact_item {
    uint16_t dt;
    int16_t dx;
    int16_t dy;
    int16_t dz;
  };

  struct multi_hz_item {
    uint32_t gps_week;
    uint32_t gps_sec;
    int32_t  lat;
    int32_t  lon;
    int32_t  alt;
  };

  struct full_item_frame {
    unsigned char ts[4];
    unsigned char x[4];
    unsigned char y[4];
    unsigned char z[4];
  };

  struct compact_item_frame {
    unsigned char dt[2]; /* big endian unsigned short */
    unsigned char dpos[4];
  };

  struct multi_hz_item_frame {
    unsigned char v_kmh[2];
    unsigned char ts[4];
    unsigned char lat[4];
    unsigned char lon[4];
    unsigned char alt[4];
  };

  struct item_frame {
    unsigned char type_and_speed[2];
    union {
      multi_hz_item_frame multi_hz;
      full_item_frame full;
      compact_item_frame comp;
    };
  };

  /* Constants */

  static constexpr uint8_t NL[2] = { 0x0D, 0x0A };
  static constexpr uint8_t MSG_START[2] = { 0xA0, 0xA1 };
  static constexpr uint8_t SECTOR_READ_END[13] = { 'E','N','D', 0, 'C','H','E','C','K','S','U','M','=' };

  /* Member Functions */

  [[gnu::format(printf, 2, 3)]] static void dbg(int l, const char* msg, ...);
  void rd_drain();
  int rd_char(int* errors);
  int rd_buf(uint8_t* buf, int len);
  int rd_word();
  void wr_char(int c);
  void wr_buf(const unsigned char* str, int len);
  static int skytraq_calc_checksum(const unsigned char* buf, int len);
  int skytraq_rd_msg(void* payload, unsigned int len);
  void skytraq_wr_msg(const uint8_t* payload, int len);
  int skytraq_expect_ack(uint8_t id);
  int skytraq_expect_msg(uint8_t id, uint8_t* payload, int len);
  int skytraq_wr_msg_verify(const uint8_t* payload, int len);
  int skytraq_system_restart();
  int skytraq_set_baud(int baud);
  int skytraq_configure_logging();
  int skytraq_get_log_buffer_status(uint32_t* log_wr_ptr, uint16_t* sectors_free, uint16_t* sectors_total);
  static unsigned int me_read32(const unsigned char* p);
  gb::DateTime gpstime_to_qdatetime(int week, int sec);
  static void ECEF_to_LLA(double x, double y, long int z, double* lat, double* lon, double* alt);
  static void state_init(read_state* pst);
  Waypoint* make_trackpoint(read_state* st, double lat, double lon, double alt);
  int process_data_item(read_state* pst, const item_frame* pitem, int len);
  int process_data_sector(read_state* pst, const uint8_t* buf, int len);
  int skytraq_read_single_sector(unsigned int sector, uint8_t* buf);
  int skytraq_read_multiple_sectors(int first_sector, unsigned int sector_count, uint8_t* buf);
  void skytraq_read_tracks();
  int skytraq_probe();
  int skytraq_erase();
  void skytraq_set_location();
  void skytraq_rd_init(std::string_view fname);
  void skytraq_read();
  void skytraq_rd_deinit();

  /* Data Members */

  void* serial_handle = nullptr;		/* IO file descriptor */
  int skytraq_baud = 0;		/* detected baud rate */

  OptionBool    opt_erase;		/* erase after read? (0/1) */
  OptionInt opt_initbaud;		/* baud rate used to init device */
  OptionInt opt_dlbaud;		/* baud rate used for downloading tracks */
  OptionInt opt_read_at_once;	/* number of sectors to read at once (Venus6 only) */
  OptionInt opt_first_sector;	/* first sector to be read from the device (default: 0) */
  OptionInt opt_last_sector;	/* last sector to be read from the device (default: smart read everything) */
  OptionString opt_dump_file;		/* dump raw data to this file (optional) */
  OptionBool    opt_no_output;		/* disable output? (0/1) */
  OptionString opt_set_location;	/* set if the "targetlocation" options was used */
  OptionString opt_configure_logging;
  OptionInt opt_gps_utc_offset;
  OptionInt opt_gps_week_rollover;
};

class SkytraqFormat : public Format, private SkytraqBase
{
public:
  std::vector<arglist_t>* get_args() override
  {
    return &skytraq_args;
  }

  ff_type get_type() const override
  {
    return ff_type_serial;
  }

  std::vector<ff_cap> get_cap() const override
  {
    /*         waypoints,      tracks,      routes */
    return { ff_cap_read, ff_cap_read, ff_cap_none };
  }

  void rd_init(std::string_view fname) override {skytraq_rd_init(fname);}
  void read() override {skytraq_read();}
  void rd_deinit() override {skytraq_rd_deinit();}

private:
  /* Data Members */

  std::vector<arglist_t> skytraq_args = {
    { .argstring = "erase", .argval = &opt_erase, .helpstring = "Erase device data after download", .defaultvalue = "0", .argtype = ARGTYPE_BOOL },
    { .argstring = "targetlocation", .argval = &opt_set_location, .helpstring = "Set location finder target location as lat,lng", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING, .minvalue = "", .maxvalue = "" },
    { .argstring = "configlog", .argval = &opt_configure_logging, .helpstring = "Configure logging parameter as tmin:tmax:dmin:dmax", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING, .minvalue = "", .maxvalue = "" },
    { .argstring = "baud", .argval = &opt_dlbaud, .helpstring = "Baud rate used for download", .defaultvalue = "230400", .argtype = ARGTYPE_INT, .minvalue = "0", .maxvalue = "230400" },
    { .argstring = "initbaud", .argval = &opt_initbaud, .helpstring = "Baud rate used to init device (0=autodetect)", .defaultvalue = "0", .argtype = ARGTYPE_INT, .minvalue = "4800", .maxvalue = "230400" },
    { .argstring = "read-at-once", .argval = &opt_read_at_once, .helpstring = "Number of sectors to read at once (0=use single sector mode)", .defaultvalue = "255", .argtype = ARGTYPE_INT, .minvalue = "0", .maxvalue = "255" },
    { .argstring = "first-sector", .argval = &opt_first_sector, .helpstring = "First sector to be read from the device", .defaultvalue = "0", .argtype = ARGTYPE_INT, .minvalue = "0", .maxvalue = "65535" },
    { .argstring = "last-sector", .argval = &opt_last_sector, .helpstring = "Last sector to be read from the device (-1: smart read everything)", .defaultvalue = "-1", .argtype = ARGTYPE_INT, .minvalue = "-1", .maxvalue = "65535" },
    { .argstring = "dump-file", .argval = &opt_dump_file, .helpstring = "Dump raw data to this file", .defaultvalue = nullptr, .argtype = ARGTYPE_OUTFILE },
    { .argstring = "no-output", .argval = &opt_no_output, .helpstring = "Disable output (useful with erase)", .defaultvalue = "0", .argtype = ARGTYPE_BOOL },
    { .argstring = "gps-utc-offset", .argval = &opt_gps_utc_offset, .helpstring = "Seconds that GPS time tracks UTC (0: best guess)", .defaultvalue = "0", .argtype = ARGTYPE_INT },
    { .argstring = "gps-week-rollover", .argval = &opt_gps_week_rollover, .helpstring = "GPS week rollover period we're in (-1: best guess)", .defaultvalue = "-1", .argtype = ARGTYPE_INT },
  };
};

class SkytraqfileFormat : public Format, private SkytraqBase
{
public:
  std::vector<arglist_t>* get_args() override
  {
    return &skytraq_fargs;
  }

  ff_type get_type() const override
  {
    return ff_type_file;
  }

  std::vector<ff_cap> get_cap() const override
  {
    /*         waypoints,      tracks,      routes */
    return { ff_cap_read, ff_cap_read, ff_cap_none };
  }

  void rd_init(std::string_view fname) override;
  void read() override;
  void rd_deinit() override;

private:

  /* Data Members */

  gbfile* file_handle = nullptr;		/* file descriptor (used by skytraq-bin format) */

  std::vector<arglist_t> skytraq_fargs = {
    { .argstring = "first-sector", .argval = &opt_first_sector, .helpstring = "First sector to be read from the file", .defaultvalue = "0", .argtype = ARGTYPE_INT, .minvalue = "0", .maxvalue = "65535" },
    { .argstring = "last-sector", .argval = &opt_last_sector, .helpstring = "Last sector to be read from the file (-1: read till empty sector)", .defaultvalue = "-1", .argtype = ARGTYPE_INT, .minvalue = "-1", .maxvalue = "65535" },
    { .argstring = "gps-utc-offset", .argval = &opt_gps_utc_offset, .helpstring = "Seconds that GPS time tracks UTC (0: best guess)", .defaultvalue = "0", .argtype = ARGTYPE_INT },
    { .argstring = "gps-week-rollover", .argval = &opt_gps_week_rollover, .helpstring = "GPS week rollover period we're in (-1: best guess)", .defaultvalue = "-1", .argtype = ARGTYPE_INT },
  };
};


/**************************************************************************/
/*
 * support POI of skytraq based miniHomer device
 * http://navin.com.tw/miniHomer.htm
 * 2010-10-23	Josef Reisinger
 */
class MinihomerFormat : public Format, private SkytraqBase
{
public:
  std::vector<arglist_t>* get_args() override
  {
    return &miniHomer_args;
  }

  ff_type get_type() const override
  {
    return ff_type_serial;
  }

  std::vector<ff_cap> get_cap() const override
  {
    /*         waypoints,      tracks,      routes */
    return { ff_cap_read, ff_cap_read, ff_cap_none };
  }

  void rd_init(std::string_view fname) override;
  void read() override;
  void rd_deinit() override;

private:

  /* Constants */

  /*
   * Names of the POIs on miniHomer
   */
  static constexpr const char* poinames[] = {
    "Home", "Car", "Boat", "Heart", "Bar"
  };

  /* Member Functions */

  static void lla2ecef(double lat, double lng, double alt, double* ecef_x, double* ecef_y, double* ecef_z);
  void miniHomer_get_poi();
  int miniHomer_set_poi(uint16_t poinum, const OptionString& opt_poi);

  /* Data Members */

  OptionString opt_set_poi_home;	/* set if a "poi" option was used */
  OptionString opt_set_poi_car;	/* set if a "poi" option was used */
  OptionString opt_set_poi_boat;	/* set if a "poi" option was used */
  OptionString opt_set_poi_heart;	/* set if a "poi" option was used */
  OptionString opt_set_poi_bar;	/* set if a "poi" option was used */

  std::vector<arglist_t> miniHomer_args = {
    { .argstring = "baud", .argval = &opt_dlbaud, .helpstring = "Baud rate used for download", .defaultvalue = "115200", .argtype = ARGTYPE_INT, .minvalue = "0", .maxvalue = "115200" },
    { .argstring = "dump-file", .argval = &opt_dump_file, .helpstring = "Dump raw data to this file", .defaultvalue = nullptr, .argtype = ARGTYPE_OUTFILE },
    { .argstring = "erase", .argval = &opt_erase, .helpstring = "Erase device data after download", .defaultvalue = "0", .argtype = ARGTYPE_BOOL },
    { .argstring = "first-sector", .argval = &opt_first_sector, .helpstring = "First sector to be read from the device", .defaultvalue = "0", .argtype = ARGTYPE_INT, .minvalue = "0", .maxvalue = "65535" },
    { .argstring = "initbaud", .argval = &opt_initbaud, .helpstring = "Baud rate used to init device (0=autodetect)", .defaultvalue = "38400", .argtype = ARGTYPE_INT, .minvalue = "38400", .maxvalue = "38400" },
    { .argstring = "last-sector", .argval = &opt_last_sector, .helpstring = "Last sector to be read from the device (-1: smart read everything)", .defaultvalue = "-1", .argtype = ARGTYPE_INT, .minvalue = "-1", .maxvalue = "65535" },
    { .argstring = "no-output", .argval = &opt_no_output, .helpstring = "Disable output (useful with erase)", .defaultvalue = "0", .argtype = ARGTYPE_BOOL },
    { .argstring = "read-at-once", .argval = &opt_read_at_once, .helpstring = "Number of sectors to read at once (0=use single sector mode)", .defaultvalue = "255", .argtype = ARGTYPE_INT, .minvalue = "0", .maxvalue = "255" },
    { .argstring = "Home", .argval = &opt_set_poi_home, .helpstring = "POI for Home Symbol as lat:lng[:alt]", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING, .minvalue = "", .maxvalue = "" },
    { .argstring = "Car", .argval = &opt_set_poi_car, .helpstring = "POI for Car Symbol as lat:lng[:alt]", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING, .minvalue = "", .maxvalue = "" },
    { .argstring = "Boat", .argval = &opt_set_poi_boat, .helpstring = "POI for Boat Symbol as lat:lng[:alt]", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING, .minvalue = "", .maxvalue = "" },
    { .argstring = "Heart", .argval = &opt_set_poi_heart, .helpstring = "POI for Heart Symbol as lat:lng[:alt]", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING, .minvalue = "", .maxvalue = "" },
    { .argstring = "Bar", .argval = &opt_set_poi_bar, .helpstring = "POI for Bar Symbol as lat:lng[:alt]", .defaultvalue = nullptr, .argtype = ARGTYPE_STRING, .minvalue = "", .maxvalue = "" },
    { .argstring = "gps-utc-offset", .argval = &opt_gps_utc_offset, .helpstring = "Seconds that GPS time tracks UTC (0: best guess)", .defaultvalue = "0", .argtype = ARGTYPE_INT },
    { .argstring = "gps-week-rollover", .argval = &opt_gps_week_rollover, .helpstring = "GPS week rollover period we're in (-1: best guess)", .defaultvalue = "-1", .argtype = ARGTYPE_INT },
  };

  gb::string mhport;

};

#endif // SKYTRAQ_H_INCLUDED_

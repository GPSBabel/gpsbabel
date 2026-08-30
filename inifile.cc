/*
    Library for inifile like data files.

    Copyright (C) 2006 Olaf Klein, o.b.klein@gpsbabel.org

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

#include "inifile.h"

#include <cstdlib>             // for getenv
#include <filesystem>
#include <optional>
#include <string>
#include <string_view>
#include <unordered_map>
#include <utility>             // for move

#include <QString>             // for QString overloads

#include "defs.h"              // for gbFatal, gbWarning
#include "src/core/file.h"     // for File
#include "src/core/gbtypes.h"  // for gb::string
#include "src/core/logging.h"  // for Fatal


struct inifile_t {
  std::unordered_map<gb::string, InifileSection> sections;
  gb::string source;
};

class InifileSection
{
public:
  gb::string name;
  std::unordered_map<gb::string, gb::string> entries;

  InifileSection() = default;
  explicit InifileSection(gb::string nm) : name{std::move(nm)} {}
};

/* internal procedures */

static constexpr char GPSBABEL_INIFILE[] = "gpsbabel.ini";
#ifndef __WIN32__
static constexpr char GPSBABEL_SUBDIR[] = ".gpsbabel";
#endif


static std::string
find_gpsbabel_inifile(std::string_view path)  /* can be empty */
{
  std::filesystem::path p;
  if (!path.empty()) {
    p = std::filesystem::path(path) / GPSBABEL_INIFILE;
  } else {
    p = GPSBABEL_INIFILE;
  }
  std::error_code ec;
  if (std::filesystem::exists(p, ec) && std::filesystem::is_regular_file(p, ec)) {
    return p.string();
  }
  return {};
}

static std::string
open_gpsbabel_inifile()
{
  const char* envstr = getenv("GPSBABELINI");
  if (envstr != nullptr && *envstr != '\0') {
    std::error_code ec;
    if (std::filesystem::exists(envstr, ec) && std::filesystem::is_regular_file(envstr, ec)) {
      return envstr;
    }
    gbWarning("WARNING: GPSBabel-inifile, defined in environment, NOT found!\n");
    return {};
  }
  std::string name = find_gpsbabel_inifile("");  // Check in current directory first.
  if (name.empty()) {
#ifdef __WIN32__
    const char* appdata = getenv("APPDATA");
    const char* windir = getenv("WINDIR");
    const char* sysroot = getenv("SYSTEMROOT");
    if (appdata && !(name = find_gpsbabel_inifile(appdata)).empty()) return name;
    if (windir && !(name = find_gpsbabel_inifile(windir)).empty()) return name;
    if (sysroot && !(name = find_gpsbabel_inifile(sysroot)).empty()) return name;
#else
#ifdef _WIN32
    const char* home = getenv("USERPROFILE");
#else
    const char* home = getenv("HOME");
#endif
    if (home) {
      name = find_gpsbabel_inifile((std::filesystem::path(home) / GPSBABEL_SUBDIR).string());
    }
    if (name.empty()) {
      name = find_gpsbabel_inifile("/usr/local/etc");
    }
    if (name.empty()) {
      name = find_gpsbabel_inifile("/etc");
    }
#endif
  }
  return name;
}

static void
inifile_load_file(gb::File* file, inifile_t* inifile)
{
  gb::string buf;
  InifileSection* current_section = nullptr;

  while (!file->atEnd()) {
    buf = file->readLine();
    if (buf.empty()) break;
    buf = buf.trimmed();

    if (buf.empty()) {
      continue;  /* skip empty lines */
    }
    if ((buf[0] == '#') || (buf[0] == ';')) {
      continue;  /* skip comments */
    }

    if (buf[0] == '[') {
      gb::string section_name;
      auto close_bracket = buf.find(']');
      if (close_bracket != gb::string::npos) {
        section_name = gb::string(buf.substr(1, close_bracket - 1)).trimmed();
      }
      if (section_name.empty()) {
        gbFatal(FatalMsg() << "invalid section header '" << section_name
			<< "' in '" << inifile->source << "'.");
      }

      // form lowercase key to implement CaseInsensitive matching.
      section_name = section_name.toLower();
      auto [it, inserted] = inifile->sections.emplace(section_name, InifileSection(section_name));
      current_section = &it->second;
    } else {
      if (current_section == nullptr || current_section->name.empty()) {
        gbFatal("missing section header in '%s'.\n",
              inifile->source.c_str());
      }

      // Store key in lower case to implement CaseInsensitive matching.
      auto eq_pos = buf.find('=');
      gb::string key;
      gb::string value;
      if (eq_pos != gb::string::npos) {
        key = gb::string(buf.substr(0, eq_pos)).trimmed().toLower();
        value = gb::string(buf.substr(eq_pos + 1)).trimmed();
      } else {
        key = buf.toLower();
        value = "";
      }
      current_section->entries[key] = value;
    }
  }
}

static std::optional<gb::string>
inifile_find_value(const inifile_t* inifile, std::string_view sec_name, std::string_view key)
{
  if (inifile == nullptr) {
    return std::nullopt;
  }

  // CaseInsensitive matching implemented by forcing sec_name & key to lower case.
  gb::string lower_sec = gb::string(sec_name).toLower();
  auto sec_it = inifile->sections.find(lower_sec);
  if (sec_it == inifile->sections.end()) {
    return std::nullopt;
  }

  gb::string lower_key = gb::string(key).toLower();
  auto ent_it = sec_it->second.entries.find(lower_key);
  if (ent_it == sec_it->second.entries.end()) {
    return std::nullopt;
  }
  return ent_it->second;
}

/* public procedures */

inifile_t*
inifile_init(std::string_view filename)
{
  std::string name;

  if (filename.empty()) {
    name = open_gpsbabel_inifile();
    if (name.empty()) {
      return nullptr;
    }
  } else {
    name = filename;
  }

  gb::File file(name);
  file.open(gb::File::ReadOnly);

  auto* result = new inifile_t;
  result->source = std::filesystem::absolute(file.fileName().c_str()).string();
  inifile_load_file(&file, result);

  file.close();
  return result;
}

inifile_t*
inifile_init(const QString& filename)
{
  return inifile_init(filename.toStdString());
}

void
inifile_done(inifile_t* inifile)
{
  delete inifile;
}

bool
inifile_has_section(const inifile_t* inifile, std::string_view section)
{
  if (inifile == nullptr) {
    return false;
  }
  return inifile->sections.find(gb::string(section).toLower()) != inifile->sections.end();
}

bool
inifile_has_section(const inifile_t* inifile, const QString& section)
{
  return inifile_has_section(inifile, section.toStdString());
}

std::optional<gb::string>
inifile_readstr(const inifile_t* inifile, std::string_view section, std::string_view key)
{
  return inifile_find_value(inifile, section, key);
}

QString
inifile_readstr(const inifile_t* inifile, const QString& section, const QString& key)
{
  auto opt = inifile_find_value(inifile, section.toStdString(), key.toStdString());
  return opt ? QString::fromStdString(*opt) : QString();
}

int
inifile_readint(const inifile_t* inifile, std::string_view section, std::string_view key, int* value)
{
  auto opt = inifile_find_value(inifile, section, key);
  if (!opt) {
    return 0;
  }

  if (value != nullptr) {
    try {
      *value = std::stoi(*opt);
    } catch (...) {
      return 0;
    }
  }
  return 1;
}

int
inifile_readint(const inifile_t* inifile, const QString& section, const QString& key, int* value)
{
  return inifile_readint(inifile, section.toStdString(), key.toStdString(), value);
}

int
inifile_readint_def(const inifile_t* inifile, std::string_view section, std::string_view key, const int def)
{
  int result;
  if (inifile_readint(inifile, section, key, &result) == 0) {
    return def;
  }
  return result;
}

int
inifile_readint_def(const inifile_t* inifile, const QString& section, const QString& key, const int def)
{
  return inifile_readint_def(inifile, section.toStdString(), key.toStdString(), def);
}

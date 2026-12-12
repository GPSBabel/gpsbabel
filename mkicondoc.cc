// Display all the Garmin icons that we know about so we can copy/paste
// into our doc, xmldoc/chapters/garmin_icons.xml.

#include <algorithm>             // for sort
#include <cstdio>                // for printf
#include <string_view>           // for string_view
#include <vector>                // for vector

#include "garmin_icon_tables.h"  // for icon_mapping_t, garmin_icon_table, garmin_smart_icon_table


int main()
{
  std::vector<icon_mapping_t> table;
  table.reserve(garmin_icon_table.size() + garmin_smart_icon_table.size());
  table.insert(table.end(), garmin_icon_table.begin(), garmin_icon_table.end());
  table.insert(table.end(), garmin_smart_icon_table.begin(), garmin_smart_icon_table.end());

  auto sort_lambda = [](const icon_mapping_t& a, const icon_mapping_t& b) -> bool {
    return std::string_view(a.icon) < std::string_view(b.icon);
  };
  std::sort(table.begin(), table.end(), sort_lambda);

  for (const auto& entry : table) {
    printf("    <member>%s</member>\n", entry.icon);
  }

  return 0;
}

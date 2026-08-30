set(GPSBABEL_WITH_TINYXML2 "included" CACHE STRING "no|pkgconfig|included*|custom.")
if(GPSBABEL_WITH_TINYXML2 STREQUAL "included")
  add_library(tinyxml2 STATIC
    src/core/tinyxml2/tinyxml2.cpp
    src/core/tinyxml2/tinyxml2.h
  )
  target_include_directories(tinyxml2 PUBLIC src/core/tinyxml2)
  if(MSVC)
    target_compile_definitions(tinyxml2 PRIVATE _CRT_SECURE_NO_WARNINGS)
  endif()
  list(APPEND LIBS tinyxml2)
endif()

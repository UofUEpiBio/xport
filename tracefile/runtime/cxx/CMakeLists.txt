cmake_minimum_required(VERSION 3.25)
project(tracefile CXX C)

# For libcbor, so that there is one pin of it.
if(NOT TARGET cbor)
  add_subdirectory(../../../gdecl/runtime/cxx gdecl_rt EXCLUDE_FROM_ALL)
  FetchContent_GetProperties(libcbor)
endif()

find_package(Python3 REQUIRED COMPONENTS Interpreter)
set(generator ${CMAKE_CURRENT_SOURCE_DIR}/../../generate_tags.py)
set(tags ${CMAKE_CURRENT_SOURCE_DIR}/../../tags.json)
add_custom_command(
  OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/tracefile_tags.hpp
  COMMAND ${Python3_EXECUTABLE} -I ${generator} hpp ${tags} > ${CMAKE_CURRENT_BINARY_DIR}/tracefile_tags.hpp
  DEPENDS ${generator} ${tags}
  VERBATIM)
add_custom_target(tracefile_tags DEPENDS ${CMAKE_CURRENT_BINARY_DIR}/tracefile_tags.hpp)

add_library(tracefile INTERFACE)
add_dependencies(tracefile tracefile_tags)
target_include_directories(tracefile INTERFACE ${CMAKE_CURRENT_SOURCE_DIR} ${CMAKE_CURRENT_BINARY_DIR})
target_compile_features(tracefile INTERFACE cxx_std_17)
target_link_libraries(tracefile INTERFACE cbor)
# libcbor generates cbor/configuration.h into its build dir.
target_include_directories(tracefile SYSTEM INTERFACE ${libcbor_BINARY_DIR})

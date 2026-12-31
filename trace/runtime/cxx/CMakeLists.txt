cmake_minimum_required(VERSION 3.25)
project(xt_trace CXX C)

# For libcbor, so that there is one pin of it.
if(NOT TARGET cbor)
  add_subdirectory(../../../gdecl/runtime/cxx gdecl_rt EXCLUDE_FROM_ALL)
  FetchContent_GetProperties(libcbor)
endif()

find_package(Python3 REQUIRED COMPONENTS Interpreter)
set(generator ${CMAKE_CURRENT_SOURCE_DIR}/../../generate_tags.py)
set(tags ${CMAKE_CURRENT_SOURCE_DIR}/../../tags.json)
add_custom_command(
  OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/xt_trace_tags.hpp
  COMMAND ${Python3_EXECUTABLE} -I ${generator} hpp ${tags} > ${CMAKE_CURRENT_BINARY_DIR}/xt_trace_tags.hpp
  DEPENDS ${generator} ${tags}
  VERBATIM)
add_custom_target(xt_trace_tags DEPENDS ${CMAKE_CURRENT_BINARY_DIR}/xt_trace_tags.hpp)

add_library(xt_trace INTERFACE)
add_dependencies(xt_trace xt_trace_tags)
target_include_directories(xt_trace INTERFACE ${CMAKE_CURRENT_SOURCE_DIR} ${CMAKE_CURRENT_BINARY_DIR})
target_compile_features(xt_trace INTERFACE cxx_std_17)
target_link_libraries(xt_trace INTERFACE cbor)
# libcbor generates cbor/configuration.h into its build dir.
target_include_directories(xt_trace SYSTEM INTERFACE ${libcbor_BINARY_DIR})

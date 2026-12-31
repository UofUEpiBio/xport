cmake_minimum_required(VERSION 3.25)
project(gdecl_rt CXX C)

include(FetchContent)

# Some pinned dependencies ask for CMake < 3.10, which CMake 4 deprecates. Their releases are pinned by hash, so the
# warning is not ours to fix: silence it while adding them. Takes the arguments of FetchContent_Declare.
macro(gdecl_fetch_quietly name)
  # SOURCE_SUBDIR names no directory, so this only downloads. FetchContent's functions keep the warning settings they
  # were defined with, so the dependency has to be added from here to be silenced.
  FetchContent_Declare(${name} ${ARGN} SOURCE_SUBDIR download-only)
  FetchContent_MakeAvailable(${name})
  # CMake 4.4 and later go by the diagnostic, earlier versions by the variable.
  if(COMMAND cmake_diagnostic)
    cmake_diagnostic(PUSH)
    cmake_diagnostic(SET CMD_DEPRECATED IGNORE)
  endif()
  set(CMAKE_WARN_DEPRECATED FALSE CACHE BOOL "" FORCE)
  add_subdirectory(${${name}_SOURCE_DIR} ${${name}_BINARY_DIR} SYSTEM)
  unset(CMAKE_WARN_DEPRECATED CACHE)
  if(COMMAND cmake_diagnostic)
    cmake_diagnostic(POP)
  endif()
endmacro()

# libcbor 0.11 declares an old minimum CMake version; CMake 4 needs this to accept it.
set(CMAKE_POLICY_VERSION_MINIMUM 3.5)
set(WITH_TESTS OFF CACHE BOOL "" FORCE)
set(WITH_EXAMPLES OFF CACHE BOOL "" FORCE)
set(BUILD_SHARED_LIBS OFF CACHE BOOL "" FORCE)
gdecl_fetch_quietly(libcbor
  URL https://github.com/PJK/libcbor/archive/refs/tags/v0.11.0.tar.gz
  URL_HASH SHA256=89e0a83d16993ce50651a7501355453f5250e8729dfc8d4a251a78ea23bb26d7
  DOWNLOAD_EXTRACT_TIMESTAMP TRUE)
# libcbor turns on LTO for itself, which leaves bitcode in libcbor.a that GNU ld cannot link without a plugin.
set_target_properties(cbor PROPERTIES INTERPROCEDURAL_OPTIMIZATION OFF)

add_library(gdecl_rt INTERFACE)
target_include_directories(gdecl_rt INTERFACE ${CMAKE_CURRENT_SOURCE_DIR})
target_compile_features(gdecl_rt INTERFACE cxx_std_23)
target_link_libraries(gdecl_rt INTERFACE cbor)
# libcbor generates cbor/configuration.h into its build dir.
target_include_directories(gdecl_rt SYSTEM INTERFACE ${libcbor_BINARY_DIR})

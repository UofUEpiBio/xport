cmake_minimum_required(VERSION 3.20)
project(gdecl_rt CXX C)

include(FetchContent)
# libcbor 0.11 declares an old minimum CMake version; CMake 4 needs this to accept it.
set(CMAKE_POLICY_VERSION_MINIMUM 3.5)
set(WITH_TESTS OFF CACHE BOOL "" FORCE)
set(WITH_EXAMPLES OFF CACHE BOOL "" FORCE)
set(BUILD_SHARED_LIBS OFF CACHE BOOL "" FORCE)
FetchContent_Declare(libcbor
  URL https://github.com/PJK/libcbor/archive/refs/tags/v0.11.0.tar.gz
  URL_HASH SHA256=89e0a83d16993ce50651a7501355453f5250e8729dfc8d4a251a78ea23bb26d7
  DOWNLOAD_EXTRACT_TIMESTAMP TRUE)
# libcbor's own CMakeLists.txt asks for CMake < 3.10, which CMake 4 deprecates. The release is pinned by hash, so the
# warning is not ours to fix: silence it for this one subproject only.
set(CMAKE_WARN_DEPRECATED FALSE CACHE BOOL "" FORCE)
FetchContent_MakeAvailable(libcbor)
unset(CMAKE_WARN_DEPRECATED CACHE)
# libcbor turns on LTO for itself, which leaves bitcode in libcbor.a that GNU ld cannot link without a plugin.
set_target_properties(cbor PROPERTIES INTERPROCEDURAL_OPTIMIZATION OFF)

add_library(gdecl_rt INTERFACE)
target_include_directories(gdecl_rt INTERFACE ${CMAKE_CURRENT_SOURCE_DIR})
target_compile_features(gdecl_rt INTERFACE cxx_std_23)
target_link_libraries(gdecl_rt INTERFACE cbor)
# libcbor generates cbor/configuration.h into its build dir.
target_include_directories(gdecl_rt INTERFACE ${libcbor_BINARY_DIR})

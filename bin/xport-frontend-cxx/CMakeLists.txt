cmake_minimum_required(VERSION 3.25)
project(xport_cxx C CXX)

# name each static library once on the link line; Apple's ld warns about repeats
if(POLICY CMP0156)
  cmake_policy(SET CMP0156 NEW)
endif()

set(CMAKE_CXX_STANDARD 23)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_EXPORT_COMPILE_COMMANDS ON)

find_package(Clang REQUIRED CONFIG)
message(STATUS "Clang ${LLVM_PACKAGE_VERSION} from ${Clang_DIR}")

set(XPORT_ROOT "${CMAKE_CURRENT_SOURCE_DIR}/../..")

get_filename_component(LLVM_PREFIX "${LLVM_INCLUDE_DIRS}" DIRECTORY)
file(GLOB RESOURCE_DIRS "${LLVM_PREFIX}/lib/clang/*")
list(GET RESOURCE_DIRS 0 XPORT_RESOURCE_DIR)

include(FetchContent)
FetchContent_Declare(cli11
  URL https://codeload.github.com/CLIUtils/CLI11/tar.gz/refs/tags/v2.5.0
  URL_HASH SHA256=17e02b4cddc2fa348e5dbdbb582c59a3486fa2b2433e70a0c3bacb871334fd55
  DOWNLOAD_EXTRACT_TIMESTAMP TRUE)
FetchContent_MakeAvailable(cli11)

# only brew puts libc++ here
if(EXISTS ${LLVM_PREFIX}/lib/c++)
  link_directories(${LLVM_PREFIX}/lib/c++)
endif()

add_subdirectory(${XPORT_ROOT}/lib/frontend/cxx core)

add_executable(xport-frontend-cxx main.cpp)
target_link_libraries(xport-frontend-cxx PRIVATE xport_ast xport_core CLI11::CLI11)
target_include_directories(xport-frontend-cxx SYSTEM PRIVATE ${LLVM_INCLUDE_DIRS})
if(NOT LLVM_ENABLE_RTTI)
  target_compile_options(xport-frontend-cxx PRIVATE -fno-rtti)
endif()

include(CTest)
if(BUILD_TESTING)
  add_subdirectory(${XPORT_ROOT}/lib/frontend/cxx/tests tests)
endif()

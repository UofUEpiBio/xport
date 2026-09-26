cmake_minimum_required(VERSION 3.20)
project(xport_cxx CXX)

set(CMAKE_CXX_STANDARD 23)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_EXPORT_COMPILE_COMMANDS ON)

# LLVM comes from one prefix (Homebrew's), pass -DCMAKE_PREFIX_PATH=$(brew --prefix llvm).
find_package(Clang REQUIRED CONFIG)
message(STATUS "Clang ${LLVM_PACKAGE_VERSION} from ${Clang_DIR}")

include_directories(SYSTEM ${LLVM_INCLUDE_DIRS} ${CLANG_INCLUDE_DIRS})
separate_arguments(LLVM_DEFS UNIX_COMMAND "${LLVM_DEFINITIONS}")
add_definitions(${LLVM_DEFS})

# Every Clang call lives in src/ast/ (plan section 7).
add_executable(xport-cxx-parse-check src/ast/parse_check.cpp)
target_link_libraries(xport-cxx-parse-check PRIVATE clang-cpp LLVM)
# LLVM is built without RTTI by default.
if(NOT LLVM_ENABLE_RTTI)
  target_compile_options(xport-cxx-parse-check PRIVATE -fno-rtti)
endif()
# Homebrew's libc++ is newer than the system one, so link against it rather than /usr/lib.
get_filename_component(LLVM_PREFIX "${LLVM_INCLUDE_DIRS}" DIRECTORY)
file(GLOB RESOURCE_DIRS "${LLVM_PREFIX}/lib/clang/*")
list(GET RESOURCE_DIRS 0 XPORT_RESOURCE_DIR)
target_compile_definitions(xport-cxx-parse-check PRIVATE
  XPORT_LLVM_PREFIX="${LLVM_PREFIX}" XPORT_RESOURCE_DIR="${XPORT_RESOURCE_DIR}")
target_link_directories(xport-cxx-parse-check PRIVATE ${LLVM_PREFIX}/lib/c++)

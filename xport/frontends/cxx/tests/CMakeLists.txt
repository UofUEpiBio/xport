gdecl_fetch_quietly(doctest
  URL https://codeload.github.com/doctest/doctest/tar.gz/refs/tags/v2.4.12
  URL_HASH SHA256=73381c7aa4dee704bd935609668cf41880ea7f19fa0504a200e13b74999c2d70
  DOWNLOAD_EXTRACT_TIMESTAMP TRUE)
include(${doctest_SOURCE_DIR}/scripts/cmake/doctest.cmake)

set(XPORT_DRIVER "${PROJECT_SOURCE_DIR}/../../../_build/default/xport/bin/xport.exe"
  CACHE FILEPATH "path to the xport.exe used by the CLI tests")

function(xport_test name)
  add_executable(${name} main.cpp ${ARGN})
  target_link_libraries(${name} PRIVATE xport_core doctest::doctest)
  target_compile_options(${name} PRIVATE -Wall -Wextra -Werror)
  doctest_discover_tests(${name})
endfunction()

xport_test(xport-unit-tests unit.cpp contract_properties.cpp)

xport_test(xport-frontend-tests
  inference_test.cpp pointer_test.cpp ownership_test.cpp callback_test.cpp parameter_test.cpp directive_test.cpp
  export_test.cpp cli_test.cpp)
target_link_libraries(xport-frontend-tests PRIVATE xport_ast)
FetchContent_GetProperties(libcbor)
add_subdirectory(../../../../tracefile/runtime/cxx tracefile)
add_dependencies(xport-frontend-tests tracefile_tags)
add_dependencies(xport-frontend-tests xport-frontend-cxx)
target_compile_definitions(xport-frontend-tests PRIVATE
  XPORT_TEST_HEADERS="${CMAKE_CURRENT_SOURCE_DIR}/headers"
  XPORT_TEST_RUNTIME="${CMAKE_CURRENT_SOURCE_DIR}/../runtime"
  XPORT_TEST_ABI="${PROJECT_SOURCE_DIR}/../../abi"
  XPORT_TEST_TRACE="${PROJECT_SOURCE_DIR}/../../../tracefile/runtime/cxx"
  XPORT_TEST_TRACE_TAGS="${CMAKE_CURRENT_BINARY_DIR}/tracefile"
  XPORT_TEST_CBOR_SOURCE="${libcbor_SOURCE_DIR}/src"
  XPORT_TEST_CBOR_BUILD="${libcbor_BINARY_DIR}"
  XPORT_TEST_CBOR_EXPORT="${libcbor_BINARY_DIR}/src"
  XPORT_TEST_LLVM="${LLVM_PREFIX}"
  XPORT_TEST_FRONTEND="$<TARGET_FILE:xport-frontend-cxx>"
  XPORT_TEST_DRIVER="${XPORT_DRIVER}")

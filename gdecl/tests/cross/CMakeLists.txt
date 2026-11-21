cmake_minimum_required(VERSION 3.20)
project(gdecl_cross CXX)
set(CMAKE_CXX_STANDARD 23)
add_subdirectory(${GDECL_RT_DIR} gdecl_rt)
add_executable(write_toy write_toy.cpp)
target_include_directories(write_toy PRIVATE ${GDECL_GENERATED_DIR})
target_link_libraries(write_toy PRIVATE gdecl_rt)
add_executable(write_trees write_trees.cpp)
target_include_directories(write_trees PRIVATE ${GDECL_GENERATED_DIR})
target_link_libraries(write_trees PRIVATE gdecl_rt)

add_executable(read_back read_back.cpp)
target_include_directories(read_back PRIVATE ${GDECL_GENERATED_DIR})
target_link_libraries(read_back PRIVATE gdecl_rt)

# The writers use no exceptions, and a body that omits a field is an error.
foreach(t write_toy write_trees read_back)
  target_compile_options(${t} PRIVATE -fno-exceptions -Wall -Wextra -Werror -Wmissing-field-initializers)
endforeach()

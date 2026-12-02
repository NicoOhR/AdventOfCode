cmake_minimum_required(VERSION 3.24)

# Must be set before project(), or CMake picks its own default.
# "native" = whatever GPU is in this machine (sm_75 for the 1660 Super).
if(NOT DEFINED CMAKE_CUDA_ARCHITECTURES)
  set(CMAKE_CUDA_ARCHITECTURES native)
endif()

project(aoc LANGUAGES CXX CUDA)

set(CMAKE_CXX_STANDARD 20)
set(CMAKE_CUDA_STANDARD 20)
set(CMAKE_CUDA_STANDARD_REQUIRED ON)
set(CMAKE_EXPORT_COMPILE_COMMANDS ON)  # for clangd

if(NOT CMAKE_BUILD_TYPE)
  set(CMAKE_BUILD_TYPE Release)
endif()

# One executable per solution file: 2026/day01.cu -> build/<preset>/bin/2026_day01
file(GLOB_RECURSE DAY_SOURCES CONFIGURE_DEPENDS "${CMAKE_SOURCE_DIR}/20*/day*.cu")

foreach(src ${DAY_SOURCES})
  get_filename_component(day  ${src} NAME_WE)
  get_filename_component(dir  ${src} DIRECTORY)
  get_filename_component(year ${dir} NAME)
  set(target ${year}_${day})

  add_executable(${target} ${src})
  target_include_directories(${target} PRIVATE ${CMAKE_SOURCE_DIR}/common)
  target_compile_options(${target} PRIVATE
    $<$<COMPILE_LANGUAGE:CUDA>:--expt-relaxed-constexpr>
    # Debug: full device debug info for cuda-gdb (slow code).
    $<$<AND:$<COMPILE_LANGUAGE:CUDA>,$<CONFIG:Debug>>:-G>
    # Release: keep source-line mapping for Nsight Compute / compute-sanitizer.
    $<$<AND:$<COMPILE_LANGUAGE:CUDA>,$<NOT:$<CONFIG:Debug>>>:-lineinfo>
  )
  set_target_properties(${target} PROPERTIES
    RUNTIME_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/bin)
endforeach()

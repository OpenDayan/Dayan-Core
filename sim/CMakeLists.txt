cmake_minimum_required(VERSION 3.20)
project(rvtng_sim LANGUAGES CXX)

set(CMAKE_CXX_STANDARD 20)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_EXPORT_COMPILE_COMMANDS ON)

find_package(verilator HINTS $ENV{VERILATOR_ROOT} ${VERILATOR_ROOT})
if(NOT verilator_FOUND)
  message(FATAL_ERROR "Verilator was not found. Install it or set VERILATOR_ROOT.")
endif()

include(FetchContent)

set(FTXUI_BUILD_DOCS OFF CACHE BOOL "" FORCE)
set(FTXUI_BUILD_EXAMPLES OFF CACHE BOOL "" FORCE)
set(FTXUI_BUILD_TESTS OFF CACHE BOOL "" FORCE)
set(FTXUI_ENABLE_INSTALL OFF CACHE BOOL "" FORCE)
FetchContent_Declare(
  ftxui
  GIT_REPOSITORY https://github.com/ArthurSonzogni/FTXUI.git
  GIT_TAG a15d56ce8c9f624d04e9d4dc57835fad457c8af3
)
FetchContent_MakeAvailable(ftxui)

FetchContent_Declare(
  spdlog
  GIT_REPOSITORY https://github.com/gabime/spdlog.git
  GIT_TAG v1.14.1
)
FetchContent_MakeAvailable(spdlog)

set(TOP_NAME "RVTNGTestTop" CACHE STRING "Verilated top module name")
set(TOP_PACKAGE "top" CACHE STRING "Chisel package path used under generated/")
set(RVTNG_ROOT ${CMAKE_CURRENT_SOURCE_DIR}/..)
set(RTL_DIR ${RVTNG_ROOT}/generated/${TOP_PACKAGE}.${TOP_NAME})
set(VERILOG_FILELIST ${RTL_DIR}/filelist.f)
set(VERILATOR_HIER_BLOCKS_FILE
    ${CMAKE_CURRENT_SOURCE_DIR}/verilator_hier_blocks.vlt
    CACHE FILEPATH "Verilator control file listing modules for hierarchical Verilation")
set(VERILATOR_HIER_PCH_ALIASES_SCRIPT
    ${CMAKE_CURRENT_SOURCE_DIR}/verilator_hier_pch_aliases.cmake)
set(VERILATOR_HIER_CACHE_SCRIPT
    ${CMAKE_CURRENT_SOURCE_DIR}/verilator_hier_cache.py)

set(NPU_QEMU_BIN
    ${RVTNG_ROOT}/dependencies/npu-qemu/build/dl-riscv64
    CACHE FILEPATH "npu-qemu executable")
set(NPU_FIRMWARE_ELF
    ${RVTNG_ROOT}/dependencies/npu-firmware/bl0/bootrom.elf
    CACHE FILEPATH "npu-firmware bootrom ELF")

if(NOT EXISTS ${VERILOG_FILELIST})
  message(FATAL_ERROR "Missing ${VERILOG_FILELIST}. Run `make sim-verilog` first.")
endif()
if(NOT EXISTS ${NPU_QEMU_BIN})
  message(WARNING "NPU_QEMU_BIN does not exist yet: ${NPU_QEMU_BIN}. Build dependencies/npu-qemu or override -DNPU_QEMU_BIN=... before running.")
endif()
if(NOT EXISTS ${NPU_FIRMWARE_ELF})
  message(WARNING "NPU_FIRMWARE_ELF does not exist yet: ${NPU_FIRMWARE_ELF}. Build dependencies/npu-firmware or override -DNPU_FIRMWARE_ELF=... before running.")
endif()

file(STRINGS ${VERILOG_FILELIST} VERILOG_FILELIST_ENTRIES)
set_property(DIRECTORY APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS ${VERILOG_FILELIST})
set(VERILOG_SOURCES)
foreach(VERILOG_ENTRY IN LISTS VERILOG_FILELIST_ENTRIES)
  string(STRIP "${VERILOG_ENTRY}" VERILOG_ENTRY)
  if(VERILOG_ENTRY STREQUAL "")
    continue()
  endif()
  if(IS_ABSOLUTE "${VERILOG_ENTRY}")
    list(APPEND VERILOG_SOURCES "${VERILOG_ENTRY}")
  else()
    list(APPEND VERILOG_SOURCES "${RTL_DIR}/${VERILOG_ENTRY}")
  endif()
endforeach()
list(REMOVE_DUPLICATES VERILOG_SOURCES)

add_subdirectory(
  ${RVTNG_ROOT}/csrc/DRAMsim3
  ${CMAKE_CURRENT_BINARY_DIR}/dramsim3
  EXCLUDE_FROM_ALL
)

set(SIM_SOURCES
  ${CMAKE_CURRENT_SOURCE_DIR}/src/main.cpp
  ${RVTNG_ROOT}/csrc/utils/bar.cpp
  ${RVTNG_ROOT}/csrc/utils/cliUtils.cpp
  ${RVTNG_ROOT}/csrc/utils/DPIAXI4.cpp
)

set(THREADS 4 CACHE STRING "Verilated simulation runtime threads; 0 uses physical core count")
cmake_host_system_information(RESULT PHYSICAL_CORES QUERY NUMBER_OF_PHYSICAL_CORES)
if(THREADS STREQUAL "0")
  set(THREADS ${PHYSICAL_CORES})
endif()
message(STATUS "THREADS (simulation runtime): ${THREADS}")

option(TRACE_FST "Enable FST tracing" ON)
message(STATUS "TRACE_FST: ${TRACE_FST}")

option(VERILATOR_HIERARCHICAL "Enable Verilator hierarchical compilation" ON)
set(VERILATOR_COMPILE_JOBS "auto" CACHE STRING
    "Parallel jobs for Verilator compilation; auto follows cmake/make -j when available")
set(VERILATOR_HIERARCHICAL_THREADS "${VERILATOR_COMPILE_JOBS}" CACHE STRING
    "Parallel hierarchical Verilation jobs; auto follows VERILATOR_COMPILE_JOBS")
set(VERILATOR_VERILATE_JOBS "${VERILATOR_COMPILE_JOBS}" CACHE STRING
    "Parallel Verilator jobs used while generating hierarchical blocks; auto follows VERILATOR_COMPILE_JOBS")
set(VERILATOR_BUILD_JOBS "${VERILATOR_COMPILE_JOBS}" CACHE STRING
    "Parallel C++ build jobs used by Verilator --build; auto follows VERILATOR_COMPILE_JOBS")
set(VERILATOR_OUTPUT_SPLIT "8192" CACHE STRING
    "Approximate Verilator C++ output-file split threshold in internal statements")
set(VERILATOR_OUTPUT_SPLIT_CFUNCS "64" CACHE STRING
    "Approximate Verilator generated-function split threshold in internal statements")
message(STATUS "VERILATOR_HIERARCHICAL: ${VERILATOR_HIERARCHICAL}")

function(rvtng_resolve_job_count INPUT FALLBACK OUTPUT)
  if("${INPUT}" STREQUAL "" OR "${INPUT}" STREQUAL "auto" OR "${INPUT}" STREQUAL "AUTO")
    set(${OUTPUT} "${FALLBACK}" PARENT_SCOPE)
  elseif("${INPUT}" MATCHES "^[1-9][0-9]*$")
    set(${OUTPUT} "${INPUT}" PARENT_SCOPE)
  else()
    message(FATAL_ERROR "Invalid job count '${INPUT}' for ${OUTPUT}; use a positive integer or auto")
  endif()
endfunction()

set(RVTNG_SIM_INCLUDE_DIRS
  ${CMAKE_CURRENT_SOURCE_DIR}/src
  ${RTL_DIR}
  ${RVTNG_ROOT}/csrc
  ${RVTNG_ROOT}/csrc/utils
  ${RVTNG_ROOT}/csrc/DRAMsim3/src
  ${RVTNG_ROOT}/csrc/DRAMsim3/ext/headers
  ${ftxui_SOURCE_DIR}/include
  ${spdlog_SOURCE_DIR}/include
)

set(RVTNG_SIM_DEFINES
  RVTNG_QEMU_BIN="${NPU_QEMU_BIN}"
  RVTNG_FIRMWARE_ELF="${NPU_FIRMWARE_ELF}"
  RVTNG_WAVE_FILE="wave/${TOP_NAME}.fst"
  VL_USER_FATAL
  VL_USER_STOP
)

function(rvtng_escape_c_string INPUT OUTPUT)
  set(VALUE "${INPUT}")
  string(REPLACE "\\" "\\\\" VALUE "${VALUE}")
  string(REPLACE "\"" "\\\"" VALUE "${VALUE}")
  set(${OUTPUT} "${VALUE}" PARENT_SCOPE)
endfunction()

rvtng_escape_c_string("${NPU_QEMU_BIN}" RVTNG_QEMU_BIN_CSTR)
rvtng_escape_c_string("${NPU_FIRMWARE_ELF}" RVTNG_FIRMWARE_ELF_CSTR)
rvtng_escape_c_string("wave/${TOP_NAME}.fst" RVTNG_WAVE_FILE_CSTR)
set(RVTNG_SIM_CONFIG_HEADER ${CMAKE_CURRENT_BINARY_DIR}/rvtng_sim_config.h)
file(GENERATE OUTPUT ${RVTNG_SIM_CONFIG_HEADER} CONTENT
"#pragma once
#define RVTNG_QEMU_BIN \"${RVTNG_QEMU_BIN_CSTR}\"
#define RVTNG_FIRMWARE_ELF \"${RVTNG_FIRMWARE_ELF_CSTR}\"
#define RVTNG_WAVE_FILE \"${RVTNG_WAVE_FILE_CSTR}\"
")

set(RVTNG_VERILATOR_ARGS
  --timescale 1ns/1ps
  -Wno-fatal
  --max-num-width 1048576
  --timing
  -O3
  --x-assign fast
  --x-initial fast
  --output-split ${VERILATOR_OUTPUT_SPLIT}
  --output-split-cfuncs ${VERILATOR_OUTPUT_SPLIT_CFUNCS}
)

if(VERILATOR_HIERARCHICAL)
  if(NOT EXISTS ${VERILATOR_HIER_BLOCKS_FILE})
    message(FATAL_ERROR "Missing VERILATOR_HIER_BLOCKS_FILE: ${VERILATOR_HIER_BLOCKS_FILE}")
  endif()
  find_package(Python3 REQUIRED COMPONENTS Interpreter)

  set(RVTNG_VERILATOR_WRAPPER ${VERILATOR_ROOT}/bin/verilator)
  set(RVTNG_HIER_MDIR ${CMAKE_CURRENT_BINARY_DIR}/CMakeFiles/${TOP_NAME}.dir/V${TOP_NAME}.hier.dir)
  set(RVTNG_HIER_OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/${TOP_NAME})
  set(RVTNG_HIER_STAMP ${CMAKE_CURRENT_BINARY_DIR}/CMakeFiles/${TOP_NAME}.hier.stamp)
  set(RVTNG_HIER_PLAN ${RVTNG_HIER_MDIR}/V${TOP_NAME}.cmake)
  set(RVTNG_HIER_NATIVE_BUILD_MAKE ${RVTNG_HIER_MDIR}/rvtng_hier_native_build.mk)
  set(RVTNG_HIER_CONFIG_FINGERPRINT ${CMAKE_CURRENT_BINARY_DIR}/CMakeFiles/${TOP_NAME}.hier.config)

  rvtng_resolve_job_count("${VERILATOR_COMPILE_JOBS}" "${PHYSICAL_CORES}" RVTNG_VERILATOR_COMPILE_JOBS_EFFECTIVE)
  rvtng_resolve_job_count("${VERILATOR_HIERARCHICAL_THREADS}" "${RVTNG_VERILATOR_COMPILE_JOBS_EFFECTIVE}" RVTNG_VERILATOR_HIERARCHICAL_THREADS_EFFECTIVE)
  rvtng_resolve_job_count("${VERILATOR_VERILATE_JOBS}" "${RVTNG_VERILATOR_COMPILE_JOBS_EFFECTIVE}" RVTNG_VERILATOR_VERILATE_JOBS_EFFECTIVE)
  rvtng_resolve_job_count("${VERILATOR_BUILD_JOBS}" "${RVTNG_VERILATOR_COMPILE_JOBS_EFFECTIVE}" RVTNG_VERILATOR_BUILD_JOBS_EFFECTIVE)

  list(APPEND RVTNG_VERILATOR_ARGS
    --hierarchical
    --hierarchical-threads ${RVTNG_VERILATOR_HIERARCHICAL_THREADS_EFFECTIVE}
    -j ${RVTNG_VERILATOR_VERILATE_JOBS_EFFECTIVE}
  )

  set(RVTNG_HIER_CFLAGS
    -std=gnu++20
    -O3
    -DNDEBUG
    -DSPDLOG_COMPILED_LIB
    -DVL_USER_FATAL
    -DVL_USER_STOP
    -include
    ${RVTNG_SIM_CONFIG_HEADER}
  )
  if(TRACE_FST)
    list(APPEND RVTNG_VERILATOR_ARGS --trace-fst)
    list(APPEND RVTNG_HIER_CFLAGS
      -DVM_TRACE=1
      -DVM_TRACE_FST=1
      -DVM_TRACE_SAIF=0
      -DVM_TRACE_VCD=0
    )
  else()
    list(APPEND RVTNG_HIER_CFLAGS
      -DVM_TRACE=0
      -DVM_TRACE_FST=0
      -DVM_TRACE_SAIF=0
      -DVM_TRACE_VCD=0
    )
  endif()
  foreach(RVTNG_INCLUDE_DIR IN LISTS RVTNG_SIM_INCLUDE_DIRS)
    list(APPEND RVTNG_HIER_CFLAGS "-I${RVTNG_INCLUDE_DIR}")
  endforeach()
  string(JOIN " " RVTNG_HIER_CFLAGS_STR ${RVTNG_HIER_CFLAGS})

  set(RVTNG_HIER_LDFLAGS
    ${CMAKE_CURRENT_BINARY_DIR}/dramsim3/libdramsim3.a
    ${ftxui_BINARY_DIR}/libftxui-screen.a
    ${ftxui_BINARY_DIR}/libftxui-dom.a
    ${ftxui_BINARY_DIR}/libftxui-component.a
    ${spdlog_BINARY_DIR}/libspdlog.a
    -lz
    -pthread
    -lpthread
    -latomic
    ${ftxui_BINARY_DIR}/libftxui-dom.a
    ${ftxui_BINARY_DIR}/libftxui-screen.a
  )
  string(JOIN " " RVTNG_HIER_LDFLAGS_STR ${RVTNG_HIER_LDFLAGS})
  string(JOIN "\n" RVTNG_HIER_CONFIG_CONTENT
    "top=${TOP_NAME}"
    "threads=${THREADS}"
    "hierarchical_jobs=${RVTNG_VERILATOR_HIERARCHICAL_THREADS_EFFECTIVE}"
    "verilate_jobs=${RVTNG_VERILATOR_VERILATE_JOBS_EFFECTIVE}"
    "build_jobs=${RVTNG_VERILATOR_BUILD_JOBS_EFFECTIVE}"
    "verilator_args=${RVTNG_VERILATOR_ARGS}"
    "cflags=${RVTNG_HIER_CFLAGS_STR}"
    "ldflags=${RVTNG_HIER_LDFLAGS_STR}"
  )
  file(GENERATE OUTPUT ${RVTNG_HIER_CONFIG_FINGERPRINT}
       CONTENT "${RVTNG_HIER_CONFIG_CONTENT}\n")

  message(STATUS "VERILATOR_HIER_BLOCKS_FILE: ${VERILATOR_HIER_BLOCKS_FILE}")
  message(STATUS "VERILATOR_COMPILE_JOBS: ${VERILATOR_COMPILE_JOBS}")
  message(STATUS "VERILATOR_HIERARCHICAL_THREADS: ${VERILATOR_HIERARCHICAL_THREADS}")
  message(STATUS "VERILATOR_VERILATE_JOBS: ${VERILATOR_VERILATE_JOBS}")
  message(STATUS "VERILATOR_BUILD_JOBS: ${VERILATOR_BUILD_JOBS}")
  message(STATUS "Effective Verilator compile jobs: hierarchical=${RVTNG_VERILATOR_HIERARCHICAL_THREADS_EFFECTIVE}, verilate=${RVTNG_VERILATOR_VERILATE_JOBS_EFFECTIVE}, build=${RVTNG_VERILATOR_BUILD_JOBS_EFFECTIVE}")

  add_custom_command(
    OUTPUT ${RVTNG_HIER_STAMP}
    COMMAND ${CMAKE_COMMAND} -E make_directory ${RVTNG_HIER_MDIR}
    COMMAND ${CMAKE_COMMAND} -E env
      VERILATOR_ROOT=${VERILATOR_ROOT}
      MAKEFLAGS=
      ${RVTNG_VERILATOR_WRAPPER}
      --compiler gcc
      --prefix V${TOP_NAME}
      --Mdir ${RVTNG_HIER_MDIR}
      --top-module ${TOP_NAME}
      --threads ${THREADS}
      --cc
      --exe
      --make cmake
      -o ${TOP_NAME}
      -I${RTL_DIR}
      -y ${RTL_DIR}
      ${RVTNG_VERILATOR_ARGS}
      -CFLAGS ${RVTNG_HIER_CFLAGS_STR}
      -LDFLAGS ${RVTNG_HIER_LDFLAGS_STR}
      ${VERILATOR_HIER_BLOCKS_FILE}
      -f ${VERILOG_FILELIST}
      ${SIM_SOURCES}
    COMMAND ${CMAKE_COMMAND} -E env
      VERILATOR_ROOT=${VERILATOR_ROOT}
      MAKEFLAGS=
      ${Python3_EXECUTABLE} ${VERILATOR_HIER_CACHE_SCRIPT}
      --hier-plan ${RVTNG_HIER_PLAN}
      --rtl-dir ${RTL_DIR}
      --verilator ${RVTNG_VERILATOR_WRAPPER}
      --jobs ${RVTNG_VERILATOR_VERILATE_JOBS_EFFECTIVE}
      --native-build-make ${RVTNG_HIER_NATIVE_BUILD_MAKE}
    COMMAND ${CMAKE_COMMAND}
      -DRVTNG_HIER_MDIR=${RVTNG_HIER_MDIR}
      -P ${VERILATOR_HIER_PCH_ALIASES_SCRIPT}
    COMMAND ${CMAKE_COMMAND} -E env
      VERILATOR_ROOT=${VERILATOR_ROOT}
      MAKEFLAGS=
      ${CMAKE_MAKE_PROGRAM}
      -C ${RVTNG_HIER_MDIR}
      -f ${RVTNG_HIER_NATIVE_BUILD_MAKE}
      -j ${RVTNG_VERILATOR_BUILD_JOBS_EFFECTIVE}
      all
    COMMAND ${CMAKE_COMMAND} -E copy ${RVTNG_HIER_MDIR}/${TOP_NAME} ${RVTNG_HIER_OUTPUT}
    COMMAND ${CMAKE_COMMAND} -E touch ${RVTNG_HIER_STAMP}
    DEPENDS ${RVTNG_VERILATOR_WRAPPER} ${VERILATOR_HIER_BLOCKS_FILE} ${VERILATOR_HIER_CACHE_SCRIPT} ${VERILATOR_HIER_PCH_ALIASES_SCRIPT} ${RVTNG_SIM_CONFIG_HEADER} ${RVTNG_HIER_CONFIG_FINGERPRINT} ${VERILOG_FILELIST} ${VERILOG_SOURCES} ${SIM_SOURCES}
    WORKING_DIRECTORY ${RTL_DIR}
    VERBATIM
  )
  add_custom_target(${TOP_NAME} ALL DEPENDS ${RVTNG_HIER_STAMP})
  add_dependencies(${TOP_NAME} dramsim3 ftxui::screen ftxui::dom ftxui::component spdlog::spdlog)
else()
  add_executable(${TOP_NAME} ${SIM_SOURCES})
  target_include_directories(${TOP_NAME} PRIVATE ${RVTNG_SIM_INCLUDE_DIRS})
  target_compile_definitions(${TOP_NAME} PRIVATE ${RVTNG_SIM_DEFINES})
  target_link_libraries(${TOP_NAME} PRIVATE
    dramsim3
    ftxui::screen
    ftxui::dom
    ftxui::component
    spdlog::spdlog
  )

  list(APPEND VERILATOR_SOURCES ${VERILOG_SOURCES})
  if(TRACE_FST)
    verilate(${TOP_NAME}
      SOURCES ${VERILATOR_SOURCES}
      TOP_MODULE ${TOP_NAME}
      PREFIX V${TOP_NAME}
      TRACE_FST
      INCLUDE_DIRS ${RTL_DIR}
      THREADS ${THREADS}
      VERILATOR_ARGS ${RVTNG_VERILATOR_ARGS}
    )
  else()
    verilate(${TOP_NAME}
      SOURCES ${VERILATOR_SOURCES}
      TOP_MODULE ${TOP_NAME}
      PREFIX V${TOP_NAME}
      INCLUDE_DIRS ${RTL_DIR}
      THREADS ${THREADS}
      VERILATOR_ARGS ${RVTNG_VERILATOR_ARGS}
    )
  endif()
endif()

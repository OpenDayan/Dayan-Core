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

set(TOP_NAME "dayan_RVTNGTestTop" CACHE STRING "Verilated top module name")
set(TOP_CLASS "RVTNGTestTop" CACHE STRING "Chisel top class name")
set(TOP_PACKAGE "top" CACHE STRING "Chisel package path used under generated/")
set(RVTNG_ROOT ${CMAKE_CURRENT_SOURCE_DIR}/..)
set(RTL_DIR ${RVTNG_ROOT}/generated/${TOP_PACKAGE}.${TOP_CLASS})
set(VERILOG_FILELIST ${RTL_DIR}/filelist.f)

set(NPU_QEMU_BIN
    ${RVTNG_ROOT}/dependencies/npu-qemu/build/dl-riscv64
    CACHE FILEPATH "npu-qemu executable")
set(NPU_FIRMWARE_ELF
    ${RVTNG_ROOT}/dependencies/npu-firmware/bl0/bootrom.elf
    CACHE FILEPATH "npu-firmware bootrom ELF")
set(RVTNG_DRAM_CONFIG
    ${CMAKE_CURRENT_SOURCE_DIR}/configs/LPDDR5_8Gb_x16_6400_4ch.ini
    CACHE FILEPATH "DRAMsim3 memory configuration")

if(NOT EXISTS ${VERILOG_FILELIST})
  message(FATAL_ERROR "Missing ${VERILOG_FILELIST}. Run `make sim-verilog` first.")
endif()
if(NOT EXISTS ${NPU_QEMU_BIN})
  message(WARNING "NPU_QEMU_BIN does not exist yet: ${NPU_QEMU_BIN}. Build dependencies/npu-qemu or override -DNPU_QEMU_BIN=... before running.")
endif()
if(NOT EXISTS ${NPU_FIRMWARE_ELF})
  message(WARNING "NPU_FIRMWARE_ELF does not exist yet: ${NPU_FIRMWARE_ELF}. Build dependencies/npu-firmware or override -DNPU_FIRMWARE_ELF=... before running.")
endif()
if(NOT EXISTS "${RVTNG_DRAM_CONFIG}")
  message(FATAL_ERROR "RVTNG_DRAM_CONFIG does not exist: ${RVTNG_DRAM_CONFIG}")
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
set(VERILATOR_TRACE_DEPTH "" CACHE STRING
    "Verilator --trace-depth for FST builds; empty means full model")
message(STATUS "VERILATOR_TRACE_DEPTH: ${VERILATOR_TRACE_DEPTH}")

set(VERILATOR_OUTPUT_SPLIT "8192" CACHE STRING
    "Approximate Verilator C++ output-file split threshold in internal statements")
set(VERILATOR_OUTPUT_SPLIT_CFUNCS "64" CACHE STRING
    "Approximate Verilator generated-function split threshold in internal statements")

set(RVTNG_SIM_INCLUDE_DIRS
  ${CMAKE_CURRENT_SOURCE_DIR}/src
  ${RTL_DIR}
  ${RVTNG_ROOT}/dependencies/npu-qemu/include/hw/riscv
  ${RVTNG_ROOT}/csrc
  ${RVTNG_ROOT}/csrc/utils
  ${RVTNG_ROOT}/csrc/DRAMsim3/src
  ${RVTNG_ROOT}/csrc/DRAMsim3/ext/headers
  ${ftxui_SOURCE_DIR}/include
  ${spdlog_SOURCE_DIR}/include
)

set(RVTNG_SIM_DEFINES
  RVTNG_DUT_HEADER="V${TOP_NAME}.h"
  RVTNG_DUT_CLASS=V${TOP_NAME}
  RVTNG_TOP_NAME="${TOP_NAME}"
  RVTNG_QEMU_BIN="${NPU_QEMU_BIN}"
  RVTNG_FIRMWARE_ELF="${NPU_FIRMWARE_ELF}"
  RVTNG_WAVE_FILE="wave/${TOP_NAME}.fst"
  VL_USER_FATAL
  VL_USER_STOP
)

set_source_files_properties(
  ${CMAKE_CURRENT_SOURCE_DIR}/src/main.cpp
  ${RVTNG_ROOT}/csrc/utils/DPIAXI4.cpp
  PROPERTIES COMPILE_DEFINITIONS "RVTNG_DRAM_CONFIG=\"${RVTNG_DRAM_CONFIG}\""
)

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

if(TRACE_FST AND NOT VERILATOR_TRACE_DEPTH STREQUAL "")
  list(APPEND RVTNG_VERILATOR_ARGS --trace-depth ${VERILATOR_TRACE_DEPTH})
endif()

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

# Verilator's CMake integration does not attach a COMMENT to the custom command
# that generates the model.  With a highly split model, the Unix Makefiles
# generator otherwise constructs a progress message containing every output
# path.  That message can exceed Linux's per-argument size limit before
# Verilator itself is started.  Add a short comment only to Verilator commands;
# leave all other rule messages enabled (the default).
function(add_custom_command)
  set(RVTNG_CUSTOM_COMMAND_ARGS ${ARGV})
  set(RVTNG_IS_VERILATOR_COMMAND OFF)
  foreach(RVTNG_CUSTOM_COMMAND_ARG IN LISTS RVTNG_CUSTOM_COMMAND_ARGS)
    get_filename_component(RVTNG_CUSTOM_COMMAND_ARG_NAME
      "${RVTNG_CUSTOM_COMMAND_ARG}" NAME)
    if(RVTNG_CUSTOM_COMMAND_ARG_NAME MATCHES "^verilator(_bin)?$")
      set(RVTNG_IS_VERILATOR_COMMAND ON)
    endif()
  endforeach()
  list(FIND RVTNG_CUSTOM_COMMAND_ARGS COMMENT RVTNG_COMMENT_INDEX)
  if(RVTNG_IS_VERILATOR_COMMAND AND RVTNG_COMMENT_INDEX EQUAL -1)
    _add_custom_command(${ARGV}
      COMMENT "Generating Verilator model for ${TOP_NAME}"
    )
    return()
  endif()
  _add_custom_command(${ARGV})
endfunction()

if(TRACE_FST)
  verilate(${TOP_NAME}
    SOURCES ${VERILOG_SOURCES}
    TOP_MODULE ${TOP_NAME}
    PREFIX V${TOP_NAME}
    TRACE_FST
    INCLUDE_DIRS ${RTL_DIR}
    THREADS ${THREADS}
    VERILATOR_ARGS ${RVTNG_VERILATOR_ARGS}
  )
else()
  verilate(${TOP_NAME}
    SOURCES ${VERILOG_SOURCES}
    TOP_MODULE ${TOP_NAME}
    PREFIX V${TOP_NAME}
    INCLUDE_DIRS ${RTL_DIR}
    THREADS ${THREADS}
    VERILATOR_ARGS ${RVTNG_VERILATOR_ARGS}
  )
endif()

# SPDX-License-Identifier: GPL-3.0-or-later
cmake_minimum_required(VERSION 3.28)
project(xspe LANGUAGES C)

if(NOT CMAKE_BUILD_TYPE AND NOT CMAKE_CONFIGURATION_TYPES)
    # ctil evaluates the whole description at build time: build it optimised
    set(CMAKE_BUILD_TYPE RelWithDebInfo CACHE STRING "Build type" FORCE)
endif()

set(CMAKE_C_STANDARD 99)
set(CMAKE_C_STANDARD_REQUIRED ON)
set(CMAKE_C_EXTENSIONS OFF)

enable_testing()
include(cmake/deps.cmake)

# A build is made for the system that builds it (README, docs/design.md): every C target, and
# the C the tests and scripts compile from generated code, use the host CPU's full ISA.
set(XSPE_NATIVE_CFLAGS -march=native -mtune=native CACHE STRING "C flags for the building system's CPU")
include(CheckCCompilerFlag)
list(JOIN XSPE_NATIVE_CFLAGS " " xspe_native)
check_c_compiler_flag("${xspe_native}" XSPE_NATIVE_CFLAGS_OK)
if(NOT XSPE_NATIVE_CFLAGS_OK)
    message(FATAL_ERROR "${CMAKE_C_COMPILER} does not take XSPE_NATIVE_CFLAGS (${xspe_native})")
endif()
add_compile_options(${XSPE_NATIVE_CFLAGS})
# IEEE float operations stay one rounding each: never contracted into fused multiply-adds, which
# the native ISA has (docs/float.md); the tests' own compiles of generated C say it too
add_compile_options(-ffp-contract=off)

# the C prefix of the code ctil emits (ctil --prefix; tests/prefix.cmake)
set(XSPE_PREFIX kit CACHE STRING "the C prefix of the generated code and the resolutes")
# the worker processes of ctil's plan searches in the build's own steps (CTIL_WORKERS, docs/ctil.md);
# 1 searches in ctil alone. By default one for each physical core, and at most one for each 2 GiB of
# memory: a worker of the AArch32 search grows to about 1.2 GiB
cmake_host_system_information(RESULT xspe_cores QUERY NUMBER_OF_PHYSICAL_CORES)
cmake_host_system_information(RESULT xspe_mem_mib QUERY TOTAL_PHYSICAL_MEMORY)
math(EXPR xspe_mem_workers "${xspe_mem_mib} / 2048")
if(xspe_mem_workers LESS xspe_cores)
    set(xspe_cores ${xspe_mem_workers})
endif()
if(xspe_cores LESS 1)
    set(xspe_cores 1)
endif()
set(XSPE_CTIL_WORKERS ${xspe_cores} CACHE STRING "the workers of ctil's plan searches in the build (CTIL_WORKERS)")
# the Vulkan limits: <build>/gen/vklimits.{lisp,h} (XSPE_VK_LIMITS, XSPE_VK_API, XSPE_VK_GPU)
include(cmake/vklimits.cmake)
# the Metal limits: <build>/gen/mtllimits.{lisp,h} (XSPE_MTL_LIMITS, XSPE_MTL_FAMILY, XSPE_MTL_GPU)
include(cmake/mtllimits.cmake)
# the building CPU's x86-64 features and cost model: <build>/gen/hostcpu.{lisp,h} (XSPE_X86_FEATURES)
include(cmake/hostcpu.cmake)
# the building GPU's cost model (XSPE_COST_GPU=auto), from the Vulkan device above
include(cmake/hostgpu.cmake)

# the C compiler as scripts and tests run it on generated C (-DCC=${XSPE_CC}: a list),
# with the build's headers (<build>/gen/vklimits.h)
set(XSPE_CC ${CMAKE_C_COMPILER} ${XSPE_NATIVE_CFLAGS} -I${XSPE_GEN_DIR})
# ... as one -DCC= argument: ${XSPE_CC_ARG} in add_test, "${XSPE_CC_ARG}" in set() of a list
string(REPLACE ";" "\\;" xspe_cc_escaped "${XSPE_CC}")
set(XSPE_CC_ARG "-DCC=${xspe_cc_escaped}")

# ctil (Clisp TranspILer): the build-time transpiler (Common Lisp machine description -> C99)
add_subdirectory(tools/ctil)
# Horizon's tables, made from ScarletNX and committed (remade only with XSPE_REGEN), before the binary that loads them;
include(cmake/horizon.cmake)
# the 3DS's IPC interfaces' generator (after horizon.cmake, which may have added swipcgen)
include(cmake/ctr.cmake)
# the Vita's NID table, the same way
include(cmake/vita.cmake)
include(cmake/kit.cmake)
# the MS-DOS loader XSPE.COM (XSPE_PLATFORM=dos programs run under it)
add_subdirectory(tools/dosload)
# a synthetic emuMMC for Atmosphère from a firmware's NCAs (the Switch's lle runs: docs/run.md)
add_subdirectory(tools/emummc)
set(XSPE_UCAS_DIR "" CACHE PATH "a ucas checkout, for tools/costgen and ucas differential tests")
if(XSPE_REGEN)
    add_subdirectory(tools/spvgen)
    add_subdirectory(tools/sdmgen)
    add_subdirectory(tools/gcngen)
    add_subdirectory(tools/vdgen)
    add_subdirectory(tools/vkgen)
    add_subdirectory(tools/mtlgen)
    add_subdirectory(tools/rvgen)
    add_subdirectory(tools/mxgen)
    add_subdirectory(tools/sailscaf)
    add_subdirectory(tools/mipsgen)
    add_subdirectory(tools/m68kgen)
    add_subdirectory(tools/shgen)
    add_subdirectory(tools/pdp11gen)
    add_subdirectory(tools/alphagen)
    add_subdirectory(tools/vaxgen)
    if(XSPE_UCAS_DIR)
        add_subdirectory(tools/costgen)
    endif()
endif()
# the C compiler to the C bitcode (tools/xcc): not built by default
option(XSPE_BUILD_XCC "build tools/xcc, the C compiler to the C bitcode of src/isa/cbc" OFF)
if(XSPE_BUILD_XCC)
    add_subdirectory(tools/xcc)
endif()
# the price of Vulkan commands on this machine's GPU (tools/vkcost/README.md): not built by default
option(XSPE_BUILD_VKCOST "build tools/vkcost, the Vulkan command cost harness" OFF)
if(XSPE_BUILD_VKCOST)
    add_subdirectory(tools/vkcost)
endif()
add_subdirectory(tests)

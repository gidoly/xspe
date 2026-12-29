# SPDX-License-Identifier: GPL-3.0-or-later
# xcc: C source to the C bitcode of src/isa/cbc (tools/xcc/README.md). Written in the static subset of Lisp
# (tools/xcc/src/), lowered to C by ctil, and built only with -DXSPE_BUILD_XCC=ON.
# cpumodel.lisp: the tree's CPU cost models, which -march, -mtune and -mcpu name (cpumodel.cmake, #1895)
set(SRC ${PROJECT_SOURCE_DIR})
set(OUT ${CMAKE_CURRENT_BINARY_DIR}/gen/cpumodel.h)
set(OUT_LISP ${CMAKE_CURRENT_BINARY_DIR}/gen/cpumodel.lisp)
include(${CMAKE_CURRENT_SOURCE_DIR}/cpumodel.cmake)
set(XCC_CPUMODEL_LISP ${OUT_LISP})
# targets.lisp: C targets derived from src/core/abi.lisp + src/isa/* (targets.cmake)
set(OUT ${CMAKE_CURRENT_BINARY_DIR}/gen/targets.h)
set(OUT_LISP ${CMAKE_CURRENT_BINARY_DIR}/gen/targets.lisp)
include(${CMAKE_CURRENT_SOURCE_DIR}/targets.cmake)
set(XCC_TARGETS_LISP ${OUT_LISP})
set_property(DIRECTORY APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS ${XCC_CPUMODEL_INPUTS} ${XCC_TARGETS_INPUTS}
    ${CMAKE_CURRENT_SOURCE_DIR}/cpumodel.cmake ${CMAKE_CURRENT_SOURCE_DIR}/targets.cmake
    ${PROJECT_SOURCE_DIR}/src/isa/x86/cost)

include(${CMAKE_CURRENT_SOURCE_DIR}/srcs.cmake)
# shared with tools/cbcaot (xcc_a64_dist)
set(XCC_LISP_SRCS "${xcc_lisp}" CACHE INTERNAL "Lisp sources of tools/xcc")
set(XCC_HOST_TARGET_INDEX "${XCC_HOST_TARGET_INDEX}" CACHE INTERNAL "Default host target index of tools/xcc")

# the host OS, default target index, and text room (128 MiB for large generated C such as kit.c); build-tree
# paths stay out of xcc.c (xcc_paths.c) so xcc.c and xcc_objs are identical across worktrees and shared with xcc_nodirs
if(APPLE)
    if(CMAKE_OSX_ARCHITECTURES MATCHES "^(arm64|aarch64)$"
       OR (NOT CMAKE_OSX_ARCHITECTURES AND CMAKE_SYSTEM_PROCESSOR MATCHES "^(aarch64|arm64|ARM64)$"))
        set(xcc_host_target_arg --set xcc-host-target-name=aarch64-darwin)
    else()
        set(xcc_host_target_arg --set xcc-host-target-name=x86_64-darwin)
    endif()
elseif(WIN32 OR XSPE_PLATFORM STREQUAL "win32")
    if(CMAKE_SYSTEM_PROCESSOR MATCHES "^(aarch64|arm64|ARM64)$")
        set(xcc_host_target_arg --set xcc-host-target-name=aarch64-aapcs)
    else()
        set(xcc_host_target_arg --set xcc-host-target-name=x86_64-win64)
    endif()
else()
    set(xcc_host_target_arg --set xcc-host-target=${XCC_HOST_TARGET_INDEX})
endif()
set(xcc_set ${xcc_host_target_arg}
    --set xcc-text=16777216
    --set xcc-sbuf=2097152
    --set xcc-syn=4194304
    --set xcc-tok-t=16777216
    --set xcc-nodes=11534336
    --set xcc-lists=6291456
    --set xcc-rawinit=20971520
    --set xcc-words=12582912
    --set xcc-data=33554432)
if(CMAKE_SYSTEM_NAME STREQUAL "Linux")
    list(APPEND xcc_set --set xcc-host-linux=1
        --set xcc-cxx-nodes=2097152 --set xcc-cxx-tokens=4194304 --set xcc-cxx-names=262144
        --set xcc-cxx-pool=1048576 --set xcc-cxx-x=1048576 --set xcc-cxx-lp=4194304 --set xcc-cxx-str=1048576)
elseif(APPLE)
    list(APPEND xcc_set --set xcc-host-apple=1
        --set xcc-cxx-nodes=2097152 --set xcc-cxx-tokens=4194304 --set xcc-cxx-names=262144
        --set xcc-cxx-pool=1048576 --set xcc-cxx-x=1048576 --set xcc-cxx-lp=4194304 --set xcc-cxx-str=1048576)
elseif(WIN32 OR XSPE_PLATFORM STREQUAL "win32")
    # Windows PE32+ loader rejects images whose SizeOfImage exceeds ~1920 MiB (WinError 193)
    list(APPEND xcc_set --set xcc-host-win32=1
        --set xcc-tok-t=16777216 --set xcc-words=16777216
        --set xcc-cxx-nodes=131072 --set xcc-cxx-tokens=131072 --set xcc-cxx-names=32768
        --set xcc-cxx-pool=65536 --set xcc-cxx-x=65536 --set xcc-cxx-lp=131072 --set xcc-cxx-str=65536
        --set xcc-rust-bits=131072 --set xcc-rust-tokens=131072 --set xcc-rust-pool=131072 --set xcc-rust-nodes=131072)
endif()

# with XSPE_TOOLS_CC=xcc, ctil is made by xcc through cbcaot: ctil2 lowers xcc (as tools/cbcaot does)
if(XSPE_TOOLS_CC STREQUAL "xcc")
    set(xcc_ctil ctil2)
else()
    set(xcc_ctil ctil)
endif()
set(xcc_rt ${PROJECT_SOURCE_DIR}/tools/ctil/resolute)
set(xcc_parts_n 8)
set(xcc_shared_h ${CMAKE_CURRENT_BINARY_DIR}/xcc_shared.h)
set(xcc_c_srcs)
math(EXPR xcc_parts_last "${xcc_parts_n} - 1")
foreach(_xp RANGE 0 ${xcc_parts_last})
    list(APPEND xcc_c_srcs ${CMAKE_CURRENT_BINARY_DIR}/xcc_p${_xp}.c)
endforeach()
list(GET xcc_c_srcs 0 xcc_part0)
set(XSPE_XCC_GEN_FILES ${xcc_c_srcs} ${xcc_shared_h} PARENT_SCOPE)
add_custom_command(OUTPUT ${xcc_c_srcs} ${xcc_shared_h}
    COMMAND $<TARGET_FILE:${xcc_ctil}> ${xcc_set} --emit ${xcc_part0} --emit-parts ${xcc_parts_n}
        ${xspe_ctil_cache_args} --prefix xcc ${xcc_lisp}
    DEPENDS ${xcc_ctil} ${xcc_lisp}
    COMMENT "ctil: tools/xcc (Lisp) to C (${xcc_parts_n} parts)"
    VERBATIM)
# through ccache (cmake/ccache.cmake), keep xcc's include paths inside the build tree via symlinks (as cmake/kit.cmake
# does for kit.c) so xcc_p*.c.o hit ccache across worktrees even when the build directory sits outside the source tree
set(xcc_rt_inc ${xcc_rt})
set(xcc_paths_h ${CMAKE_CURRENT_SOURCE_DIR}/xcc_paths.h)
if(xspe_ccache AND CMAKE_HOST_UNIX)
    file(CREATE_LINK ${xcc_rt} ${CMAKE_CURRENT_BINARY_DIR}/resolute SYMBOLIC)
    set(xcc_rt_inc ${CMAKE_CURRENT_BINARY_DIR}/resolute)
    file(CREATE_LINK ${CMAKE_CURRENT_SOURCE_DIR}/xcc_paths.h ${CMAKE_CURRENT_BINARY_DIR}/xcc_paths.h SYMBOLIC)
    set(xcc_paths_h ${CMAKE_CURRENT_BINARY_DIR}/xcc_paths.h)
endif()
if(WIN32 OR XSPE_PLATFORM STREQUAL "win32")
    add_library(xcc_objs OBJECT ${xcc_c_srcs} ${xcc_rt}/win32/win32.c ${xcc_rt}/unix/media.c)
    target_include_directories(xcc_objs PRIVATE ${CMAKE_CURRENT_BINARY_DIR} ${xcc_rt_inc}/common ${xcc_rt_inc}/win32 ${xcc_rt_inc}/unix)
else()
    add_library(xcc_objs OBJECT ${xcc_c_srcs} ${xcc_rt}/unix/unix.c ${xcc_rt}/unix/media.c
        ${xcc_rt}/unix/oss.c)
    target_include_directories(xcc_objs PRIVATE ${CMAKE_CURRENT_BINARY_DIR} ${xcc_rt_inc}/common ${xcc_rt_inc}/unix)
endif()
set_target_properties(xcc_objs PROPERTIES C_STANDARD 99 C_STANDARD_REQUIRED ON C_EXTENSIONS OFF)
target_compile_options(xcc_objs PRIVATE -ffp-contract=off -w)
set_source_files_properties(${xcc_c_srcs} PROPERTIES
    COMPILE_OPTIONS "-include;${xcc_paths_h}")
target_compile_definitions(xcc_objs PRIVATE CTIL_PREFIX=xcc "CTIL_ENV_PREFIX=\"XCC_\"")

add_executable(xcc $<TARGET_OBJECTS:xcc_objs> ${CMAKE_CURRENT_SOURCE_DIR}/xcc_paths.c)
set_target_properties(xcc PROPERTIES C_STANDARD 99 C_STANDARD_REQUIRED ON C_EXTENSIONS OFF)
target_compile_options(xcc PRIVATE -Wall -Wextra)
target_include_directories(xcc PRIVATE ${xcc_rt}/common)
target_compile_definitions(xcc PRIVATE CTIL_PREFIX=xcc "CTIL_ENV_PREFIX=\"XCC_\""
    "XCC_LIBC_DIR=\"${CMAKE_CURRENT_SOURCE_DIR}/libc\"")
if(CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|AMD64|amd64|aarch64|arm64|ARM64)$" AND (XSPE_PLATFORM STREQUAL "unix" OR WIN32 OR XSPE_PLATFORM STREQUAL "win32"))
    target_compile_definitions(xcc PRIVATE
        "XCC_CBCAOT=\"${CMAKE_BINARY_DIR}/tools/cbcaot/cbcaot${CMAKE_EXECUTABLE_SUFFIX}\""
        "XCC_CBCAOT_A64=\"${CMAKE_BINARY_DIR}/tools/cbcaot/cbcaot_a64${CMAKE_EXECUTABLE_SUFFIX}\"")
endif()
if(WIN32 OR XSPE_PLATFORM STREQUAL "win32")
    target_link_libraries(xcc PRIVATE ws2_32 winmm)
else()
    find_package(Threads REQUIRED)
    target_link_libraries(xcc PRIVATE m Threads::Threads)
endif()
# the stack xcc asks for at run time (host_stack_reserve) is the link's on the hosts where it cannot grow
if(MSVC)
    target_link_options(xcc PRIVATE /STACK:100663296)
elseif(WIN32 OR XSPE_PLATFORM STREQUAL "win32")
    target_link_options(xcc PRIVATE -Wl,--stack,100663296)
elseif(APPLE)
    target_link_options(xcc PRIVATE -Wl,-stack_size,0x6000000)
endif()
# the C++ front end's parser (cxx/README.md)
include(${CMAKE_CURRENT_SOURCE_DIR}/cxx/cxx.cmake)

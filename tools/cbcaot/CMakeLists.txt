# SPDX-License-Identifier: GPL-3.0-or-later
# cbcaot: a C bitcode program ahead of time (src/rec/aot.lisp): IMAGE, made by xcc --native --exe, to an ELF
# object of the cbcx86 pair's blocks. The runtime an object links with (runtime.lisp, runtime.c), lowered in
# the native memory mode (XSPE_CBC_NATIVE, CTIL_WMEM_NATIVE): cbcaot_rt with its main and the resolute, for an
# image with an entry; cbcaot_lib with the resolute and no main (CTIL_NO_MAIN), for a host program (a kit)
# that enters an image without one through its thunks. The runtime's C takes a prefix of its own, aot, so
# that a kit's own names (kit_rec_step, kit_state) and its resolute's stay apart from the runtime's. The
# object calls by SysV: x86-64 hosts with the unix resolute only. Built with tools/xcc (-DXSPE_BUILD_XCC=ON).
if(NOT CMAKE_SYSTEM_PROCESSOR MATCHES "^(x86_64|AMD64|amd64)$" OR NOT XSPE_PLATFORM STREQUAL "unix" OR WIN32)
    return()
endif()
set(cbcaot_gen ${CMAKE_CURRENT_BINARY_DIR})
configure_file(model.lisp.in ${cbcaot_gen}/model.lisp @ONLY)
# cbcaot_exe, the runtime that cbcaot --exec copies into each executable (src/rec/elfexe.lisp)
set(cbcaot_exe_path ${cbcaot_gen}/cbcaot_exe)
configure_file(exepath.lisp.in ${cbcaot_gen}/exepath.lisp @ONLY)
set(cbcaot_base ${XSPE_CORE} ${cbcaot_gen}/model.lisp ${PROJECT_SOURCE_DIR}/src/lib/package.lisp
    ${PROJECT_SOURCE_DIR}/src/lib/hosts.lisp ${PROJECT_SOURCE_DIR}/src/run/package.lisp
    ${PROJECT_SOURCE_DIR}/src/run/hosts.lisp ${XSPE_CBC})
set(cbcaot_lisp ${cbcaot_base} ${XSPE_X86} ${XSPE_ISEL_CORE} ${XSPE_ISEL_X86} ${XSPE_ISEL_CBCX86})
foreach(f package regmap)
    list(APPEND cbcaot_lisp ${PROJECT_SOURCE_DIR}/src/rec/${f}.lisp)
endforeach()
xspe_rec_auto_regmap(cbcaot_lisp "${cbcaot_gen}" cbc x86)
foreach(f hosts emit emitx86 vec space gen genx86 block lcode guest place)
    list(APPEND cbcaot_lisp ${PROJECT_SOURCE_DIR}/src/rec/${f}.lisp)
endforeach()
xspe_rec_auto_guest(cbcaot_lisp "${cbcaot_gen}" cbc x86)
foreach(f elfout elfexe aot)
    list(APPEND cbcaot_lisp ${PROJECT_SOURCE_DIR}/src/rec/${f}.lisp)
endforeach()
list(APPEND cbcaot_lisp ${cbcaot_gen}/exepath.lisp ${CMAKE_CURRENT_SOURCE_DIR}/main.lisp)
set(cbcaot_lib_lisp ${cbcaot_base} ${CMAKE_CURRENT_SOURCE_DIR}/runtime.lisp)
set(cbcaot_rt_lisp ${cbcaot_lib_lisp} ${CMAKE_CURRENT_SOURCE_DIR}/runtime-main.lisp)
# the runtime's prefix (aot.lisp names its step aot_rec_step)
set(cbcaot_prefix_cbcaot ${XSPE_PREFIX})
set(cbcaot_prefix_cbcaot_rt aot)
set(cbcaot_prefix_cbcaot_lib aot)
# with XSPE_TOOLS_CC=xcc, ctil is made by xcc through cbcaot: ctil2, the same program by the build's C compiler,
# lowers cbcaot and its runtimes (tools/ctil/CMakeLists.txt)
if(XSPE_TOOLS_CC STREQUAL "xcc")
    set(cbcaot_ctil ctil2)
else()
    set(cbcaot_ctil ctil)
endif()
foreach(t cbcaot cbcaot_rt cbcaot_lib)
    add_custom_command(OUTPUT ${cbcaot_gen}/${t}.c
        COMMAND $<TARGET_FILE:${cbcaot_ctil}> @${xspe_ctilw_rsp} --emit ${cbcaot_gen}/${t}.c ${xspe_ctil_cache_args}
            --prefix ${cbcaot_prefix_${t}} ${${t}_lisp}
        DEPENDS ${cbcaot_ctil} ${xspe_ctilw_rsp} ${${t}_lisp} ${PROJECT_SOURCE_DIR}/tools/ctil/lisp/prelude.lisp
        COMMENT "ctil: ${t} to C"
        VERBATIM)
endforeach()
add_executable(cbcaot ${cbcaot_gen}/cbcaot.c ${xspe_rt}/unix/unix.c ${xspe_rt}/unix/media.c ${xspe_rt}/unix/oss.c)
add_library(cbcaot_rt STATIC ${cbcaot_gen}/cbcaot_rt.c runtime.c ${xspe_rt}/unix/unix.c ${xspe_rt}/unix/media.c ${xspe_rt}/unix/oss.c)
add_library(cbcaot_lib STATIC ${cbcaot_gen}/cbcaot_lib.c runtime.c ${xspe_rt}/unix/unix.c ${xspe_rt}/unix/media.c ${xspe_rt}/unix/oss.c)
# The runtime of an executable that cbcaot writes (L1): the runtime of cbcaot_rt, linked here once and static, at
# 1.75 GiB (above the images, which start at 64 KiB: elfexe.lisp refuses one that reaches it; below 2 GiB, as
# the small code model of its C wants), with the link table that cbcaot --exec fills (runtime.c,
# CBCAOT_EXEC). It is linked by the build's C compiler and the system's C library when cbcaot is built; an
# executable that cbcaot writes then needs neither (the maintainer chose (c)). GNU ld's -Ttext-segment places it
add_executable(cbcaot_exe ${cbcaot_gen}/cbcaot_rt.c runtime.c ${xspe_rt}/unix/unix.c ${xspe_rt}/unix/media.c
    ${xspe_rt}/unix/oss.c)
set_target_properties(cbcaot_exe PROPERTIES RUNTIME_OUTPUT_DIRECTORY ${cbcaot_gen})
target_link_options(cbcaot_exe PRIVATE -static -no-pie -Wl,-Ttext-segment=0x70000000)
set(cbcaot_prefix_cbcaot_exe aot)
find_package(Threads REQUIRED)
foreach(t cbcaot cbcaot_rt cbcaot_lib cbcaot_exe)
    string(TOUPPER ${cbcaot_prefix_${t}} env)
    target_compile_definitions(${t} PRIVATE CTIL_PREFIX=${cbcaot_prefix_${t}} "CTIL_ENV_PREFIX=\"${env}_\"")
    target_include_directories(${t} PRIVATE ${xspe_rt}/common ${xspe_rt}/unix ${XSPE_GEN_DIR})
    target_compile_options(${t} PRIVATE ${XSPE_HOST_C_FLAGS})
    target_link_libraries(${t} PRIVATE m Threads::Threads)
endforeach()
# a program run by cbcaot_rt's main never asks host_stop_requested: SIGTERM ends it at once (unix.c)
target_compile_definitions(cbcaot_rt PRIVATE CTIL_WMEM_NATIVE=1 CTIL_NO_STOP_GRACE)
target_compile_definitions(cbcaot_lib PRIVATE CTIL_WMEM_NATIVE=1 CTIL_NO_MAIN)
target_compile_definitions(cbcaot_exe PRIVATE CTIL_WMEM_NATIVE=1 CTIL_NO_STOP_GRACE CBCAOT_EXEC)
target_include_directories(cbcaot_exe PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
target_include_directories(cbcaot_rt PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
target_include_directories(cbcaot_lib PRIVATE ${CMAKE_CURRENT_SOURCE_DIR})
# the generated C: what it does not use is normal; the runtime's host functions declared for it
set_source_files_properties(${cbcaot_gen}/cbcaot.c PROPERTIES COMPILE_OPTIONS
    "-Wno-unused-variable;-Wno-unused-label;-Wno-unused-parameter;-Wno-unused-function;-Wno-unused-but-set-variable")
set_source_files_properties(${cbcaot_gen}/cbcaot_rt.c ${cbcaot_gen}/cbcaot_lib.c PROPERTIES COMPILE_OPTIONS
    "-Wno-unused-variable;-Wno-unused-label;-Wno-unused-parameter;-Wno-unused-function;-Wno-unused-but-set-variable;-include;${CMAKE_CURRENT_SOURCE_DIR}/runtime.h")
# cbcaot_bench (not built by default): bench/*.c by the build's C compiler at -O2, gcc at -O2 and xcc + cbcaot,
# their instructions:u and outputs side by side (bench.cmake) in xcc-bench/report.{csv,md,png}
add_custom_target(cbcaot_bench
    COMMAND ${CMAKE_COMMAND} -DCC=${CMAKE_C_COMPILER} -DXCC=$<TARGET_FILE:xcc> -DCBCAOT=$<TARGET_FILE:cbcaot>
        -DRT=$<TARGET_FILE:cbcaot_rt> -DSRC=${PROJECT_SOURCE_DIR} -DOUT=${CMAKE_BINARY_DIR}/xcc-bench
        -P ${CMAKE_CURRENT_SOURCE_DIR}/bench.cmake
    DEPENDS xcc cbcaot cbcaot_rt
    COMMENT "cbcaot: bench/*.c by cc -O2, gcc -O2 and xcc + cbcaot"
    USES_TERMINAL
    VERBATIM)
add_dependencies(cbcaot cbcaot_exe)

# SPDX-License-Identifier: GPL-3.0-or-later
# hzgen.cmake: xspe_hzgen(<hzsys.h> <callers>) writes the C by which a program on Horizon makes the SVCs and sends the
# IPC requests that its files <callers> ask for (tools/horizon/hzgen.lisp). xspe_hzgen_inputs(<out> <source folder>):
# the files that ctil evaluates, in their order; xspe_hzgen_decls(<out> <source folder>): the files that declare the
# commands and constants.
function(xspe_hzgen_inputs out top)
    set(h ${top}/src/os/horizon)
    set(${out}
        ${top}/tools/isagen/core/package.lisp ${top}/tools/isagen/core/text.lisp ${top}/tools/horizon/hzpkg.lisp
        ${top}/src/os/svcdef.lisp ${h}/svcdef.lisp ${h}/gen/svc.lisp ${h}/ipc/wire.lisp ${h}/ipc/iface.lisp
        ${h}/ipc/ifaces.lisp ${top}/tools/ostrap/trapc.lisp ${top}/tools/horizon/hzgen.lisp PARENT_SCOPE)
endfunction()

function(xspe_hzgen_decls out top)
    set(h ${top}/src/os/horizon)
    set(${out} ${h}/service/sm.lisp ${h}/service/fsp.lisp ${h}/fs/files.lisp ${h}/fs/path.lisp ${h}/kernel/boot.lisp ${h}/kernel/info.lisp
        ${h}/kernel/vmem.lisp ${h}/kernel/thread.lisp
        PARENT_SCOPE)
endfunction()

function(xspe_hzgen header callers)
    xspe_hzgen_inputs(inputs ${PROJECT_SOURCE_DIR})
    xspe_hzgen_decls(decls ${PROJECT_SOURCE_DIR})
    list(JOIN inputs "|" inputs_arg)
    list(JOIN decls "," decls_set)
    list(JOIN callers "," callers_set)
    add_custom_command(OUTPUT ${header}
        COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> "-DINPUT=${inputs_arg}"
            "-DSETS=callers=${callers_set}|decls=${decls_set}" -DOUT=${header}
            -P ${PROJECT_SOURCE_DIR}/tools/isagen/buildgen.cmake
        DEPENDS ctil ${inputs} ${decls} ${callers} ${PROJECT_SOURCE_DIR}/tools/isagen/buildgen.cmake
        COMMENT "tools/horizon: Horizon's SVCs and IPC requests"
        VERBATIM)
endfunction()

# a freestanding AArch64 program that is loaded at any address: no C library, no unwind tables, and no call of an
# outline atomics helper (there is no compiler-rt). For a target with no system clang has the building system's gcc
# link, so the link is Linux's, of which nothing else is taken
function(xspe_horizon_flags cflags ldflags top lld)
    set(${cflags} --target=aarch64-none-elf -march=armv8-a -mtune=cortex-a57 -U__STDC_HOSTED__ -D__STDC_HOSTED__=0
        -Wno-builtin-macro-redefined -nostdlibinc -fPIE -fvisibility=hidden -fdirect-access-external-data -fno-stack-protector
        -fno-asynchronous-unwind-tables -fno-unwind-tables -ftls-model=local-exec -mno-outline-atomics
        -fno-math-errno -O2 -g0 -Wall -Wextra PARENT_SCOPE)
    set(${ldflags} --target=aarch64-unknown-linux-gnu -nostdlib --ld-path=${lld} -pie
        "-Wl,--no-dynamic-linker,-Bsymbolic,--build-id=none,-z,max-page-size=0x1000,-T,${top}/tools/ctil/resolute/horizon/nro.ld"
        PARENT_SCOPE)
endfunction()

# the folders that the headers of such a program are in, a kit's and the test's (tests/os/horizon/hzhost)
function(xspe_horizon_includes out top)
    set(dirs horizon console common unix screen step)
    list(TRANSFORM dirs PREPEND ${top}/tools/ctil/resolute/)
    set(${out} ${dirs} PARENT_SCOPE)
endfunction()

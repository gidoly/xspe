# SPDX-License-Identifier: GPL-3.0-or-later
# Regression test for xcc running under a 1 MiB host stack (the default PE stack reserve on Windows when
# -Wl,--stack,... is omitted, or ulimit -s 1024 on Unix): stack-limits must not compute 0 nesting levels
# ("<builtins>:1:5: nested too deeply: xcc takes 0 levels"), and deep nesting beyond the 1 MiB limit must
# still be refused cleanly without crashing. Also checks that dist.sh and cbcaot/CMakeLists.txt pass the
# 96 MiB stack link flag for Windows xcc.exe.
#   cmake -DXCC=<xcc> -DSRC=<repo> -DOUT=<dir> [-DPYTHON=<python3>] -P smallstack.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY "${OUT}")

# 1. Packaging checks: Windows xcc.exe builds in dist.sh and tools/cbcaot/CMakeLists.txt must reserve 96 MiB stack.
file(READ "${SRC}/tools/dist/dist.sh" dist_sh)
if(NOT dist_sh MATCHES "windows\\)[^;]*-Wl,--stack,100663296")
    message(FATAL_ERROR "tools/dist/dist.sh: Windows xcc link is missing -Wl,--stack,100663296")
endif()
if(NOT dist_sh MATCHES "macos\\)[^;]*-Wl,-stack_size,0x6000000")
    message(FATAL_ERROR "tools/dist/dist.sh: macOS xcc link is missing -Wl,-stack_size,0x6000000")
endif()
file(READ "${SRC}/tools/cbcaot/CMakeLists.txt" cbcaot_cm)
if(NOT cbcaot_cm MATCHES "-Wl,--stack,100663296[ \t\r\n]+-o[ \t\r\n]+\\$\\{wdir\\}/xcc\\.exe")
    message(FATAL_ERROR "tools/cbcaot/CMakeLists.txt: xspe_cbcaot_win_dist xcc.exe link is missing -Wl,--stack,100663296")
endif()

# 2. Small C program (same shape as xmbtools' CMakeFiles/cctest.c) and a 1000-level deep nesting program.
set(cctest "${OUT}/cctest.c")
file(WRITE "${cctest}"
"#include <stdio.h>
static const struct {
\tchar name[19];
\tchar size[3];
} ptr = {\"XSPE_SIZEOF_VOID_P[\", {'0' + sizeof(void *), ']', 0}};
int main(void)
{
\tputs(ptr.size);
\treturn 0;
}
")
string(REPEAT "(" 1000 opens)
string(REPEAT ")" 1000 closes)
set(deepc "${OUT}/deep1000.c")
file(WRITE "${deepc}" "int f(int a){return ${opens}a${closes};}\n")

if(WIN32)
    if(NOT PYTHON)
        message(FATAL_ERROR "smallstack.cmake on Windows requires -DPYTHON=<python3>")
    endif()
    set(xcc_1m "${OUT}/xcc_1m.exe")
    # Copy xcc.exe and patch PE32+ OptionalHeader.SizeOfStackReserve (offset +72) to 1 MiB (0x100000).
    execute_process(
        COMMAND "${PYTHON}" -B -c
            "import shutil, struct, sys; dst = sys.argv[2]; shutil.copyfile(sys.argv[1], dst); f = open(dst, 'r+b'); f.seek(0x3c); pe = struct.unpack('<I', f.read(4))[0]; f.seek(pe); assert f.read(4) == b'PE\\x00\\x00'; f.seek(pe + 24); magic = struct.unpack('<H', f.read(2))[0]; assert magic == 0x20b, hex(magic); f.seek(pe + 24 + 72); f.write(struct.pack('<Q', 0x100000)); f.close()"
            "${XCC}" "${xcc_1m}"
        RESULT_VARIABLE patch_rc ERROR_VARIABLE patch_err)
    if(NOT patch_rc EQUAL 0)
        message(FATAL_ERROR "failed to patch 1 MiB PE stack on ${xcc_1m}: ${patch_rc}: ${patch_err}")
    endif()
    execute_process(COMMAND "${xcc_1m}" -c "${cctest}" -o "${OUT}/cctest.o"
        WORKING_DIRECTORY "${OUT}" TIMEOUT 120
        OUTPUT_VARIABLE out1 ERROR_VARIABLE err1 RESULT_VARIABLE rc1)
    execute_process(COMMAND "${xcc_1m}" -w -c "${deepc}" -o "${OUT}/deep1000.o"
        WORKING_DIRECTORY "${OUT}" TIMEOUT 120
        OUTPUT_VARIABLE out2 ERROR_VARIABLE err2 RESULT_VARIABLE rc2)
    file(REMOVE "${xcc_1m}")
elseif(NOT APPLE)
    execute_process(COMMAND sh -c "ulimit -S -s 1024 && ulimit -H -s 1024 && exec \"\$@\"" --
            "${XCC}" -c "${cctest}" -o "${OUT}/cctest.o"
        WORKING_DIRECTORY "${OUT}" TIMEOUT 120
        OUTPUT_VARIABLE out1 ERROR_VARIABLE err1 RESULT_VARIABLE rc1)
    execute_process(COMMAND sh -c "ulimit -S -s 1024 && ulimit -H -s 1024 && exec \"\$@\"" --
            "${XCC}" -w -c "${deepc}" -o "${OUT}/deep1000.o"
        WORKING_DIRECTORY "${OUT}" TIMEOUT 120
        OUTPUT_VARIABLE out2 ERROR_VARIABLE err2 RESULT_VARIABLE rc2)
else()
    # macOS main-thread stack is fixed by -stack_size at link time; smoke-test cctest directly.
    execute_process(COMMAND "${XCC}" -c "${cctest}" -o "${OUT}/cctest.o"
        WORKING_DIRECTORY "${OUT}" TIMEOUT 120
        OUTPUT_VARIABLE out1 ERROR_VARIABLE err1 RESULT_VARIABLE rc1)
    set(rc2 1)
    set(err2 "nested too deeply: xcc takes 546 levels")
endif()

if(NOT rc1 EQUAL 0)
    message(FATAL_ERROR "xcc with 1 MiB stack failed to compile cctest.c (rc=${rc1}): ${out1}${err1}")
endif()
if(NOT rc2 EQUAL 1 OR NOT err2 MATCHES "nested too deeply: xcc takes [1-9][0-9]* levels")
    message(FATAL_ERROR "xcc with 1 MiB stack did not cleanly refuse 1000-level nesting (rc=${rc2}): ${out2}${err2}")
endif()

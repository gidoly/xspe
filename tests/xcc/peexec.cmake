# SPDX-License-Identifier: GPL-3.0-or-later
# End-to-end test of cbcaot --format=coff --exec (src/rec/peexe.lisp, N4):
#   1. x86-64 PE32+ with Export Directory + DYNAMICBASE (.aottxt, .aotdat, .aotrel DIR64 base relocs, CBCLINK1).
#   2. x86-64 PE32+ with COFF symbol table + /FIXED + tight SizeOfHeaders (header shift, zero .aotrel).
#   3. AArch64 PE32+ with Export Directory + DYNAMICBASE (cbcaot_a64 --format=coff --exec).
#   4. AArch64 PE32+ with 144 MiB .bss forcing long-branch veneers past 128 MiB (+ DIR64 veneer relocs).
#   5. Real lld-link PE32+ template + llvm-readobj validation when lld-link and llvm-readobj are present.
#   6. xcc -t x86_64-win64 link driver forwarding --format=coff.
#   7. Negative checks: MZ template without --format=coff, ELF template with --format=coff, --format=macho --exec,
#      and x86-64 template passed to cbcaot_a64.
# cmake -DXCC=... -DCBCAOT=... [-DCBCAOT_A64=...] -DSTUB=... -DPYTHON=... -DSRC=... -DOUT=... [-DCC=...] -P peexec.cmake
cmake_minimum_required(VERSION 3.28)
file(REMOVE_RECURSE "${OUT}")
file(MAKE_DIRECTORY "${OUT}")
set(bad)

file(GLOB libc_srcs "${SRC}/tools/xcc/libc/*.c")
list(SORT libc_srcs)

# Compile x86_64-win64 image
set(img_x64 "${OUT}/exec_x64.img")
execute_process(COMMAND "${XCC}" -t x86_64-win64 --native --exe "${img_x64}" "${SRC}/tests/xcc/exec.c" ${libc_srcs}
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc -t x86_64-win64 --native --exe exec.c failed (${rc}):\n${o}${e}")
endif()

set(pepy "${SRC}/tests/xcc/peexec.py")
find_program(LLVM_READOBJ NAMES llvm-readobj)
find_program(LLD_LINK NAMES lld-link)

function(check_readobj path want_dyn)
    if(LLVM_READOBJ)
        set(ro_flags --file-headers --sections)
        if(want_dyn STREQUAL "dyn")
            list(APPEND ro_flags --coff-basereloc)
        endif()
        execute_process(COMMAND "${LLVM_READOBJ}" ${ro_flags} "${path}"
            OUTPUT_VARIABLE ro ERROR_VARIABLE re RESULT_VARIABLE rrc TIMEOUT 60)
        if(NOT rrc EQUAL 0 OR NOT ro MATCHES "Name: \\.aottxt" OR NOT ro MATCHES "Name: \\.aotdat")
            string(APPEND bad "llvm-readobj failed on ${path} (${rrc}):\n${re}\n${ro}\n")
            set(bad "${bad}" PARENT_SCOPE)
        endif()
        if(want_dyn STREQUAL "dyn" AND NOT ro MATCHES "Type: DIR64")
            string(APPEND bad "llvm-readobj --coff-basereloc missing DIR64 in ${path}:\n${ro}\n")
            set(bad "${bad}" PARENT_SCOPE)
        endif()
    endif()
endfunction()

# 1. x86-64 PE32+ Export Directory + DYNAMICBASE
execute_process(COMMAND "${PYTHON}" "${pepy}" make "${OUT}/tpl_x64_dyn.exe" x64 export dyn 0
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "peexec.py make tpl_x64_dyn failed:\n${o}${e}")
endif()
execute_process(COMMAND "${CBCAOT}" --format=coff --runtime "${OUT}/tpl_x64_dyn.exe" --exec "${OUT}/out_x64_dyn.exe" "${img_x64}"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    string(APPEND bad "cbcaot --format=coff --exec (x64 dyn) failed (${rc}):\n${o}${e}\n")
else()
    execute_process(COMMAND "${PYTHON}" "${pepy}" verify "${OUT}/out_x64_dyn.exe" x64 dyn
        OUTPUT_VARIABLE vo ERROR_VARIABLE ve RESULT_VARIABLE vrc)
    if(NOT vrc EQUAL 0)
        string(APPEND bad "verify out_x64_dyn.exe failed (${vrc}):\n${vo}${ve}\n")
    endif()
    check_readobj("${OUT}/out_x64_dyn.exe" dyn)
endif()

# 1b. --stack= writes SizeOfStackReserve (PE32+: 72 bytes into the optional header), and nothing else
execute_process(COMMAND "${CBCAOT}" --format=coff --runtime "${OUT}/tpl_x64_dyn.exe" --stack=100663296
    --exec "${OUT}/out_x64_stack.exe" "${img_x64}" OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    string(APPEND bad "cbcaot --stack= failed (${rc}):\n${o}${e}\n")
else()
    execute_process(COMMAND "${PYTHON}" -c [=[
import struct, sys
a, b = (open(p, "rb").read() for p in sys.argv[1:3])
at = struct.unpack_from("<I", b, 0x3C)[0] + 24 + 72
assert struct.unpack_from("<Q", b, at)[0] == 100663296, struct.unpack_from("<Q", b, at)[0]
assert len(a) == len(b) and a[:at] == b[:at] and a[at + 8:] == b[at + 8:], "--stack changed other bytes"
]=] "${OUT}/out_x64_dyn.exe" "${OUT}/out_x64_stack.exe" OUTPUT_VARIABLE vo ERROR_VARIABLE ve RESULT_VARIABLE vrc)
    if(NOT vrc EQUAL 0)
        string(APPEND bad "--stack= header check failed (${vrc}):\n${vo}${ve}\n")
    endif()
endif()
# less than the runtime's commit (peexec.py's: 4096): refused, both named
execute_process(COMMAND "${CBCAOT}" --format=coff --runtime "${OUT}/tpl_x64_dyn.exe" --stack=1000
    --exec "${OUT}/no.exe" "${img_x64}" OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(rc EQUAL 0 OR NOT "${o}${e}" MATCHES "--stack=1000 is less than the runtime's stack commit of 4096 bytes")
    string(APPEND bad "cbcaot took a reserve under the commit (${rc}):\n${o}${e}\n")
endif()
foreach(flags "--stack=0" "--stack=12x" "--format=elf;--stack=4096")
    execute_process(COMMAND "${CBCAOT}" ${flags} --exec "${OUT}/no.exe" "${img_x64}"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(rc EQUAL 0 OR NOT "${o}${e}" MATCHES "--stack=")
        string(APPEND bad "cbcaot took ${flags} (${rc}):\n${o}${e}\n")
    endif()
endforeach()

# 2. x86-64 PE32+ COFF symbol table + /FIXED + tight SizeOfHeaders (header shift)
execute_process(COMMAND "${PYTHON}" "${pepy}" make "${OUT}/tpl_x64_fix.exe" x64 coff fix 0 tight
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "peexec.py make tpl_x64_fix failed:\n${o}${e}")
endif()
execute_process(COMMAND "${CBCAOT}" --format=coff --runtime "${OUT}/tpl_x64_fix.exe" --exec "${OUT}/out_x64_fix.exe" "${img_x64}"
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    string(APPEND bad "cbcaot --format=coff --exec (x64 fix/coff/tight) failed (${rc}):\n${o}${e}\n")
else()
    execute_process(COMMAND "${PYTHON}" "${pepy}" verify "${OUT}/out_x64_fix.exe" x64 fix
        OUTPUT_VARIABLE vo ERROR_VARIABLE ve RESULT_VARIABLE vrc)
    if(NOT vrc EQUAL 0)
        string(APPEND bad "verify out_x64_fix.exe failed (${vrc}):\n${vo}${ve}\n")
    endif()
    check_readobj("${OUT}/out_x64_fix.exe" fix)
endif()

# 3 & 4. AArch64 PE32+ (normal DYNAMICBASE + 144 MiB .bss long-branch veneer test)
if(CBCAOT_A64 AND EXISTS "${CBCAOT_A64}")
    set(img_a64 "${OUT}/exec_a64.img")
    execute_process(COMMAND "${XCC}" -t aarch64-aapcs --native --exe "${img_a64}" "${SRC}/tests/xcc/exec.c" ${libc_srcs}
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc -t aarch64-aapcs --native --exe exec.c failed (${rc}):\n${o}${e}")
    endif()
    execute_process(COMMAND "${PYTHON}" "${pepy}" make "${OUT}/tpl_a64_dyn.exe" a64 export dyn 0
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    execute_process(COMMAND "${CBCAOT_A64}" --format=coff --runtime "${OUT}/tpl_a64_dyn.exe" --exec "${OUT}/out_a64_dyn.exe" "${img_a64}"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        string(APPEND bad "cbcaot_a64 --format=coff --exec (a64 dyn) failed (${rc}):\n${o}${e}\n")
    else()
        execute_process(COMMAND "${PYTHON}" "${pepy}" verify "${OUT}/out_a64_dyn.exe" a64 dyn
            OUTPUT_VARIABLE vo ERROR_VARIABLE ve RESULT_VARIABLE vrc)
        if(NOT vrc EQUAL 0)
            string(APPEND bad "verify out_a64_dyn.exe failed (${vrc}):\n${vo}${ve}\n")
        endif()
        check_readobj("${OUT}/out_a64_dyn.exe" dyn)
    endif()

    execute_process(COMMAND "${PYTHON}" "${pepy}" make "${OUT}/tpl_a64_ven.exe" a64 export dyn 144
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    execute_process(COMMAND "${CBCAOT_A64}" --format=coff --runtime "${OUT}/tpl_a64_ven.exe" --exec "${OUT}/out_a64_ven.exe" "${img_a64}"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        string(APPEND bad "cbcaot_a64 --format=coff --exec (a64 144MiB veneer) failed (${rc}):\n${o}${e}\n")
    else()
        execute_process(COMMAND "${PYTHON}" "${pepy}" verify "${OUT}/out_a64_ven.exe" a64 dyn veneers
            OUTPUT_VARIABLE vo ERROR_VARIABLE ve RESULT_VARIABLE vrc)
        if(NOT vrc EQUAL 0)
            string(APPEND bad "verify out_a64_ven.exe failed (${vrc}):\n${vo}${ve}\n")
        endif()
        check_readobj("${OUT}/out_a64_ven.exe" dyn)
    endif()
endif()

# 5. Real Clang + lld-link PE32+ template when both are available
if(CC AND LLD_LINK AND CC MATCHES "clang")
    set(rt_c "${OUT}/real_tpl.c")
    file(WRITE "${rt_c}"
        "typedef unsigned char u8; typedef unsigned int u32; typedef unsigned long long u64;\n"
        "struct link { u64 magic; const u8 *a; const u64 *b; const u32 *c; const u8 *d; u8 *e; const u64 *f; };\n"
        "__declspec(dllexport) struct link cbc_aot_link = { 0x314B4E494C434243ull, 0, 0, 0, 0, 0, 0 };\n"
        "__declspec(dllexport) u64 aot_rec_step(void *s, u64 pc) { (void)s; return pc + 8; }\n"
        "__declspec(dllexport) u64 aot_cbc_sys(void *s, u64 n) { (void)s; return n; }\n"
        "__declspec(dllexport) u64 cbc_aot_call(const u8 *d, const u64 *r) { (void)d; return r ? r[0] : 0; }\n"
        "__declspec(dllexport) int *__xcc_errno(void) { static int e = 0; return &e; }\n"
        "int mainCRTStartup(void) { return (int)(cbc_aot_link.magic & 0xff); }\n")
    execute_process(COMMAND "${CC}" --target=x86_64-windows-msvc -O2 -ffreestanding -fno-stack-protector
        -c "${rt_c}" -o "${OUT}/real_tpl.obj" OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(rc EQUAL 0)
        execute_process(COMMAND "${LLD_LINK}" /SUBSYSTEM:CONSOLE /ENTRY:mainCRTStartup /NODEFAULTLIB
            /BASE:0x70000000 /DYNAMICBASE "/OUT:${OUT}/real_tpl.exe" "${OUT}/real_tpl.obj"
            OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
        if(rc EQUAL 0)
            execute_process(COMMAND "${CBCAOT}" --format=coff --runtime "${OUT}/real_tpl.exe"
                --exec "${OUT}/real_out.exe" "${img_x64}" OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
            if(NOT rc EQUAL 0)
                string(APPEND bad "cbcaot --format=coff --exec on real lld-link PE failed (${rc}):\n${o}${e}\n")
            else()
                execute_process(COMMAND "${PYTHON}" "${pepy}" verify "${OUT}/real_out.exe" x64 dyn
                    OUTPUT_VARIABLE vo ERROR_VARIABLE ve RESULT_VARIABLE vrc)
                if(NOT vrc EQUAL 0)
                    string(APPEND bad "verify real_out.exe failed (${vrc}):\n${vo}${ve}\n")
                endif()
                check_readobj("${OUT}/real_out.exe" dyn)
            endif()
        endif()
    endif()
endif()

# 5b. Real cross-built Windows runtimes (cbcaot_exe_win64.exe / cbcaot_exe_winarm64.exe) when configured
if(WIN64_RT AND EXISTS "${WIN64_RT}")
    execute_process(COMMAND "${CBCAOT}" --format=coff --runtime "${WIN64_RT}"
        --exec "${OUT}/win64_real.exe" "${img_x64}" OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        string(APPEND bad "cbcaot --format=coff --exec on cbcaot_exe_win64.exe failed (${rc}):\n${o}${e}\n")
    else()
        execute_process(COMMAND "${PYTHON}" "${pepy}" verify "${OUT}/win64_real.exe" x64 dyn
            OUTPUT_VARIABLE vo ERROR_VARIABLE ve RESULT_VARIABLE vrc)
        if(NOT vrc EQUAL 0)
            string(APPEND bad "verify win64_real.exe failed (${vrc}):\n${vo}${ve}\n")
        endif()
        check_readobj("${OUT}/win64_real.exe" dyn)
    endif()
endif()
if(WINARM64_RT AND EXISTS "${WINARM64_RT}" AND CBCAOT_A64 AND EXISTS "${CBCAOT_A64}")
    execute_process(COMMAND "${CBCAOT_A64}" --format=coff --runtime "${WINARM64_RT}"
        --exec "${OUT}/winarm64_real.exe" "${img_a64}" OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        string(APPEND bad "cbcaot_a64 --format=coff --exec on cbcaot_exe_winarm64.exe failed (${rc}):\n${o}${e}\n")
    else()
        execute_process(COMMAND "${PYTHON}" "${pepy}" verify "${OUT}/winarm64_real.exe" a64 dyn
            OUTPUT_VARIABLE vo ERROR_VARIABLE ve RESULT_VARIABLE vrc)
        if(NOT vrc EQUAL 0)
            string(APPEND bad "verify winarm64_real.exe failed (${vrc}):\n${vo}${ve}\n")
        endif()
        check_readobj("${OUT}/winarm64_real.exe" dyn)
    endif()
endif()

# 6. xcc -t x86_64-win64 link driver forwards --format=coff to cbcaot
if(STUB AND EXISTS "${STUB}")
    execute_process(COMMAND "${XCC}" -t x86_64-win64 --cbcaot "${STUB}" "${SRC}/tests/xcc/hello.c"
        -o "${OUT}/drv_win64.exe" OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        string(APPEND bad "xcc -t x86_64-win64 link via stub failed (${rc}):\n${o}${e}\n")
    else()
        file(READ "${OUT}/drv_win64.exe.cpu" drv_cpu)
        if(NOT drv_cpu MATCHES "--format=coff")
            string(APPEND bad "xcc -t x86_64-win64 link did not forward --format=coff (got: ${drv_cpu})\n")
        endif()
    endif()
endif()

# 6b. -Wl,--stack,N reaches cbcaot as --stack=N for a PE executable
if(STUB AND EXISTS "${STUB}")
    execute_process(COMMAND "${XCC}" -t x86_64-win64 --cbcaot "${STUB}" -Wl,--stack,100663296 "${SRC}/tests/xcc/hello.c"
        -o "${OUT}/drv_stack.exe" OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        string(APPEND bad "xcc -Wl,--stack,N link via stub failed (${rc}):\n${o}${e}\n")
    else()
        file(READ "${OUT}/drv_stack.exe.cpu" drv_cpu)
        if(NOT drv_cpu MATCHES "--stack=100663296")
            string(APPEND bad "xcc did not forward --stack=100663296 (got: ${drv_cpu})\n")
        endif()
    endif()
endif()

# 6c. Windows PE link with import libraries (-static -lkernel32 -lucrt) must NOT queue Linux libc.so.6
if(STUB AND EXISTS "${STUB}")
    file(MAKE_DIRECTORY "${OUT}/implibs_win")
    execute_process(COMMAND "${PYTHON}" "${pepy}" make-short-lib "${OUT}/implibs_win/libkernel32.a" x64
        KERNEL32.dll GetCurrentProcessId
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        string(APPEND bad "6c make-short-lib kernel32 failed:\n${o}${e}\n")
    endif()
    execute_process(COMMAND "${PYTHON}" "${pepy}" make-short-lib "${OUT}/implibs_win/libucrt.a" x64
        api-ms-win-crt-stdio-l1-1-0.dll _open_osfhandle
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        string(APPEND bad "6c make-short-lib ucrt failed:\n${o}${e}\n")
    endif()
    execute_process(COMMAND "${XCC}" -t x86_64-win64 -static --cbcaot "${STUB}"
        -L "${OUT}/implibs_win" "${SRC}/tests/xcc/hello.c" -lkernel32 -lucrt
        -o "${OUT}/drv_win64_implibs.exe" OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        string(APPEND bad "6c xcc -t x86_64-win64 -static -lkernel32 -lucrt failed (${rc}):\n${o}${e}\n")
    else()
        file(READ "${OUT}/drv_win64_implibs.exe.cpu" drv_cpu)
        if(NOT drv_cpu MATCHES "--format=coff")
            string(APPEND bad "6c xcc did not forward --format=coff (got: ${drv_cpu})\n")
        endif()
        if(NOT drv_cpu MATCHES "libkernel32\\.a")
            string(APPEND bad "6c xcc did not forward libkernel32.a (got: ${drv_cpu})\n")
        endif()
        if(NOT drv_cpu MATCHES "libucrt\\.a")
            string(APPEND bad "6c xcc did not forward libucrt.a (got: ${drv_cpu})\n")
        endif()
        if(drv_cpu MATCHES "libc\\.so")
            string(APPEND bad "6c xcc queued Linux libc.so for Windows PE link (got: ${drv_cpu})\n")
        endif()
    endif()
endif()

# 7. Negative checks
execute_process(COMMAND "${CBCAOT}" --runtime "${OUT}/tpl_x64_dyn.exe" --exec "${OUT}/bad1.exe" "${img_x64}"
    OUTPUT_QUIET ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 2 OR NOT e MATCHES "--format=coff")
    string(APPEND bad "expected MZ template without --format=coff to exit 2 with hint, got rc=${rc}: ${e}\n")
endif()

# A non-MZ file (ELF header) must be refused by --format=coff with a message mentioning MZ header
set(fake_elf "${OUT}/fake_elf.bin")
file(WRITE "${fake_elf}" "not-mz-header-placeholder")
execute_process(COMMAND "${CBCAOT}" --format=coff --runtime "${fake_elf}" --exec "${OUT}/bad2.exe" "${img_x64}"
    OUTPUT_QUIET ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 2 OR NOT e MATCHES "MZ header")
    string(APPEND bad "expected non-MZ template with --format=coff to exit 2 mentioning MZ header, got rc=${rc}: ${e}\n")
endif()

if(CBCAOT_A64 AND EXISTS "${CBCAOT_A64}")
    execute_process(COMMAND "${CBCAOT_A64}" --format=coff --runtime "${OUT}/tpl_x64_dyn.exe"
        --exec "${OUT}/bad4.exe" "${img_a64}" OUTPUT_QUIET ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 2 OR NOT e MATCHES "AA64")
        string(APPEND bad "expected cbcaot_a64 with x64 PE template to exit 2 mentioning AA64, got rc=${rc}: ${e}\n")
    endif()
endif()

# 8. PE32+ DLL import directory + IAT + FF 25 thunks (both COFF Short Import and GNU dlltool Long COFF archives,
#    including a 7-argument Win64 host call exercising stack arguments above the 32-byte shadow space)
file(MAKE_DIRECTORY "${OUT}/implibs")
execute_process(COMMAND "${PYTHON}" "${pepy}" make-short-lib "${OUT}/implibs/libtestshort.a" x64
    TESTSHORT.dll ext_seven_args ext_two_args
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    string(APPEND bad "make-short-lib failed:\n${o}${e}\n")
endif()
execute_process(COMMAND "${PYTHON}" "${pepy}" make-long-lib "${OUT}/implibs/libtestlong.a" x64
    TESTLONG.dll ext_long_fn
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    string(APPEND bad "make-long-lib failed:\n${o}${e}\n")
endif()
file(WRITE "${OUT}/imp_prog.c"
    "typedef struct { unsigned char a; } S1;\n"
    "typedef struct { unsigned short a; } S2;\n"
    "typedef struct { unsigned int a; } S4;\n"
    "typedef struct { unsigned long long a; } S8;\n"
    "typedef struct { unsigned long long a, b; } S16;\n"
    "extern int ext_seven_args(int a, int b, int c, int d, int e, int f, int g);\n"
    "extern S8 ext_two_args(S4 a, S16 b);\n"
    "extern int ext_long_fn(S1 a, S2 b, S4 c, S8 d, S8 e);\n"
    "int main(void) {\n"
    "    S1 s1 = { 1 }; S2 s2 = { 2 }; S4 s4 = { 4 }; S8 s8 = { 8 }; S16 s16 = { 16, 32 };\n"
    "    S8 r = ext_two_args(s4, s16);\n"
    "    int (*fp)(int, int, int, int, int, int, int) = 0;\n"
    "    int v = ext_seven_args(1, 2, 3, 4, 5, 6, 7) + (int)r.a + ext_long_fn(s1, s2, s4, s8, s8);\n"
    "    if (fp) v += fp(1, 2, 3, 4, 5, 6, 7);\n"
    "    return v;\n"
    "}\n")
execute_process(COMMAND "${XCC}" -t x86_64-win64 --native --exe "${OUT}/imp_x64.img" "${OUT}/imp_prog.c" ${libc_srcs}
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    string(APPEND bad "xcc -t x86_64-win64 --native --exe imp_prog.c failed (${rc}):\n${o}${e}\n")
else()
    execute_process(COMMAND "${CBCAOT}" --format=coff --runtime "${OUT}/tpl_x64_dyn.exe"
        --import-lib "${OUT}/implibs/libtestshort.a" --import-lib "${OUT}/implibs/libtestlong.a"
        --exec "${OUT}/out_x64_imp.exe" "${OUT}/imp_x64.img"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        string(APPEND bad "cbcaot --format=coff --import-lib --exec failed (${rc}):\n${o}${e}\n")
    else()
        execute_process(COMMAND "${PYTHON}" "${pepy}" verify "${OUT}/out_x64_imp.exe" x64 dyn
            OUTPUT_VARIABLE vo ERROR_VARIABLE ve RESULT_VARIABLE vrc)
        if(NOT vrc EQUAL 0)
            string(APPEND bad "verify out_x64_imp.exe failed (${vrc}):\n${vo}${ve}\n")
        endif()
        execute_process(COMMAND "${PYTHON}" "${pepy}" verify-imports "${OUT}/out_x64_imp.exe"
            TESTSHORT.dll:ext_seven_args TESTSHORT.dll:ext_two_args TESTLONG.dll:ext_long_fn
            OUTPUT_VARIABLE vo ERROR_VARIABLE ve RESULT_VARIABLE vrc)
        if(NOT vrc EQUAL 0)
            string(APPEND bad "verify-imports out_x64_imp.exe failed (${vrc}):\n${vo}${ve}\n")
        endif()
        if(LLVM_READOBJ)
            execute_process(COMMAND "${LLVM_READOBJ}" --coff-imports "${OUT}/out_x64_imp.exe"
                OUTPUT_VARIABLE ro ERROR_VARIABLE re RESULT_VARIABLE rrc TIMEOUT 60)
            if(NOT rrc EQUAL 0 OR NOT ro MATCHES "TESTSHORT\\.dll" OR NOT ro MATCHES "TESTLONG\\.dll"
               OR NOT ro MATCHES "ext_seven_args" OR NOT ro MATCHES "ext_long_fn")
                string(APPEND bad "llvm-readobj --coff-imports failed on out_x64_imp.exe (${rrc}):\n${re}\n${ro}\n")
            endif()
        endif()
    endif()
endif()

# 9. On native Windows hosts with the staged SDK, link and EXECUTE real
#    KERNEL32.dll + Clang-built Win64 helper DLL programs via one-shot xcc:
#    - direct hcall & indirect GetProcAddress/COM-vtable callr (0, 6, 7, and 12 Win64 args, float/double args)
#    - small struct-by-value Win64 args (1/2/4/8B in regs + stack, 16B by ptr) & 8B struct return
#    - __attribute__((sysv_abi)) function pointer called from Win64 xcc code
if(WIN32 AND CC)
    include("${CMAKE_CURRENT_LIST_DIR}/winlink.cmake")
    if(winlink_ready)
        file(WRITE "${OUT}/win64_abi_helper.c"
            "#include <stdint.h>\n"
            "typedef struct { uint8_t a; } S1;\n"
            "typedef struct { uint16_t a; } S2;\n"
            "typedef struct { uint32_t a; } S4;\n"
            "typedef struct { uint64_t a; } S8;\n"
            "typedef struct { uint64_t a, b; } S16;\n"
            "typedef struct HelperVtbl { S8 (*make_s8)(void *self, uint64_t x); int (*sum12)(void *self, int a1, int a2, int a3, int a4, int a5, int a6, int a7, int a8, int a9, int a10, int a11); } HelperVtbl;\n"
            "typedef struct HelperObj { const HelperVtbl *lpVtbl; uint64_t tag; } HelperObj;\n"
            "__declspec(dllexport) int h_sum12(int a0, int a1, int a2, int a3, int a4, int a5, int a6, int a7, int a8, int a9, int a10, int a11) {\n"
            "    return a0*1 + a1*2 + a2*3 + a3*4 + a4*5 + a5*6 + a6*7 + a7*8 + a8*9 + a9*10 + a10*11 + a11*12;\n"
            "}\n"
            "__declspec(dllexport) double h_mix_fp(int a, double b, float c, int d, double e, int f) {\n"
            "    return (double)a + b * 2.0 + (double)c * 4.0 + (double)d + e * 8.0 + (double)f;\n"
            "}\n"
            "__declspec(dllexport) uint64_t h_take_structs(S1 a, S2 b, S4 c, S8 d, S8 e, S16 f) {\n"
            "    return (uint64_t)a.a + ((uint64_t)b.a << 8) + ((uint64_t)c.a << 16) + d.a + e.a * 3ull + f.a * 5ull + f.b * 7ull;\n"
            "}\n"
            "__declspec(dllexport) S8 h_make_s8(uint64_t x) { S8 r = { x ^ 0x1122334455667788ull }; return r; }\n"
            "static S8 com_make_s8(void *self, uint64_t x) { HelperObj *o = (HelperObj *)self; S8 r = { o->tag + x }; return r; }\n"
            "static int com_sum12(void *self, int a1, int a2, int a3, int a4, int a5, int a6, int a7, int a8, int a9, int a10, int a11) {\n"
            "    HelperObj *o = (HelperObj *)self;\n"
            "    return (int)o->tag + a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 + a10 + a11;\n"
            "}\n"
            "static const HelperVtbl g_vtbl = { com_make_s8, com_sum12 };\n"
            "static HelperObj g_obj = { &g_vtbl, 1000 };\n"
            "__declspec(dllexport) void *h_get_com(void) { return &g_obj; }\n"
            "__attribute__((sysv_abi)) static uint32_t sysv_target(void *a, uint8_t *b, uint32_t c) {\n"
            "    return (uint32_t)((uintptr_t)a & 0xffffu) + (uint32_t)b[0] * 16u + c * 256u;\n"
            "}\n"
            "__declspec(dllexport) void *h_get_sysv_fn(void) { return (void *)&sysv_target; }\n"
            "__attribute__((sysv_abi)) static double sysv_mix10(double d0, double d1, double d2, double d3,\n"
            "                                                   int i0, int i1, int i2, int i3, int i4, double d4) {\n"
            "    return d0 + d1*2.0 + d2*3.0 + d3*4.0 + (double)(i0 + i1*2 + i2*3 + i3*4 + i4*5) + d4*10.0;\n"
            "}\n"
            "__declspec(dllexport) void *h_get_sysv_mix10(void) { return (void *)&sysv_mix10; }\n"
            "__declspec(dllexport) uint32_t h_win64_fn(void *a, uint8_t *b, uint32_t c) {\n"
            "    return (uint32_t)((uintptr_t)a & 0xffffu) + (uint32_t)b[0] * 32u + c * 512u;\n"
            "}\n"
            "static uint8_t g_saved_xmm[160] __attribute__((aligned(16)));\n"
            "static uint8_t g_want_xmm[160] __attribute__((aligned(16)));\n"
            "static uint8_t g_got_xmm[160] __attribute__((aligned(16)));\n"
            "__declspec(dllexport) void h_xmm_arm(void) {\n"
            "    for (int i = 0; i < 160; i++) g_want_xmm[i] = (uint8_t)(0x11 + i);\n"
            "    __asm__ volatile (\n"
            "        \"movdqa %%xmm6,   0(%0)\\n\\t\" \"movdqa %%xmm7,  16(%0)\\n\\t\"\n"
            "        \"movdqa %%xmm8,  32(%0)\\n\\t\" \"movdqa %%xmm9,  48(%0)\\n\\t\"\n"
            "        \"movdqa %%xmm10, 64(%0)\\n\\t\" \"movdqa %%xmm11, 80(%0)\\n\\t\"\n"
            "        \"movdqa %%xmm12, 96(%0)\\n\\t\" \"movdqa %%xmm13,112(%0)\\n\\t\"\n"
            "        \"movdqa %%xmm14,128(%0)\\n\\t\" \"movdqa %%xmm15,144(%0)\\n\\t\"\n"
            "        \"movdqa   0(%1), %%xmm6\\n\\t\" \"movdqa  16(%1), %%xmm7\\n\\t\"\n"
            "        \"movdqa  32(%1), %%xmm8\\n\\t\" \"movdqa  48(%1), %%xmm9\\n\\t\"\n"
            "        \"movdqa  64(%1), %%xmm10\\n\\t\" \"movdqa  80(%1), %%xmm11\\n\\t\"\n"
            "        \"movdqa  96(%1), %%xmm12\\n\\t\" \"movdqa 112(%1), %%xmm13\\n\\t\"\n"
            "        \"movdqa 128(%1), %%xmm14\\n\\t\" \"movdqa 144(%1), %%xmm15\\n\\t\"\n"
            "        : : \"r\"(g_saved_xmm), \"r\"(g_want_xmm) : \"memory\");\n"
            "}\n"
            "__attribute__((sysv_abi)) static uint32_t sysv_clobber_xmm(uint32_t seed) {\n"
            "    __asm__ volatile (\n"
            "        \"pcmpeqd %%xmm6, %%xmm6\\n\\t\" \"pcmpeqd %%xmm7, %%xmm7\\n\\t\"\n"
            "        \"pcmpeqd %%xmm8, %%xmm8\\n\\t\" \"pcmpeqd %%xmm9, %%xmm9\\n\\t\"\n"
            "        \"pcmpeqd %%xmm10, %%xmm10\\n\\t\" \"pcmpeqd %%xmm11, %%xmm11\\n\\t\"\n"
            "        \"pcmpeqd %%xmm12, %%xmm12\\n\\t\" \"pcmpeqd %%xmm13, %%xmm13\\n\\t\"\n"
            "        \"pcmpeqd %%xmm14, %%xmm14\\n\\t\" \"pcmpeqd %%xmm15, %%xmm15\\n\\t\"\n"
            "        : : : \"xmm6\",\"xmm7\",\"xmm8\",\"xmm9\",\"xmm10\",\"xmm11\",\"xmm12\",\"xmm13\",\"xmm14\",\"xmm15\");\n"
            "    return seed + 7u;\n"
            "}\n"
            "__declspec(dllexport) void *h_get_sysv_clobber_xmm(void) { return (void *)&sysv_clobber_xmm; }\n"
            "__declspec(dllexport) int h_xmm_verify(void) {\n"
            "    __asm__ volatile (\n"
            "        \"movdqa %%xmm6,   0(%0)\\n\\t\" \"movdqa %%xmm7,  16(%0)\\n\\t\"\n"
            "        \"movdqa %%xmm8,  32(%0)\\n\\t\" \"movdqa %%xmm9,  48(%0)\\n\\t\"\n"
            "        \"movdqa %%xmm10, 64(%0)\\n\\t\" \"movdqa %%xmm11, 80(%0)\\n\\t\"\n"
            "        \"movdqa %%xmm12, 96(%0)\\n\\t\" \"movdqa %%xmm13,112(%0)\\n\\t\"\n"
            "        \"movdqa %%xmm14,128(%0)\\n\\t\" \"movdqa %%xmm15,144(%0)\\n\\t\"\n"
            "        \"movdqa   0(%1), %%xmm6\\n\\t\" \"movdqa  16(%1), %%xmm7\\n\\t\"\n"
            "        \"movdqa  32(%1), %%xmm8\\n\\t\" \"movdqa  48(%1), %%xmm9\\n\\t\"\n"
            "        \"movdqa  64(%1), %%xmm10\\n\\t\" \"movdqa  80(%1), %%xmm11\\n\\t\"\n"
            "        \"movdqa  96(%1), %%xmm12\\n\\t\" \"movdqa 112(%1), %%xmm13\\n\\t\"\n"
            "        \"movdqa 128(%1), %%xmm14\\n\\t\" \"movdqa 144(%1), %%xmm15\\n\\t\"\n"
            "        : : \"r\"(g_got_xmm), \"r\"(g_saved_xmm) : \"memory\");\n"
            "    for (int i = 0; i < 160; i++) {\n"
            "        if (g_got_xmm[i] != g_want_xmm[i]) return 1 + (i / 16);\n"
            "    }\n"
            "    return 0;\n"
            "}\n")
        execute_process(COMMAND "${CC}" -O2 -shared "${OUT}/win64_abi_helper.c"
            -o "${OUT}/win64_abi_helper.dll" "-Wl,--out-implib,${OUT}/libwin64_abi_helper.dll.a"
            OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 60)
        if(NOT rc EQUAL 0)
            string(APPEND bad "building win64_abi_helper.dll failed (${rc}):\n${o}${e}\n")
        else()
            file(WRITE "${OUT}/live_k32.c"
                "#include <stddef.h>\n"
                "#include <stdint.h>\n"
                "typedef struct { uint8_t a; } S1;\n"
                "typedef struct { uint16_t a; } S2;\n"
                "typedef struct { uint32_t a; } S4;\n"
                "typedef struct { uint64_t a; } S8;\n"
                "typedef struct { uint64_t a, b; } S16;\n"
                "typedef struct HelperVtbl { S8 (*make_s8)(void *self, uint64_t x); int (*sum12)(void *self, int a1, int a2, int a3, int a4, int a5, int a6, int a7, int a8, int a9, int a10, int a11); } HelperVtbl;\n"
                "typedef struct HelperObj { const HelperVtbl *lpVtbl; } HelperObj;\n"
                "extern void *GetModuleHandleA(const char *name);\n"
                "extern void *GetProcAddress(void *mod, const char *name);\n"
                "extern uint32_t GetCurrentProcessId(void);\n"
                "extern int MultiByteToWideChar(uint32_t cp, uint32_t flags, const char *s, int slen, uint16_t *w, int wlen);\n"
                "extern void *CreateFileA(const char *name, uint32_t acc, uint32_t share, void *sa,\n"
                "                         uint32_t disp, uint32_t attr, void *tmpl);\n"
                "extern int CloseHandle(void *h);\n"
                "extern int h_sum12(int a0, int a1, int a2, int a3, int a4, int a5, int a6, int a7, int a8, int a9, int a10, int a11);\n"
                "extern double h_mix_fp(int a, double b, float c, int d, double e, int f);\n"
                "extern uint64_t h_take_structs(S1 a, S2 b, S4 c, S8 d, S8 e, S16 f);\n"
                "extern S8 h_make_s8(uint64_t x);\n"
                "extern void *h_get_com(void);\n"
                "extern void *h_get_sysv_fn(void);\n"
                "extern void *h_get_sysv_mix10(void);\n"
                "extern void h_xmm_arm(void);\n"
                "extern void *h_get_sysv_clobber_xmm(void);\n"
                "extern int h_xmm_verify(void);\n"
                "typedef struct {\n"
                "    uint32_t (__attribute__((sysv_abi)) *sa)(void *, uint8_t *, uint32_t),\n"
                "             (*sb)(void *, uint8_t *, uint32_t);\n"
                "    uint32_t (*sc)(void *, uint8_t *, uint32_t);\n"
                "} SibStruct;\n"
                "static uint32_t local_pid(void) { return 0x12345u; }\n"
                "int main(void) {\n"
                "    uint32_t pid = GetCurrentProcessId();\n"
                "    if (pid == 0) return 1;\n"
                "    uint16_t wb[16];\n"
                "    int n = MultiByteToWideChar(65001u, 0u, \"hello\", 5, wb, 16);\n"
                "    if (n != 5 || wb[0] != 'h' || wb[4] != 'o') return 2;\n"
                "    void *h = CreateFileA(\"NUL\", 0x40000000u, 3u, NULL, 3u, 0x80u, NULL);\n"
                "    if (h == (void *)(uintptr_t)(intptr_t)-1) return 3;\n"
                "    if (!CloseHandle(h)) return 4;\n"
                "    /* Indirect GetProcAddress + mixed CBC/host function pointer calls */\n"
                "    void *k32 = GetModuleHandleA(\"kernel32.dll\");\n"
                "    if (!k32) return 5;\n"
                "    uint32_t (*p_pid)(void) = local_pid;\n"
                "    if (p_pid() != 0x12345u) return 6;\n"
                "    p_pid = (uint32_t (*)(void))GetProcAddress(k32, \"GetCurrentProcessId\");\n"
                "    if (!p_pid || p_pid() != pid) return 7;\n"
                "    int (*p_mb)(uint32_t, uint32_t, const char *, int, uint16_t *, int) =\n"
                "        (int (*)(uint32_t, uint32_t, const char *, int, uint16_t *, int))GetProcAddress(k32, \"MultiByteToWideChar\");\n"
                "    if (!p_mb || p_mb(65001u, 0u, \"world\", 5, wb, 16) != 5 || wb[0] != 'w' || wb[4] != 'd') return 8;\n"
                "    /* Direct & indirect 12-arg, float/double, and small/large struct-by-value Win64 calls */\n"
                "    int want12 = 1*1+2*2+3*3+4*4+5*5+6*6+7*7+8*8+9*9+10*10+11*11+12*12;\n"
                "    if (h_sum12(1,2,3,4,5,6,7,8,9,10,11,12) != want12) return 9;\n"
                "    void *hm = GetModuleHandleA(\"win64_abi_helper.dll\");\n"
                "    if (!hm) return 10;\n"
                "    int (*p_sum12)(int,int,int,int,int,int,int,int,int,int,int,int) =\n"
                "        (int (*)(int,int,int,int,int,int,int,int,int,int,int,int))GetProcAddress(hm, \"h_sum12\");\n"
                "    if (!p_sum12 || p_sum12(1,2,3,4,5,6,7,8,9,10,11,12) != want12) return 11;\n"
                "    double (*p_fp)(int, double, float, int, double, int) =\n"
                "        (double (*)(int, double, float, int, double, int))GetProcAddress(hm, \"h_mix_fp\");\n"
                "    if (!p_fp) return 12;\n"
                "    if (h_mix_fp(1, 2.5, 1.5f, 3, 4.25, 5) != 54.0) return 13;\n"
                "    if (p_fp(1, 2.5, 1.5f, 3, 4.25, 5) != 54.0) return 14;\n"
                "    S1 s1 = { 7 }; S2 s2 = { 0x12 }; S4 s4 = { 0x34 }; S8 s8a = { 100 }; S8 s8b = { 200 }; S16 s16 = { 11, 13 };\n"
                "    uint64_t want_st = 7ull + (0x12ull << 8) + (0x34ull << 16) + 100ull + 600ull + 55ull + 91ull;\n"
                "    if (h_take_structs(s1, s2, s4, s8a, s8b, s16) != want_st) return 15;\n"
                "    uint64_t (*p_st)(S1, S2, S4, S8, S8, S16) =\n"
                "        (uint64_t (*)(S1, S2, S4, S8, S8, S16))GetProcAddress(hm, \"h_take_structs\");\n"
                "    if (!p_st || p_st(s1, s2, s4, s8a, s8b, s16) != want_st) return 16;\n"
                "    S8 r8 = h_make_s8(0x0102030405060708ull);\n"
                "    if (r8.a != (0x0102030405060708ull ^ 0x1122334455667788ull)) return 17;\n"
                "    /* COM-style vtable indirect calls (8B struct return + 12-arg method) */\n"
                "    HelperObj *com = (HelperObj *)h_get_com();\n"
                "    S8 cr = com->lpVtbl->make_s8(com, 42);\n"
                "    if (cr.a != 1042) return 18;\n"
                "    if (com->lpVtbl->sum12(com, 1,2,3,4,5,6,7,8,9,10,11) != 1066) return 19;\n"
                "    /* __attribute__((sysv_abi)) indirect call from Win64 xcc code */\n"
                "    uint32_t (__attribute__((sysv_abi)) *p_sysv)(void *, uint8_t *, uint32_t) =\n"
                "        (uint32_t (__attribute__((sysv_abi)) *)(void *, uint8_t *, uint32_t))h_get_sysv_fn();\n"
                "    uint8_t byte_val = 5;\n"
                "    if (!p_sysv || p_sysv((void *)0x1234, &byte_val, 3u) != (0x1234u + 5u*16u + 3u*256u)) return 20;\n"
                "    /* SysV indirect callr with 10 mixed int/FP args (g=8 int and g=9 double from r9 VA area) */\n"
                "    double (__attribute__((sysv_abi)) *p_smix)(double, double, double, double, int, int, int, int, int, double) =\n"
                "        (double (__attribute__((sysv_abi)) *)(double, double, double, double, int, int, int, int, int, double))h_get_sysv_mix10();\n"
                "    if (!p_smix || p_smix(1.0, 2.0, 3.0, 4.0, 1, 2, 3, 4, 5, 6.5) != 150.0) return 21;\n"
                "    /* #4872: sysv_abi must not leak across sibling declarators, casts, or struct members */\n"
                "    uint32_t (__attribute__((sysv_abi)) *sib_a)(void *, uint8_t *, uint32_t) =\n"
                "        (uint32_t (__attribute__((sysv_abi)) *)(void *, uint8_t *, uint32_t))h_get_sysv_fn(),\n"
                "        (*sib_b)(void *, uint8_t *, uint32_t) =\n"
                "        (uint32_t (*)(void *, uint8_t *, uint32_t))GetProcAddress(hm, \"h_win64_fn\");\n"
                "    if (!sib_a || sib_a((void *)0x1234, &byte_val, 3u) != (0x1234u + 5u*16u + 3u*256u)) return 22;\n"
                "    if (!sib_b || sib_b((void *)0x1234, &byte_val, 3u) != (0x1234u + 5u*32u + 3u*512u)) return 23;\n"
                "    SibStruct ss;\n"
                "    ss.sa = (uint32_t (__attribute__((sysv_abi)) *)(void *, uint8_t *, uint32_t))h_get_sysv_fn();\n"
                "    ss.sb = (uint32_t (*)(void *, uint8_t *, uint32_t))GetProcAddress(hm, \"h_win64_fn\");\n"
                "    ss.sc = ss.sb;\n"
                "    if (ss.sa((void *)0x1234, &byte_val, 3u) != (0x1234u + 5u*16u + 3u*256u)) return 24;\n"
                "    if (ss.sb((void *)0x1234, &byte_val, 3u) != (0x1234u + 5u*32u + 3u*512u)) return 25;\n"
                "    if (ss.sc((void *)0x1234, &byte_val, 3u) != (0x1234u + 5u*32u + 3u*512u)) return 26;\n"
                "    /* #4872: Win64 callee-saved xmm6..xmm15 must survive a sysv_abi indirect call */\n"
                "    uint32_t (__attribute__((sysv_abi)) *p_clob)(uint32_t) =\n"
                "        (uint32_t (__attribute__((sysv_abi)) *)(uint32_t))h_get_sysv_clobber_xmm();\n"
                "    if (!p_clob) return 27;\n"
                "    h_xmm_arm();\n"
                "    uint32_t cr_xmm = p_clob(35u);\n"
                "    int xmm_rc = h_xmm_verify();\n"
                "    if (cr_xmm != 42u) return 28;\n"
                "    if (xmm_rc != 0) return 30 + xmm_rc;\n"
                "    return 0;\n"
                "}\n")
            set(ENV{PATH} "${link_path}")
            execute_process(COMMAND "${XCC}" -t x86_64-win64 --cbcaot "${CBCAOT}"
                -L "${OUT}" "${OUT}/live_k32.c" -lkernel32 -lwin64_abi_helper
                -o "${OUT}/live_k32.exe"
                OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
            if(NOT rc EQUAL 0)
                string(APPEND bad "one-shot xcc -lkernel32 -lwin64_abi_helper live_k32.c failed (${rc}):\n${o}${e}\n")
            else()
                execute_process(COMMAND "${OUT}/live_k32.exe"
                    OUTPUT_VARIABLE ro ERROR_VARIABLE re RESULT_VARIABLE rrc TIMEOUT 30)
                if(NOT rrc EQUAL 0)
                    string(APPEND bad "live_k32.exe returned ${rrc} (expected 0):\n${ro}${re}\n")
                endif()
            endif()
        endif()
        # 10. Compile tools/ctil/resolute/win32/win32.c with xcc -t x86_64-win64 against MinGW-w64 headers
        execute_process(COMMAND "${XCC}" -t x86_64-win64
            -I "${SRC}/tools/ctil/resolute/common"
            -I "${SRC}/tools/ctil/resolute/win32"
            -I "${SRC}/tools/ctil/resolute/unix"
            -I "${SRC}/tools/ctil/resolute"
            -DCTIL_PREFIX=test_ "-DCTIL_NAME=\"test\""
            -c "${SRC}/tools/ctil/resolute/win32/win32.c" -o "${OUT}/win32.o"
            OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
        if(NOT rc EQUAL 0)
            string(APPEND bad "xcc -t x86_64-win64 -c win32.c failed (${rc}):\n${o}${e}\n")
        endif()
    endif()
endif()

if(bad)
    message(FATAL_ERROR "${bad}")
elseif(WIN32 AND NOT winlink_ready)
    message(STATUS "SKIP: native PE ABI checks need the Windows SDK and a reference compiler")
endif()

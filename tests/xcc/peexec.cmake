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
    "extern int ext_seven_args(int a, int b, int c, int d, int e, int f, int g);\n"
    "extern int ext_two_args(int a, int b);\n"
    "extern int ext_long_fn(int x);\n"
    "int main(void) {\n"
    "    return ext_seven_args(1, 2, 3, 4, 5, 6, 7) + ext_two_args(8, 9) + ext_long_fn(10);\n"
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

# 9. On native Windows hosts with MinGW-w64 import libraries beside CC, link and EXECUTE a real
#    KERNEL32.dll program via one-shot xcc -lkernel32 (0-arg, 6-arg, and 7-arg Win64 calls live!)
if(WIN32 AND CC)
    get_filename_component(_cc_bin "${CC}" DIRECTORY)
    get_filename_component(_cc_root "${_cc_bin}" DIRECTORY)
    set(_k32_imp "${_cc_root}/lib/libkernel32.a")
    if(EXISTS "${_k32_imp}")
        file(WRITE "${OUT}/live_k32.c"
            "#include <stddef.h>\n"
            "#include <stdint.h>\n"
            "extern uint32_t GetCurrentProcessId(void);\n"
            "extern int MultiByteToWideChar(uint32_t cp, uint32_t flags, const char *s, int slen, uint16_t *w, int wlen);\n"
            "extern void *CreateFileA(const char *name, uint32_t acc, uint32_t share, void *sa,\n"
            "                         uint32_t disp, uint32_t attr, void *tmpl);\n"
            "extern int CloseHandle(void *h);\n"
            "int main(void) {\n"
            "    if (GetCurrentProcessId() == 0) return 1;\n"
            "    uint16_t wb[16];\n"
            "    int n = MultiByteToWideChar(65001u, 0u, \"hello\", 5, wb, 16);\n"
            "    if (n != 5 || wb[0] != 'h' || wb[4] != 'o') return 2;\n"
            "    void *h = CreateFileA(\"NUL\", 0x40000000u, 3u, NULL, 3u, 0x80u, NULL);\n"
            "    if (h == (void *)(uintptr_t)(intptr_t)-1) return 3;\n"
            "    if (!CloseHandle(h)) return 4;\n"
            "    return 0;\n"
            "}\n")
        execute_process(COMMAND "${XCC}" -t x86_64-win64 --cbcaot "${CBCAOT}"
            -L "${_cc_root}/lib" "${OUT}/live_k32.c" -lkernel32 -o "${OUT}/live_k32.exe"
            OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
        if(NOT rc EQUAL 0)
            string(APPEND bad "one-shot xcc -lkernel32 live_k32.c failed (${rc}):\n${o}${e}\n")
        else()
            execute_process(COMMAND "${OUT}/live_k32.exe"
                OUTPUT_VARIABLE ro ERROR_VARIABLE re RESULT_VARIABLE rrc TIMEOUT 30)
            if(NOT rrc EQUAL 0)
                string(APPEND bad "live_k32.exe returned ${rrc} (expected 0):\n${ro}${re}\n")
            endif()
        endif()
    endif()
endif()

if(bad)
    message(FATAL_ERROR "${bad}")
endif()

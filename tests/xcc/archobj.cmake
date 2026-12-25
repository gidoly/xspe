# SPDX-License-Identifier: GPL-3.0-or-later
# Generic cross-architecture cbcaot ELF object verification test:
#   cmake -DXCC=... -DCBCAOT=... -DSRC=... -DOUT=... -DTARGET=<xcc-target>
#         -DIDENT=<hex12> -DETYPE=<hex4> -DEMACHINE=<hex4> [-DEXTRA_XCC=...] -P archobj.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY "${OUT}")
set(lib)
foreach(f start.c sys.c malloc.c)
    list(APPEND lib "${SRC}/tools/xcc/libc/${f}")
endforeach()
set(img "${OUT}/obj.exe")
set(obj "${OUT}/obj.o")
set(xcc_args --native --exe "${img}")
if(DEFINED XCC_TARGET AND NOT XCC_TARGET STREQUAL "")
    list(PREPEND xcc_args -t "${XCC_TARGET}")
endif()
execute_process(COMMAND "${XCC}" ${xcc_args} "${SRC}/tests/xcc/exe.c" ${lib}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc ${xcc_args} failed (${rc}):\n${out}${err}")
endif()
execute_process(COMMAND "${CBCAOT}" "${img}"
    OUTPUT_FILE "${obj}" ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "${CBCAOT} failed (${rc}):\n${err}")
endif()
file(SIZE "${obj}" sz)
if(sz LESS 52)
    message(FATAL_ERROR "${CBCAOT} produced a truncated object (${sz} bytes)")
endif()
file(READ "${obj}" hdr LIMIT 52 HEX)
string(SUBSTRING "${hdr}" 0 12 ident)
string(SUBSTRING "${hdr}" 32 4 etype)
string(SUBSTRING "${hdr}" 36 4 emachine)
set(bad)
if(NOT ident STREQUAL "${IDENT}")
    string(APPEND bad "e_ident is ${ident}, expected ${IDENT}\n")
endif()
if(NOT etype STREQUAL "${ETYPE}")
    string(APPEND bad "e_type is ${etype}, expected ${ETYPE} (ET_REL)\n")
endif()
if(NOT emachine STREQUAL "${EMACHINE}")
    string(APPEND bad "e_machine is ${emachine}, expected ${EMACHINE}\n")
endif()
file(STRINGS "${obj}" syms REGEX "cbc_aot_(text|table|image|desc|fns)")
foreach(sym cbc_aot_text cbc_aot_table cbc_aot_image cbc_aot_desc cbc_aot_fns)
    if(NOT "${syms}" MATCHES "${sym}")
        string(APPEND bad "missing symbol ${sym} in ${obj}\n")
    endif()
endforeach()
if(bad)
    message(FATAL_ERROR "${CBCAOT} ELF object check failed:\n${bad}")
endif()
# On 32-bit i386: verify 32-bit int, 32-bit ptr ('W'), 64-bit EDX:EAX ('i') returns, 0-arg call, and 64-bit ('q')
# stack arguments compile cleanly while floating-point host calls and FP thunks refuse by name
if(DEFINED XCC_TARGET AND XCC_TARGET STREQUAL "i386-sysv")
    file(WRITE "${OUT}/hcall_ok.c"
        "extern void host_void0(void);\n"
        "extern int host_puts(const char *s);\n"
        "extern void *host_ptr(int n);\n"
        "extern long long host_i64(int n);\n"
        "extern int host_iqi(int a, long long b, int c);\n"
        "int main(void) { host_void0(); return host_puts(\"hi\") + (host_ptr(4) != 0) + (int)(host_i64(1) >> 32) + host_iqi(1, 0x1122334455667788ll, 3); }\n")
    execute_process(COMMAND "${XCC}" -t "${XCC_TARGET}" --native --exe "${OUT}/hcall_ok.exe" "${OUT}/hcall_ok.c" ${lib}
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc hcall_ok.c failed (${rc}):\n${o}${e}")
    endif()
    execute_process(COMMAND "${CBCAOT}" "${OUT}/hcall_ok.exe"
        OUTPUT_FILE "${OUT}/hcall_ok.o" ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "${CBCAOT} unexpectedly refused integer/ptr/i64 hcall (${rc}):\n${e}")
    endif()
    function(check_i386_refuse tag sym code extra_lib)
        file(WRITE "${OUT}/${tag}.c" "${code}\n")
        execute_process(COMMAND "${XCC}" -t "${XCC_TARGET}" --native --exe "${OUT}/${tag}.exe" "${OUT}/${tag}.c" ${extra_lib}
            OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
        if(NOT rc EQUAL 0)
            message(FATAL_ERROR "xcc ${tag}.c failed (${rc}):\n${o}${e}")
        endif()
        execute_process(COMMAND "${CBCAOT}" "${OUT}/${tag}.exe"
            OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
        if(rc EQUAL 0 OR NOT "${o}${e}" MATCHES "${sym}")
            message(FATAL_ERROR "${CBCAOT} failed to refuse ${tag} by name (rc=${rc}):\n${o}${e}")
        endif()
    endfunction()
    check_i386_refuse(fp_arg host_fp_arg "extern int host_fp_arg(double x); int main(void) { return host_fp_arg(1.5); }" "${lib}")
    check_i386_refuse(fp_ret host_fp_ret "extern double host_fp_ret(int x); int main(void) { return (int)host_fp_ret(1); }" "${lib}")
    check_i386_refuse(f32_ret host_f32_ret "extern float host_f32_ret(int x); int main(void) { return (int)host_f32_ret(1); }" "${lib}")
    check_i386_refuse(fp_thunk exp_fp_thunk "double exp_fp_thunk(double x) { return x + 1.0; }" "")
    file(WRITE "${OUT}/i386_atomics.c"
        "static unsigned char a8; static unsigned short a16; static unsigned int a32;\n"
        "int main(void) {\n"
        "  unsigned char e8 = 0; unsigned short e16 = 0; unsigned int e32 = 0;\n"
        "  __atomic_compare_exchange_n(&a8, &e8, 1, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST);\n"
        "  __atomic_compare_exchange_n(&a16, &e16, 2, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST);\n"
        "  __atomic_compare_exchange_n(&a32, &e32, 3, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST);\n"
        "  return (int)(__atomic_fetch_add(&a8, 1, __ATOMIC_SEQ_CST) + __atomic_fetch_and(&a16, 3, __ATOMIC_SEQ_CST) +\n"
        "               __atomic_fetch_xor(&a32, 5, __ATOMIC_SEQ_CST) + __atomic_exchange_n(&a32, 7, __ATOMIC_SEQ_CST));\n"
        "}\n")
    execute_process(COMMAND "${XCC}" -t "${XCC_TARGET}" --native --exe "${OUT}/i386_atomics.exe" "${OUT}/i386_atomics.c" ${lib}
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc i386_atomics.c failed (${rc}):\n${o}${e}")
    endif()
    execute_process(COMMAND "${CBCAOT}" "${OUT}/i386_atomics.exe"
        OUTPUT_FILE "${OUT}/i386_atomics.o" ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "${CBCAOT} failed on i386 1/2/4-byte atomics (${rc}):\n${e}")
    endif()
    check_i386_refuse(atomic_u64 "unsupported atomic opcode" "static unsigned long long g_a; int main(void) { return (int)__atomic_fetch_add(&g_a, 1, __ATOMIC_SEQ_CST); }" "${lib}")
endif()

# SPDX-License-Identifier: GPL-3.0-or-later
# cbcaot_ppc64 end-to-end smoke test: xcc --native --exe lowers a C program to a CBC image,
# cbcaot_ppc64 translates it to an ELF64 big-endian PowerPC64 object (zero cbcppc pair file; derived from
# src/isa/ppc DEFPPU + src/isel/guest-cbc.lisp + host-neutral src/rec/aot.lisp), and this
# script checks the ELF64 header (ET_REL, ELFDATA2MSB, EM_PPC64=21) and the presence of the AOT symbols.
# cmake -DXCC=... -DCBCAOT_PPC64=... -DSRC=<source tree> -DOUT=<dir> -P ppc64obj.cmake
cmake_minimum_required(VERSION 3.28)
file(MAKE_DIRECTORY "${OUT}")
set(lib)
foreach(f start.c sys.c malloc.c)
    list(APPEND lib "${SRC}/tools/xcc/libc/${f}")
endforeach()
set(img "${OUT}/ppc64obj.exe")
set(obj "${OUT}/ppc64obj.o")
execute_process(COMMAND "${XCC}" --native --exe "${img}" "${SRC}/tests/xcc/exe.c" ${lib}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc --native --exe failed (${rc}):\n${out}${err}")
endif()
execute_process(COMMAND "${CBCAOT_PPC64}" "${img}"
    OUTPUT_FILE "${obj}" ERROR_VARIABLE err RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot_ppc64 failed (${rc}):\n${err}")
endif()
file(SIZE "${obj}" sz)
if(sz LESS 64)
    message(FATAL_ERROR "cbcaot_ppc64 produced a truncated object (${sz} bytes)")
endif()
file(READ "${obj}" hdr LIMIT 64 HEX)
string(SUBSTRING "${hdr}" 0 12 ident)
string(SUBSTRING "${hdr}" 32 4 etype)
string(SUBSTRING "${hdr}" 36 4 emachine)
set(bad)
if(NOT ident STREQUAL "7f454c460202")
    string(APPEND bad "e_ident is ${ident}, expected 7f454c460202 (ELF64 big-endian)\n")
endif()
if(NOT etype STREQUAL "0001")
    string(APPEND bad "e_type is ${etype}, expected 0001 (ET_REL)\n")
endif()
if(NOT emachine STREQUAL "0015")
    string(APPEND bad "e_machine is ${emachine}, expected 0015 (EM_PPC64 = 21)\n")
endif()
file(STRINGS "${obj}" syms REGEX "cbc_aot_(text|table|image|desc|fns)")
foreach(sym cbc_aot_text cbc_aot_table cbc_aot_image cbc_aot_desc cbc_aot_fns)
    if(NOT "${syms}" MATCHES "${sym}")
        string(APPEND bad "missing symbol ${sym} in ${obj}\n")
    endif()
endforeach()
if(bad)
    message(FATAL_ERROR "cbcaot_ppc64 ELF64 check failed:\n${bad}")
endif()
# Verify PPC64 unified param-slot hcall compiles, while reg-overflow hcalls, BE host objects, and ELFv1 thunks refuse by name
file(WRITE "${OUT}/ppc_hcall_ok.c"
    "extern int host_di(double x, int y);\nint main(void) { return host_di(1.5, 42); }\n")
execute_process(COMMAND "${XCC}" --native --exe "${OUT}/ppc_hcall_ok.exe" "${OUT}/ppc_hcall_ok.c" ${lib}
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc ppc_hcall_ok.c failed (${rc}):\n${o}${e}")
endif()
execute_process(COMMAND "${CBCAOT_PPC64}" "${OUT}/ppc_hcall_ok.exe"
    OUTPUT_FILE "${OUT}/ppc_hcall_ok.o" ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot_ppc64 unexpectedly refused host_di (${rc}):\n${e}")
endif()
function(check_ppc_refuse tag sym code extra_lib)
    file(WRITE "${OUT}/${tag}.c" "${code}\n")
    execute_process(COMMAND "${XCC}" --native --exe "${OUT}/${tag}.exe" "${OUT}/${tag}.c" ${extra_lib}
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "xcc ${tag}.c failed (${rc}):\n${o}${e}")
    endif()
    execute_process(COMMAND "${CBCAOT_PPC64}" "${OUT}/${tag}.exe"
        OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
    if(rc EQUAL 0 OR NOT "${o}${e}" MATCHES "${sym}")
        message(FATAL_ERROR "cbcaot_ppc64 failed to refuse ${tag} by name (rc=${rc}):\n${o}${e}")
    endif()
endfunction()
check_ppc_refuse(ppc_over9 host_over9
    "extern int host_over9(int a,int b,int c,int d,int e,int f,int g,int h,int i); int main(void) { return host_over9(1,2,3,4,5,6,7,8,9); }" "${lib}")
check_ppc_refuse(ppc_fp_slot_over host_d8i
    "extern int host_d8i(double a,double b,double c,double d,double e,double f,double g,double h,int i); int main(void) { return host_d8i(1,2,3,4,5,6,7,8,9); }" "${lib}")
check_ppc_refuse(ppc_be_obj host_be_var
    "extern int host_be_var; int main(void) { return host_be_var; }" "${lib}")
check_ppc_refuse(ppc_elfv1_thunk exp_elfv1_fn
    "int exp_elfv1_fn(int x) { return x + 1; }" "")
# Verify PPC64 BE native LE byte-swapped 1/2/4/8-byte atomics compile cleanly
file(WRITE "${OUT}/ppc_atomics.c"
    "static unsigned char a8; static unsigned short a16; static unsigned int a32; static unsigned long long a64;\n"
    "int main(void) {\n"
    "  unsigned char e8 = 0; unsigned short e16 = 0; unsigned int e32 = 0; unsigned long long e64 = 0;\n"
    "  __atomic_compare_exchange_n(&a8, &e8, 1, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST);\n"
    "  __atomic_compare_exchange_n(&a16, &e16, 2, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST);\n"
    "  __atomic_compare_exchange_n(&a32, &e32, 3, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST);\n"
    "  __atomic_compare_exchange_n(&a64, &e64, 4, 0, __ATOMIC_SEQ_CST, __ATOMIC_SEQ_CST);\n"
    "  return (int)(__atomic_fetch_add(&a8, 1, __ATOMIC_SEQ_CST) + __atomic_fetch_add(&a16, 1, __ATOMIC_SEQ_CST) +\n"
    "               __atomic_fetch_and(&a32, 3, __ATOMIC_SEQ_CST) + __atomic_fetch_add(&a64, 1, __ATOMIC_SEQ_CST));\n"
    "}\n")
execute_process(COMMAND "${XCC}" --native --exe "${OUT}/ppc_atomics.exe" "${OUT}/ppc_atomics.c" ${lib}
    OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "xcc ppc_atomics.c failed (${rc}):\n${o}${e}")
endif()
execute_process(COMMAND "${CBCAOT_PPC64}" "${OUT}/ppc_atomics.exe"
    OUTPUT_FILE "${OUT}/ppc_atomics.o" ERROR_VARIABLE e RESULT_VARIABLE rc TIMEOUT 120)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "cbcaot_ppc64 failed on PPC64 1/2/4/8-byte LE atomics (${rc}):\n${e}")
endif()

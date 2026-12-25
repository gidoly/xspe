# SPDX-License-Identifier: GPL-3.0-or-later
# Probe whether the C compiler lowers cross-TU extern __thread struct-array
# accesses correctly on Windows PE/COFF at -O2 (cmake/kit.cmake, --emit-parts).
#
# Some MinGW-w64 GCC builds miscompile an extern __thread array-member address
# taken in another translation unit at -O1/-O2/-O3, emitting a plain .refptr
# relocation into the .tls$ template image instead of a per-thread @secrel32
# lookup. Writes through the pointer then miss the current thread's TLS block.
#
# xspe_check_win_extern_tls(OUT_OK OUT_REASON):
#   - Cross-compiling with GNU/MinGW cannot execute try_run: returns FALSE
#     conservatively without failing configure so kit.cmake enables CTIL_TLS_BY_CALL=1.
#   - Native builds compile and run a 2-TU C program at -O2 (no version checks).
#     Returns TRUE iff the 2-TU program compiles and exits 0.
function(xspe_check_win_extern_tls out_ok out_reason)
    if(CMAKE_CROSSCOMPILING)
        if(CMAKE_C_COMPILER_ID STREQUAL "GNU")
            set(${out_ok} FALSE PARENT_SCOPE)
            set(${out_reason}
                "cross-compiling for Windows with GNU/MinGW cannot run the 2-TU extern __thread probe; enabling CTIL_TLS_BY_CALL=1 conservatively"
                PARENT_SCOPE)
        else()
            set(${out_ok} TRUE PARENT_SCOPE)
            set(${out_reason} "" PARENT_SCOPE)
        endif()
        return()
    endif()

    set(_probe_dir "${CMAKE_BINARY_DIR}/CMakeFiles/xspe_tls_probe")
    set(_tu0 "${_probe_dir}/tu0.c")
    set(_tu1 "${_probe_dir}/tu1.c")
    file(MAKE_DIRECTORY "${_probe_dir}")

    file(WRITE "${_tu0}"
"#ifdef _MSC_VER
#define XSPE_PROBE_TLS __declspec(thread)
#else
#define XSPE_PROBE_TLS __thread
#endif

XSPE_PROBE_TLS struct { unsigned char a[16]; } xspe_tls_probe;

extern void xspe_tls_probe_write(int i, unsigned char v);

int main(void) {
    xspe_tls_probe.a[0] = 0;
    xspe_tls_probe_write(0, 0x5A);
    return xspe_tls_probe.a[0] == 0x5A ? 0 : 1;
}
")

    file(WRITE "${_tu1}"
"#ifdef _MSC_VER
#define XSPE_PROBE_TLS __declspec(thread)
#else
#define XSPE_PROBE_TLS __thread
#endif

extern XSPE_PROBE_TLS struct { unsigned char a[16]; } xspe_tls_probe;

#if defined(__GNUC__) || defined(__clang__)
__attribute__((noinline))
#elif defined(_MSC_VER)
__declspec(noinline)
#endif
void xspe_tls_probe_write(int i, unsigned char v) {
    unsigned char *p = xspe_tls_probe.a;
    p[i] = v;
}
")

    if(MSVC)
        set(_opt_flag "/O2")
    else()
        set(_opt_flag "-O2")
    endif()

    set(_saved_tc_type "${CMAKE_TRY_COMPILE_TARGET_TYPE}")
    set(CMAKE_TRY_COMPILE_TARGET_TYPE EXECUTABLE)
    try_run(XSPE_WIN_EXTERN_TLS_RUN XSPE_WIN_EXTERN_TLS_COMPILED
        SOURCES "${_tu0}" "${_tu1}"
        COMPILE_DEFINITIONS "${_opt_flag}"
        COMPILE_OUTPUT_VARIABLE _probe_compile_out
        RUN_OUTPUT_VARIABLE _probe_run_out)
    if(_saved_tc_type)
        set(CMAKE_TRY_COMPILE_TARGET_TYPE "${_saved_tc_type}")
    else()
        unset(CMAKE_TRY_COMPILE_TARGET_TYPE)
    endif()

    if(NOT XSPE_WIN_EXTERN_TLS_COMPILED)
        set(${out_ok} FALSE PARENT_SCOPE)
        set(${out_reason}
            "2-TU extern __thread probe failed to compile/link; enabling CTIL_TLS_BY_CALL=1"
            PARENT_SCOPE)
    elseif(NOT XSPE_WIN_EXTERN_TLS_RUN EQUAL 0)
        set(${out_ok} FALSE PARENT_SCOPE)
        set(${out_reason}
            "2-TU extern __thread array-address probe failed (exit ${XSPE_WIN_EXTERN_TLS_RUN}); compiler miscompiles cross-TU PE/COFF TLS addresses, enabling CTIL_TLS_BY_CALL=1"
            PARENT_SCOPE)
    else()
        set(${out_ok} TRUE PARENT_SCOPE)
        set(${out_reason} "" PARENT_SCOPE)
    endif()
endfunction()

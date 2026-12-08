# SPDX-License-Identifier: GPL-3.0-or-later
# gamerun_nx_dump: a real NSP or XCI read in place against its extraction (dumpchk.lisp), lowered to C on the
# unix resolute and run: each ExeFS and RomFS file said with whether it is the same. Not a test: it needs the
# user's keys and dump (XSPE_TEST_NX_DUMP, XSPE_TEST_NX_EXTRACT; XSPE_TEST_NX_KEYS, else where ScarletNX keeps
# prod.keys; XSPE_TEST_NX_UPDATE, an update laid over the dump). Fails when a file differs or the dump cannot be read.
# cmake -DCTIL=... -DCC=... -DRT=<resolute dir> -DOUT=<dir> -DDUMP=<file> -DEXTRACT=<dir> [-DKEYS=<file>]
#       [-DUPDATE=<file>] -DINPUT="a;b" -P dumpchk.cmake
include(${CMAKE_CURRENT_LIST_DIR}/../../prefix.cmake)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CTIL} --emit ${OUT}/dumpchk.c ${ctil_prefix} ${INPUT} ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil --emit failed: ${err}")
endif()
execute_process(COMMAND ${CC} -std=c99 -O2 -w ${cc_prefix} ${host_inc} ${OUT}/dumpchk.c
        ${host_src} ${host_libs} -o ${OUT}/dumpchk${host_exe}
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling the generated C failed: ${err}")
endif()
if(NOT KEYS)
    set(KEYS -)
endif()
if(NOT UPDATE)
    set(UPDATE -)
endif()
execute_process(COMMAND ${OUT}/dumpchk${host_exe} ${DUMP} ${EXTRACT} ${KEYS} ${UPDATE} OUTPUT_VARIABLE out RESULT_VARIABLE rc)
message("${out}")
if(NOT rc EQUAL 0 OR NOT out MATCHES "dumpchk: [0-9]+ files, [0-9]+ bytes compared; 0 differ")
    message(FATAL_ERROR "FAIL")
endif()
message("PASS")

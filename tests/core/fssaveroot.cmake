# SPDX-License-Identifier: GPL-3.0-or-later
# Compiles tests/core/fssaveroot.c against the active host resolute (win32/unix) and verifies
# --save (SAVE setting) maps /nx/save/... directly to the host save directory without prepending FS_ROOT.
cmake_minimum_required(VERSION 3.28)
include(${TESTS}/prefix.cmake)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CC} -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror
        ${cc_prefix} ${host_inc}
        ${TESTS}/core/fssaveroot.c ${host_src} ${host_libs}
        -o ${OUT}/fssaveroot${host_exe}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling fssaveroot.c failed (${rc}): ${err}${out}")
endif()
set(fs_root_dir "${OUT}/fssaveroot_fs")
set(save_dir "${OUT}/fssaveroot_save")
file(REMOVE_RECURSE "${fs_root_dir}" "${save_dir}")
file(MAKE_DIRECTORY "${fs_root_dir}" "${save_dir}")
execute_process(COMMAND ${OUT}/fssaveroot${host_exe} "${fs_root_dir}" "${save_dir}"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0 OR NOT out STREQUAL "fssaveroot ok\n")
    message(FATAL_ERROR "fssaveroot failed (${rc}): ${out} ${err}")
endif()

# SPDX-License-Identifier: GPL-3.0-or-later
# Generate ctil_selfhost_stage1.c by lowering all 12 ctilcore Lisp files with tools/ctil/src/lower.lisp.
cmake_minimum_required(VERSION 3.28)
get_filename_component(out_dir "${OUT_C}" DIRECTORY)
file(MAKE_DIRECTORY "${out_dir}")

set(cfg "(in-package :ctil)\n(setq *sh-start* (list")
string(REPLACE "|" ";" START "${START}")
foreach(f ${START})
    string(APPEND cfg " \"${f}\"")
endforeach()
string(APPEND cfg "))\n(setq *sh-core-stub* \"${CORE_STUB}\")\n(setq *sh-sources* (list")
string(REPLACE "|" ";" SOURCES "${SOURCES}")
foreach(f ${SOURCES})
    string(APPEND cfg " \"${f}\"")
endforeach()
string(APPEND cfg "))\n(setq *sh-out-c* \"${OUT_C}\")\n")
file(WRITE "${out_dir}/selfhost_stage1_cfg.lisp" "${cfg}")

execute_process(COMMAND ${CTIL} --eval ${ENGINE} "${out_dir}/selfhost_stage1_cfg.lisp" "${DRIVER}"
    OUTPUT_VARIABLE eo ERROR_VARIABLE ee RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil_selfhost: stage1 generation failed (${rc}):\n${eo}\n${ee}")
endif()

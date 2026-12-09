# SPDX-License-Identifier: GPL-3.0-or-later
# WCHAR (wchar_t) is 2 bytes on Windows and 4 bytes under DirectX-Headers'
# wsl/winadapter.h on LP64 POSIX hosts (FreeBSD, Linux, macOS).
#   cmake -DCTIL=... -DCORE="files" -DLISP="files" -DWCHAR=... -DOUT=dir -P wchar.cmake
file(MAKE_DIRECTORY "${OUT}")
set(failed "")
foreach(case
        "Windows 10.0 clang 23.1.5|2 288 256"
        "FreeBSD 15.0 clang 22.1.8|4 544 512")
    string(REPLACE "|" ";" parts "${case}")
    list(GET parts 0 host)
    list(GET parts 1 want)
    string(REPLACE " " "_" tag "${host}")
    set(model "${OUT}/build_${tag}.lisp")
    file(WRITE "${model}" "(in-package :core)\n(defmodel build :family build :role :build :host \"${host}\")\n")
    execute_process(COMMAND ${CTIL} --eval ${CORE} "${model}" ${LISP} ${WCHAR}
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
    string(STRIP "${out}" out)
    if(NOT rc EQUAL 0 OR NOT out STREQUAL "${want}")
        string(APPEND failed "\n  ${host}: exit ${rc}, got [${out}] (wanted [${want}]), stderr [${err}]")
    endif()
    message("${host}: ${out}")
endforeach()
if(failed)
    message(FATAL_ERROR "Direct3D 12 WCHAR layout mismatch:${failed}")
endif()

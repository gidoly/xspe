# SPDX-License-Identifier: GPL-3.0-or-later
# The hold of SCRIPT (tests/amberlith/disc.cmake or card.cmake) on the image, before any run: a file
# whose sha256 is not the one pinned, and one that is not there, each stop it with an error naming the
# sha256 found and the one pinned, or the file and the one pinned. Then, for disc.cmake alone (card.cmake
# reads its report from the machine's card and has no PIECES or CARDS), its reading of a run that gives its lines
# in pieces of 254 bytes (PIECES=1, the PS1's): a line of over 254 bytes in two pieces, one of exactly 254 in its
# piece and an empty one, and one whose detail has a "[" and no "]", read back as the cases they are, by a
# stand-in binary that prints them; and with CARDS=1, a run whose binary made no memory card under OUT/fs refused.
# cmake -DSCRIPT=<disc.cmake or card.cmake> -DOUT=<dir> -P check.cmake
cmake_minimum_required(VERSION 3.28)
get_filename_component(script_name "${SCRIPT}" NAME)
if(NOT script_name MATCHES "^(disc|card)\\.cmake$")
    message(FATAL_ERROR "SCRIPT=${SCRIPT}: check.cmake knows tests/amberlith/disc.cmake and card.cmake")
endif()
file(REMOVE_RECURSE ${OUT})
file(MAKE_DIRECTORY ${OUT})
file(WRITE ${OUT}/disc.iso "not the release's image")
file(SHA256 ${OUT}/disc.iso found)
set(pinned 0000000000000000000000000000000000000000000000000000000000000000)
function(run files)
    execute_process(COMMAND ${CMAKE_COMMAND} -DKIT=/nonexistent/kit -DIMAGE=${OUT}/disc.iso "-DFILES=${files}"
        -DEXPECTED=${OUT}/never.out -DOUT=${OUT}/run -DFRAMES=1 -DTIMEOUT=10 -P ${SCRIPT}
        RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err)
    string(REGEX REPLACE "[ \t\r\n]+" " " text "${out}${err}")
    set(rc ${rc} PARENT_SCOPE)
    set(text "${text}" PARENT_SCOPE)
endfunction()
run("disc.iso=${pinned}")
if(rc EQUAL 0 OR NOT text MATCHES "disc.iso has sha256 ${found}; tests/amberlith/release.cmake pins ${pinned}")
    message(FATAL_ERROR "another image: rc ${rc}, no error naming both:\n${text}")
endif()
run("disc.bin=${pinned}")
if(rc EQUAL 0 OR NOT text MATCHES "no ${OUT}/disc.bin: tests/amberlith/release.cmake pins it at sha256 ${pinned}")
    message(FATAL_ERROR "a missing file: rc ${rc}, no error naming it:\n${text}")
endif()
if(script_name STREQUAL "card.cmake")
    # Stand-in binary verifying card.cmake's scoped perf mode: writes a synthetic report.jsonl,
    # checks MODE file + EXTRA_ARGS + GPU (--headless) forwarding, and verifies PERF_REPORT=1 / NO_GOLDEN=1.
    if(WIN32)
        file(TO_NATIVE_PATH "${OUT}" _out_nat)
        set(fake_kit "${OUT}/fakekit.cmd")
        file(WRITE "${fake_kit}" "@echo off\r\n"
            "echo %* > \"${_out_nat}\\fake_args.txt\"\r\n"
            "if not exist \"${_out_nat}\\perf_ok\\fs\\nx\\sdmc\\amberlith\\run0\" mkdir \"${_out_nat}\\perf_ok\\fs\\nx\\sdmc\\amberlith\\run0\"\r\n"
            "echo run0> \"${_out_nat}\\perf_ok\\fs\\nx\\sdmc\\amberlith\\last-run\"\r\n"
            "copy /Y \"${_out_nat}\\card_report.jsonl\" \"${_out_nat}\\perf_ok\\fs\\nx\\sdmc\\amberlith\\run0\\report.jsonl\" >nul\r\n"
            "exit /b 0\r\n")
        set(fake_crash "${OUT}/fakecrash.cmd")
        file(WRITE "${fake_crash}" "@echo off\r\n"
            "if not exist \"${_out_nat}\\perf_crash\\fs\\nx\\sdmc\\amberlith\\run0\" mkdir \"${_out_nat}\\perf_crash\\fs\\nx\\sdmc\\amberlith\\run0\"\r\n"
            "echo run0> \"${_out_nat}\\perf_crash\\fs\\nx\\sdmc\\amberlith\\last-run\"\r\n"
            "copy /Y \"${_out_nat}\\crash_report.jsonl\" \"${_out_nat}\\perf_crash\\fs\\nx\\sdmc\\amberlith\\run0\\report.jsonl\" >nul\r\n"
            "exit /b 0\r\n")
    else()
        set(fake_kit "${OUT}/fakekit")
        file(WRITE "${fake_kit}" "#!/bin/sh\n"
            "printf '%s\\n' \"$*\" > '${OUT}/fake_args.txt'\n"
            "mkdir -p '${OUT}/perf_ok/fs/nx/sdmc/amberlith/run0'\n"
            "printf 'run0\\n' > '${OUT}/perf_ok/fs/nx/sdmc/amberlith/last-run'\n"
            "cp '${OUT}/card_report.jsonl' '${OUT}/perf_ok/fs/nx/sdmc/amberlith/run0/report.jsonl'\n"
            "exit 0\n")
        file(CHMOD "${fake_kit}" PERMISSIONS OWNER_READ OWNER_WRITE OWNER_EXECUTE)
        set(fake_crash "${OUT}/fakecrash")
        file(WRITE "${fake_crash}" "#!/bin/sh\n"
            "mkdir -p '${OUT}/perf_crash/fs/nx/sdmc/amberlith/run0'\n"
            "printf 'run0\\n' > '${OUT}/perf_crash/fs/nx/sdmc/amberlith/last-run'\n"
            "cp '${OUT}/crash_report.jsonl' '${OUT}/perf_crash/fs/nx/sdmc/amberlith/run0/report.jsonl'\n"
            "exit 0\n")
        file(CHMOD "${fake_crash}" PERMISSIONS OWNER_READ OWNER_WRITE OWNER_EXECUTE)
    endif()
    file(WRITE "${OUT}/card_report.jsonl"
        "{\"type\":\"case\",\"suite\":\"graphics\",\"name\":\"clear\",\"tier\":\"exact\",\"result\":\"pass\"}\n"
        "{\"type\":\"case\",\"suite\":\"graphics\",\"name\":\"blend\",\"tier\":\"exact\",\"result\":\"pass\"}\n"
        "{\"type\":\"case\",\"suite\":\"graphics\",\"name\":\"tex\",\"tier\":\"exact\",\"result\":\"pass\"}\n"
        "{\"type\":\"summary\",\"passed\":3,\"failed\":0,\"skipped\":0,\"crashed\":0}\n")
    file(WRITE "${OUT}/crash_report.jsonl"
        "{\"type\":\"case\",\"suite\":\"graphics\",\"name\":\"boom\",\"tier\":\"exact\",\"result\":\"crashed\"}\n"
        "{\"type\":\"summary\",\"passed\":0,\"failed\":0,\"skipped\":0,\"crashed\":1}\n")
    execute_process(COMMAND ${CMAKE_COMMAND} -DKIT=${fake_kit} -DIMAGE=${OUT}/disc.iso "-DFILES=disc.iso=${found}"
        -DEXPECTED=${OUT}/unused.out -DOUT=${OUT}/perf_ok -DFRAMES=60 -DINSNS=1000000 -DTIMEOUT=10
        "-DMODE=quick notime graphics" -DGPU=1 "-DEXTRA_ARGS=--stats=60" -DPERF_REPORT=1 -DNO_GOLDEN=1 -P ${SCRIPT}
        RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "card.cmake scoped perf run failed (${rc}):\n${out}${err}")
    endif()
    file(READ "${OUT}/fake_args.txt" fargs)
    if(NOT fargs MATCHES "--headless" OR NOT fargs MATCHES "--stats=60" OR NOT fargs MATCHES "--insns 1000000")
        message(FATAL_ERROR "card.cmake did not forward --headless / --stats=60 / --insns: ${fargs}")
    endif()
    file(READ "${OUT}/perf_ok/fs/nx/sdmc/amberlith/mode" mode_txt)
    if(NOT mode_txt MATCHES "quick notime graphics")
        message(FATAL_ERROR "card.cmake mode file mismatch: ${mode_txt}")
    endif()
    if(NOT EXISTS "${OUT}/perf_ok/perf.txt")
        message(FATAL_ERROR "card.cmake PERF_REPORT=1 did not write perf.txt")
    endif()
    file(READ "${OUT}/perf_ok/perf.txt" perf_txt)
    if(NOT perf_txt MATCHES "mode=quick notime graphics" OR NOT perf_txt MATCHES "gpu=1"
            OR NOT perf_txt MATCHES "cases=3" OR NOT perf_txt MATCHES "passed=3" OR NOT perf_txt MATCHES "crashed=0")
        message(FATAL_ERROR "card.cmake perf.txt missing expected fields:\n${perf_txt}")
    endif()
    # Crashed case under NO_GOLDEN=1 must fail.
    execute_process(COMMAND ${CMAKE_COMMAND} -DKIT=${fake_crash} -DIMAGE=${OUT}/disc.iso "-DFILES=disc.iso=${found}"
        -DEXPECTED=${OUT}/unused.out -DOUT=${OUT}/perf_crash -DFRAMES=60 -DTIMEOUT=10
        "-DMODE=quick notime graphics" -DGPU=1 -DPERF_REPORT=1 -DNO_GOLDEN=1 -P ${SCRIPT}
        RESULT_VARIABLE crc OUTPUT_VARIABLE cout ERROR_VARIABLE cerr)
    if(crc EQUAL 0)
        message(FATAL_ERROR "card.cmake NO_GOLDEN=1 allowed crashed=1 to pass:\n${cout}${cerr}")
    endif()
    message("${script_name}: another image: refused naming both sha256; a missing file: refused naming it; "
        "scoped perf mode: --headless/--stats forwarded, perf.txt written, crashed=1 refused")
    return()
endif()
# the stand-in binary: prints the file beside it, whatever it is given
file(WRITE ${OUT}/pieces.txt "")
string(REPEAT "x" 200 long)
set(first "{\"type\":\"case\",\"suite\":\"s\",\"name\":\"a long line\",\"tier\":\"exact\",\"result\":\"fail\",\"detail\":\"${long}\"}")
set(second_head "{\"type\":\"case\",\"suite\":\"s\",\"name\":\"")
set(second_tail "\",\"tier\":\"none\",\"result\":\"pass\",\"detail\":\"\"}")
string(LENGTH "${second_head}${second_tail}" around)
math(EXPR fill "254 - ${around}")
string(REPEAT "y" ${fill} name)
set(second "${second_head}${name}${second_tail}")
string(LENGTH "${first}" first_length)
string(SUBSTRING "${first}" 0 254 first_a)
string(SUBSTRING "${first}" 254 -1 first_b)
# a detail with a "[" and no "]", as a detail cut at its piece's end has, before the summary
set(bracket "{\"type\":\"case\",\"suite\":\"s\",\"name\":\"a bracket\",\"tier\":\"none\",\"result\":\"fail\",\"detail\":\"[cut\"}")
file(WRITE ${OUT}/pieces.txt "${first_a}\n${first_b}\n${second}\n\n${bracket}\n{\"type\":\"summary\",\"passed\":1,\"failed\":2,\"skipped\":0,\"crashed\":0}\n")
file(WRITE ${OUT}/fakekit "#!/bin/sh\ncat '${OUT}/pieces.txt'\n")
file(CHMOD ${OUT}/fakekit PERMISSIONS OWNER_READ OWNER_WRITE OWNER_EXECUTE)
file(WRITE ${OUT}/want.out "summary: passed=1 failed=2 skipped=0 crashed=0\nfail s: a long line\nfail s: a bracket\n")
execute_process(COMMAND ${CMAKE_COMMAND} -DKIT=${OUT}/fakekit -DIMAGE=${OUT}/disc.iso "-DFILES=disc.iso=${found}"
    -DEXPECTED=${OUT}/want.out -DOUT=${OUT}/pieces -DFRAMES=1 -DTIMEOUT=10 -DSUMMARY=1 -DPIECES=1 -P ${SCRIPT}
    RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err)
if(NOT rc EQUAL 0 OR NOT first_length GREATER 254 OR NOT fill GREATER 0)
    message(FATAL_ERROR "lines in pieces of 254 (one of ${first_length} bytes, one of 254): rc ${rc}\n${out}${err}")
endif()
# CARDS=1 with a binary that made no card (the stand-in makes none): refused, naming the card it looked for
execute_process(COMMAND ${CMAKE_COMMAND} -DKIT=${OUT}/fakekit -DIMAGE=${OUT}/disc.iso "-DFILES=disc.iso=${found}"
    -DEXPECTED=${OUT}/want.out -DOUT=${OUT}/cards -DFRAMES=1 -DTIMEOUT=10 -DSUMMARY=1 -DPIECES=1 -DCARDS=1 -P ${SCRIPT}
    RESULT_VARIABLE rc OUTPUT_VARIABLE out ERROR_VARIABLE err)
string(REGEX REPLACE "[ \t\r\n]+" " " text "${out}${err}")
if(rc EQUAL 0 OR NOT text MATCHES "left no ${OUT}/cards/fs/ps1/card1.mcd nor ${OUT}/cards/fs/ps2/mcard0.bin: it had no memory card")
    message(FATAL_ERROR "CARDS=1 and no card made: rc ${rc}, no error naming the card:\n${text}")
endif()
message("${script_name}: another image: refused naming both sha256; a missing file: refused naming it; lines in "
    "pieces of 254: read whole; a run that was to have cards and made none: refused")

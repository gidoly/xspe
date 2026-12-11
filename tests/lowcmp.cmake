# SPDX-License-Identifier: GPL-3.0-or-later
# Lower a description with ctil --emit, compile the C against the unix
# resolute, run it, and compare what it prints (stdout, then stderr) with
# the golden file EXPECTED (-DACCEPT=ON writes it; tests/goldcmp.cmake).
# With -DECL=<ecl> (the XSPE_ECL_ORACLE tests) the reference is instead
# the same files loaded in ECL, which must print the same as the program.
# cmake -DCTIL=... -DCC=... -DRT=<resolute dir> -DOUT=<dir> -DNAME=... -DINPUT="a;b"
#       (-DEXPECTED=<golden> [-DSRC=...] [-DBIN=...] [-DACCEPT=ON] | -DECL=...) -P lowcmp.cmake
# INPUT entries ending in .c are compiled with the generated C, those ending
# in .h force-included into it (test-only host functions), their directories
# searched for what the .c files include (a resolute's interface: the vulkan
# resolute's vulkan.h with nogpu/nogpu.c, the presenter answering as with no
# GPU); the rest is Lisp.
# MEDIA, when given, is the media layer's FFmpeg: its define, include and
# libraries (xspe_lower_media in tests/CMakeLists.txt). ARGS, when given, is
# the program's command line (host-arg), for a test that reads host files.
# -DMEMBERS=<regex> takes the lines it matches (threads' lines, in the order
# a run took) out of the golden comparison: each must match MEMBERS_OK, and
# there must be MEMBERS_COUNT of them.
# -DSTDERR_DROP=<regex> takes the stderr lines it matches out of the comparison: what the resolute says about
# the host it runs on (its time-stamp counter's rate, an instruction it lacks), which differs between hosts.
include(${CMAKE_CURRENT_LIST_DIR}/prefix.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/goldcmp.cmake)
file(MAKE_DIRECTORY ${OUT})
set(ecl_args)
set(lisp)
set(extra_c)
set(extra_h)
foreach(f ${INPUT})
    if(f MATCHES "\\.c$")
        list(APPEND extra_c ${f})
    elseif(f MATCHES "\\.h$")
        list(APPEND extra_h ${f})
    else()
        list(APPEND lisp ${f})
        list(APPEND ecl_args --load ${f})
    endif()
endforeach()
# ctil's run cache (cmake/ctilcache.cmake), which tests/CMakeLists.txt gives every test as XSPE_CTIL_RUN_CACHE and
# XSPE_CTIL_RUN_CACHE_MAX: a run that read the same files again takes the C it wrote (the same bytes), and the
# plan searches it did are not run again
set(ctil_cache_args)
if(NOT "$ENV{XSPE_CTIL_RUN_CACHE}" STREQUAL "")
    set(ctil_cache_args --cache $ENV{XSPE_CTIL_RUN_CACHE} --cache-max $ENV{XSPE_CTIL_RUN_CACHE_MAX})
endif()
include(${CMAKE_CURRENT_LIST_DIR}/../cmake/rsp.cmake)
xspe_write_rsp(${OUT}/${NAME}.rsp ${lisp})
execute_process(COMMAND ${CTIL} --emit ${OUT}/${NAME}.c ${ctil_cache_args} ${ctil_prefix} @${OUT}/${NAME}.rsp
    ERROR_VARIABLE err RESULT_VARIABLE rc)
file(REMOVE ${OUT}/${NAME}.rsp)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil --emit failed: ${err}")
endif()
# The headers given go before the generated C and the extra C only, each through a file that
# includes them first: given to the whole command with -include they also went before unix.c's
# feature macros, and their system includes hid pread under -std=c99.
set(sources)
set(n 0)
set(extra_h_dirs)
foreach(h ${extra_h})
    get_filename_component(d ${h} DIRECTORY)
    list(APPEND extra_h_dirs -I${d})
endforeach()
list(REMOVE_DUPLICATES extra_h_dirs)
foreach(src ${OUT}/${NAME}.c ${extra_c})
    if(extra_h)
        math(EXPR n "${n} + 1")
        set(wrap ${OUT}/${NAME}-h${n}.c)
        set(text "")
        foreach(h ${extra_h})
            string(APPEND text "#include \"${h}\"\n")
        endforeach()
        string(APPEND text "#include \"${src}\"\n")
        file(WRITE ${wrap} "${text}")
        list(APPEND sources ${wrap})
    else()
        list(APPEND sources ${src})
    endif()
endforeach()
execute_process(COMMAND ${CC} -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror -Wno-unused-variable -Wno-unused-label
        -Wno-unused-parameter -Wno-unused-function -Wno-unused-but-set-variable ${cc_prefix}
        ${host_inc} ${extra_h_dirs} ${sources} ${host_src} ${MEDIA} ${host_libs}
        -o ${OUT}/${NAME}${host_exe}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling the generated C failed (${rc}): ${err}${out}")
endif()
execute_process(COMMAND ${OUT}/${NAME}${host_exe} ${ARGS} OUTPUT_VARIABLE c_out ERROR_VARIABLE c_err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "generated program failed (${rc}): ${c_err}")
endif()
string(REPLACE "\r\n" "\n" c_out "${c_out}")
string(REPLACE "\r\n" "\n" c_err "${c_err}")
if(MEMBERS)
    set(kept "")
    set(count 0)
    string(REGEX MATCHALL "[^\n]*\n" lines "${c_out}")
    string(REGEX REPLACE ".*\n" "" tail "${c_out}")
    foreach(line IN LISTS lines)
        string(REGEX REPLACE "\n$" "" bare "${line}")
        if(bare MATCHES "${MEMBERS}")
            if(NOT bare MATCHES "${MEMBERS_OK}")
                message(FATAL_ERROR "a line MEMBERS takes is none MEMBERS_OK allows (${MEMBERS_OK}): ${bare}")
            endif()
            math(EXPR count "${count} + 1")
        else()
            string(APPEND kept "${line}")
        endif()
    endforeach()
    if(NOT count EQUAL MEMBERS_COUNT)
        message(FATAL_ERROR "${count} lines match MEMBERS (${MEMBERS}), not ${MEMBERS_COUNT}")
    endif()
    set(c_out "${kept}${tail}")
endif()
if(STDERR_DROP)
    set(kept "")
    string(REGEX MATCHALL "[^\n]*\n" lines "${c_err}")
    string(REGEX REPLACE ".*\n" "" tail "${c_err}")
    foreach(line IN LISTS lines)
        if(NOT line MATCHES "${STDERR_DROP}")
            string(APPEND kept "${line}")
        endif()
    endforeach()
    set(c_err "${kept}${tail}")
endif()
if(NOT ECL)
    golden_check("${c_out}${c_err}" "${EXPECTED}")
    return()
endif()
execute_process(COMMAND ${ECL} --norc -q
        --eval "(setq *debugger-hook* (lambda (c h) (declare (ignore h)) (format *error-output* \"~A~%\" c) (ext:quit 1)))"
        ${ecl_args} --eval "(ext:quit 0)"
    OUTPUT_VARIABLE ecl_out ERROR_VARIABLE ecl_err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ecl failed (${rc}): ${ecl_err}")
endif()
if(NOT c_out STREQUAL ecl_out)
    file(WRITE ${OUT}/${NAME}.c.got "${c_out}")
    file(WRITE ${OUT}/${NAME}.ecl.got "${ecl_out}")
    message(FATAL_ERROR "generated C and ECL disagree; see ${OUT}/${NAME}.*.got")
endif()

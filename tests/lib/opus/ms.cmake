# SPDX-License-Identifier: GPL-3.0-or-later
# The multistream decoder (src/lib/opus/opusms.lisp) on packets that tests/lib/opus/msdec.lisp makes from the test
# vectors at run time: msdec.lisp is lowered and compiled once, as lowcmp.cmake does it. First the refusals and the
# limits (msdec errors), then for each case one line: the counts of msdec check (the final ranges, and each channel
# against the single decoders) and the SHA-1 of the PCM. The SHA-1s and the error results are those of
# opus_multistream_decode of the fixed-point build of Appendix A on the same packets (a check made once by hand,
# outside the repository), except a packet of length 0, which the reference conceals and this decoder refuses
# (README.md).
# cmake -DCTIL=... -DCC=... -DRT=<resolute dir> -DOUT=<dir> -DNAME=... -DINPUT="a;b" -DVEC=<vector dir>
#       -DCASES="name:rate:channels:streams:coupled:mapping:count:vec,vec..;..." -DEXPECTED=<golden> [-DACCEPT=ON]
#       -P ms.cmake
include(${CMAKE_CURRENT_LIST_DIR}/../../prefix.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../goldcmp.cmake)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CTIL} --emit ${OUT}/${NAME}.c ${ctil_prefix} ${INPUT} ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil --emit failed: ${err}")
endif()
execute_process(COMMAND ${CC} -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror -Wno-unused-variable -Wno-unused-label
        -Wno-unused-parameter -Wno-unused-function -Wno-unused-but-set-variable ${cc_prefix}
        ${host_inc} ${OUT}/${NAME}.c ${host_src} ${host_libs} -o ${OUT}/${NAME}${host_exe}
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling the generated C failed (${rc}): ${err}${out}")
endif()
execute_process(COMMAND ${OUT}/${NAME}${host_exe} errors OUTPUT_VARIABLE text ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "msdec errors failed (${rc}): ${err}")
endif()
foreach(c ${CASES})
    string(REPLACE ":" ";" c "${c}")
    list(GET c 0 cname)
    list(SUBLIST c 1 6 cargs)
    list(GET c 7 vecs)
    string(REPLACE "," ";" vecs "${vecs}")
    set(bits)
    foreach(v ${vecs})
        list(APPEND bits ${VEC}/testvector${v}.bit)
    endforeach()
    execute_process(COMMAND ${OUT}/${NAME}${host_exe} check ${cargs} ${bits}
        OUTPUT_VARIABLE counts ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "${cname}: the decoder failed (${rc}): ${err}")
    endif()
    string(STRIP "${counts}" counts)
    set(pcm ${OUT}/${cname}.pcm)
    execute_process(COMMAND ${OUT}/${NAME}${host_exe} pcm ${cargs} ${bits} OUTPUT_FILE ${pcm} ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "${cname}: the decoder failed (${rc}): ${err}")
    endif()
    file(SHA1 ${pcm} sha1)
    file(REMOVE ${pcm})
    string(APPEND text "${cname}: ${counts}; PCM SHA-1 ${sha1}\n")
endforeach()
golden_check("${text}" "${EXPECTED}")

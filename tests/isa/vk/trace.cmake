# SPDX-License-Identifier: GPL-3.0-or-later
# The emitter through ctil --emit, linked against a C trace of the vulkan
# resolute that tests/isa/vk/tracec.lisp writes from the registry: the calls
# and struct contents it prints against the golden trace EXPECTED (-DACCEPT=ON
# writes it), or, with -DECL=<ecl> (XSPE_ECL_ORACLE), against the reference
# trace ECL prints when it loads the same files.
# cmake -DCTIL=... -DCC=... -DRT=<resolute dir> -DVKINC=... -DLISP="files"
#       -DTRACEC=tracec.lisp -DEMIT=emit.lisp -DOUT=dir
#       (-DEXPECTED=<golden> [-DSRC=...] [-DBIN=...] [-DACCEPT=ON] | -DECL=...) -P trace.cmake
include(${CMAKE_CURRENT_LIST_DIR}/../../prefix.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../goldcmp.cmake)
file(MAKE_DIRECTORY ${OUT})
execute_process(COMMAND ${CTIL} --eval ${LISP} ${TRACEC}
    OUTPUT_FILE ${OUT}/trace.c ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil (tracec) failed (${rc}): ${err}")
endif()
execute_process(COMMAND ${CTIL} --emit ${OUT}/emit.c -R ${host_res},vulkan ${ctil_prefix} ${LISP} ${EMIT}
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil --emit failed: ${err}")
endif()
execute_process(COMMAND ${CC} -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror -Wno-unused-variable -Wno-unused-label
        -Wno-unused-parameter -Wno-unused-function -Wno-unused-but-set-variable ${cc_prefix}
        ${host_inc} -I${RT}/vulkan -I${VKINC}
        ${OUT}/emit.c ${OUT}/trace.c ${host_src} ${host_libs} -o ${OUT}/emit${host_exe}
    ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "compiling the emitter and the trace failed: ${err}")
endif()
execute_process(COMMAND ${OUT}/emit${host_exe} OUTPUT_VARIABLE c_out ERROR_VARIABLE c_err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "the emitter failed (${rc}): ${c_err}")
endif()
if(NOT ECL)
    golden_check("${c_out}${c_err}" "${EXPECTED}")
    return()
endif()
set(loads)
foreach(f ${LISP} ${EMIT})
    list(APPEND loads --load ${f})
endforeach()
execute_process(COMMAND ${ECL} --norc -q
        --eval "(setq *debugger-hook* (lambda (c h) (declare (ignore h)) (format *error-output* \"~A~%\" c) (ext:quit 1)))"
        ${loads} --eval "(ext:quit 0)"
    OUTPUT_VARIABLE ecl_out ERROR_VARIABLE ecl_err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ecl failed (${rc}): ${ecl_err}")
endif()
if(NOT c_out STREQUAL ecl_out)
    file(WRITE ${OUT}/emit.c.got "${c_out}")
    file(WRITE ${OUT}/emit.ecl.got "${ecl_out}")
    message(FATAL_ERROR "the C trace and ECL's disagree; see ${OUT}/emit.*.got")
endif()

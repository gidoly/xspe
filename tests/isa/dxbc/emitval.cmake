# SPDX-License-Identifier: GPL-3.0-or-later
# Build tests/isa/dxbc/emit.lisp's DXBC shader with ctil, compare byte for
# byte against tests/golden/dxbc_emit_val.dxbc (-DACCEPT=ON writes it), and
# validate with fxc /dumpbin and d3dcompiler_47.dll D3DDisassemble when found.
file(MAKE_DIRECTORY ${OUT})
file(WRITE ${OUT}/out-ctil.lisp "(defvar isa.dxbc::*dxbc-out* \"${OUT}/shader-ctil.dxbc\")\n")
file(REMOVE ${OUT}/shader-ctil.dxbc)
list(POP_BACK INPUT test)
execute_process(COMMAND ${CTIL} --eval ${INPUT} ${OUT}/out-ctil.lisp ${test}
    OUTPUT_QUIET ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil failed (${rc}): ${err}")
endif()
if(ACCEPT)
    file(COPY_FILE ${OUT}/shader-ctil.dxbc ${EXPECTED})
    message("accepted ${EXPECTED}")
    set(ref ${EXPECTED})
else()
    set(ref ${EXPECTED})
endif()
execute_process(COMMAND ${CMAKE_COMMAND} -E compare_files ${OUT}/shader-ctil.dxbc ${ref}
    RESULT_VARIABLE d)
if(NOT d EQUAL 0)
    message(FATAL_ERROR "ctil wrote another DXBC container than ${ref} (${OUT}/shader-ctil.dxbc)")
endif()
if(FXC)
    execute_process(COMMAND ${FXC} /dumpbin ${OUT}/shader-ctil.dxbc
        OUTPUT_QUIET ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "fxc /dumpbin rejects the DXBC container: ${err}")
    endif()
else()
    message(STATUS "fxc not found: DXBC disassembly skipped")
endif()
if(DXBCVAL AND DXBC_DLL)
    execute_process(COMMAND ${DXBCVAL} ${DXBC_DLL} ${OUT}/shader-ctil.dxbc
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "d3dcompiler_47.dll rejects the DXBC container: ${out}${err}")
    endif()
else()
    message(STATUS "d3dcompiler_47.dll not found: D3DDisassemble validation skipped")
endif()

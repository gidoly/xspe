# SPDX-License-Identifier: GPL-3.0-or-later
# Build tests/isa/dxil/emit.lisp's DXBC+DXIL shader with ctil, compare byte for
# byte against tests/golden/dxil_emit_val.dxo (-DACCEPT=ON writes it), and
# validate with dxc -dumpbin and dxil.dll IDxcValidator when found.
file(MAKE_DIRECTORY ${OUT})
file(WRITE ${OUT}/out-ctil.lisp "(defvar isa.dxil::*dxil-out* \"${OUT}/shader-ctil.dxo\")\n")
file(REMOVE ${OUT}/shader-ctil.dxo)
list(POP_BACK INPUT test)
execute_process(COMMAND ${CTIL} --eval ${INPUT} ${OUT}/out-ctil.lisp ${test}
    OUTPUT_QUIET ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil failed (${rc}): ${err}")
endif()
if(ACCEPT)
    file(COPY_FILE ${OUT}/shader-ctil.dxo ${EXPECTED})
    message("accepted ${EXPECTED}")
    set(ref ${EXPECTED})
else()
    set(ref ${EXPECTED})
endif()
execute_process(COMMAND ${CMAKE_COMMAND} -E compare_files ${OUT}/shader-ctil.dxo ${ref}
    RESULT_VARIABLE d)
if(NOT d EQUAL 0)
    message(FATAL_ERROR "ctil wrote another DXIL container than ${ref} (${OUT}/shader-ctil.dxo)")
endif()
if(DXC)
    execute_process(COMMAND ${DXC} -dumpbin ${OUT}/shader-ctil.dxo
        OUTPUT_QUIET ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "dxc -dumpbin rejects the DXIL container: ${err}")
    endif()
else()
    message(STATUS "dxc not found: DXIL disassembly skipped")
endif()
if(DXILVAL AND DXIL_DLL)
    execute_process(COMMAND ${DXILVAL} ${DXIL_DLL} ${OUT}/shader-ctil.dxo
        OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "dxil.dll validator rejects the DXIL container: ${out}${err}")
    endif()
else()
    message(STATUS "dxil.dll not found: IDxcValidator validation skipped")
endif()

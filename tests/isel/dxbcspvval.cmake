# SPDX-License-Identifier: GPL-3.0-or-later
# Translate DXBC -> SPIR-V with ctil, compare byte for byte against golden .spv,
# and validate with spirv-val --target-env vulkan1.1 when found.
file(MAKE_DIRECTORY ${OUT})
file(WRITE ${OUT}/out-ctil.lisp "(defvar isel::*dxbcspv-out* \"${OUT}/dxbcspv-ctil.spv\")\n")
file(REMOVE ${OUT}/dxbcspv-ctil.spv)
list(POP_BACK INPUT test)
execute_process(COMMAND ${CTIL} --eval ${INPUT} ${OUT}/out-ctil.lisp ${test}
    OUTPUT_QUIET ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil failed (${rc}): ${err}")
endif()
if(ACCEPT)
    file(COPY_FILE ${OUT}/dxbcspv-ctil.spv ${EXPECTED})
    message("accepted ${EXPECTED}")
    set(ref ${EXPECTED})
else()
    set(ref ${EXPECTED})
endif()
execute_process(COMMAND ${CMAKE_COMMAND} -E compare_files ${OUT}/dxbcspv-ctil.spv ${ref}
    RESULT_VARIABLE d)
if(NOT d EQUAL 0)
    message(FATAL_ERROR "ctil wrote another SPIR-V module than ${ref} (${OUT}/dxbcspv-ctil.spv)")
endif()
if(VAL)
    execute_process(COMMAND ${VAL} --target-env vulkan1.1 ${OUT}/dxbcspv-ctil.spv
        ERROR_VARIABLE err OUTPUT_VARIABLE out RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "spirv-val rejects translated module: ${out}${err}")
    endif()
else()
    message(STATUS "spirv-val not found: dxbc->spv module not validated")
endif()

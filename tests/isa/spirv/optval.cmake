# SPDX-License-Identifier: GPL-3.0-or-later
# Runs tests/isa/spirv/opt.lisp and validates every optimized SPIR-V binary with spirv-val.
# cmake -DCTIL=... -DVAL=spirv-val "-DINPUT=..." -DOUT=dir -P optval.cmake
file(MAKE_DIRECTORY "${OUT}")
set(prefix "${OUT}/opt")
file(WRITE "${OUT}/spv-out.lisp" "(defvar isa.spirv::*spv-out* \"${prefix}\")\n")
list(POP_BACK INPUT test)
execute_process(COMMAND "${CTIL}" --eval ${INPUT} "${OUT}/spv-out.lisp" "${test}"
    OUTPUT_VARIABLE out ERROR_VARIABLE err RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "ctil failed (${rc}): ${err}\n${out}")
endif()
if(VAL)
    foreach(suffix fwd_priv fwd_func known_bits bfi16 bfi8 umin smin umax smax)
        set(spv "${prefix}.${suffix}.spv")
        if(NOT EXISTS "${spv}")
            message(FATAL_ERROR "missing emitted SPIR-V module: ${spv}")
        endif()
        execute_process(COMMAND "${VAL}" --target-env vulkan1.1 "${spv}"
            OUTPUT_VARIABLE vo ERROR_VARIABLE ve RESULT_VARIABLE vrc)
        if(NOT vrc EQUAL 0)
            message(FATAL_ERROR "spirv-val failed on ${spv}: ${vo}${ve}")
        endif()
    endforeach()
    message(STATUS "spirv-val: 9/9 optimized SPIR-V modules valid")
endif()

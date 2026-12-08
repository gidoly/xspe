# SPDX-License-Identifier: GPL-3.0-or-later
# The build's Vulkan limits, through ctil only (no ECL).
#
#   cmake -DCTIL=... -DPREFIX=... -DCC="cc;flags" -DRT=<resolute dir> -DGEN=<build>/gen -DT=<this dir>
#         -DOUT=<dir> -DLISP="core;vk files" -DPART=load|fold|device|spec [-DSPEC=gen/limits.lisp
#         -DVKDEVICE=cmake/vkdevice.cmake -DAPI=1.3] -P limits.cmake
#
# load    the tables load in ctil --eval and every name has a value of its kind (limits.lisp)
# fold    vk-limit & co. lowered to C are constants: no table, no call in the C, and the
#         program, ctil --eval and vklimits.h (limitsh.c) print the same values (limfold.lisp)
# device  the device's values meet the spec's requirements (limdev.lisp)
# spec    the spec's values at Vulkan 1.3 from a spec-mode vklimits.lisp (limspec.lisp,
#         against -DEXPECTED=tests/golden/vk_limits_spec.out; -DACCEPT=ON writes it)
include(${CMAKE_CURRENT_LIST_DIR}/../../prefix.cmake)
include(${CMAKE_CURRENT_LIST_DIR}/../../goldcmp.cmake)
file(MAKE_DIRECTORY ${OUT})

function(ctil_eval out)
    execute_process(COMMAND ${CTIL} --eval ${ARGN} OUTPUT_VARIABLE o ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "ctil --eval failed (${rc}): ${e}")
    endif()
    set(${out} "${o}" PARENT_SCOPE)
endfunction()

function(require_ok text name)
    message("${text}")
    if(text MATCHES "FAIL" OR NOT text MATCHES "${name} ok")
        message(FATAL_ERROR "${name} failed")
    endif()
endfunction()

if(PART STREQUAL "load")
    ctil_eval(o ${LISP} ${T}/limits.lisp)
    require_ok("${o}" vk_limits)
elseif(PART STREQUAL "device")
    ctil_eval(o ${LISP} ${T}/limdev.lisp)
    require_ok("${o}" vk_limits_device)
elseif(PART STREQUAL "fold")
    ctil_eval(want ${LISP} ${T}/limfold.lisp ${T}/limrun.lisp)
    execute_process(COMMAND ${CTIL} --emit ${OUT}/limfold.c -R ${host_res} ${ctil_prefix} ${LISP} ${T}/limfold.lisp
        ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "ctil --emit failed: ${e}")
    endif()
    # nothing of the tables reaches the C: no hash table, entry or lookup
    file(READ ${OUT}/limfold.c c)
    foreach(trace vk_limit vkl_ vk_spec_requirement vk_device)
        string(TOLOWER "${c}" lc)
        if(lc MATCHES "${trace}")
            message(FATAL_ERROR "${OUT}/limfold.c mentions '${trace}': a limit is not a constant")
        endif()
    endforeach()
    execute_process(COMMAND ${CC} -std=c99 -ffp-contract=off -O2 -Wall -Wextra -Werror -Wno-unused-variable -Wno-unused-label
            -Wno-unused-parameter -Wno-unused-function -Wno-unused-but-set-variable ${cc_prefix}
            ${host_inc} ${OUT}/limfold.c ${host_src} ${host_libs} -o ${OUT}/limfold${host_exe}
        ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "compiling the generated C failed: ${e}")
    endif()
    execute_process(COMMAND ${OUT}/limfold${host_exe} OUTPUT_VARIABLE got RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0 OR NOT got STREQUAL want)
        message(FATAL_ERROR "the lowered program (${rc}):\n${got}\nctil --eval:\n${want}")
    endif()
    execute_process(COMMAND ${CC} -std=c99 -ffp-contract=off -Wall -Wextra -Werror "-DVKL(x)=${prefix_env}_VK_##x" -I${GEN}
            ${T}/limitsh.c -o ${OUT}/limitsh${host_exe} ERROR_VARIABLE e RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "compiling limitsh.c against ${GEN}/vklimits.h failed: ${e}")
    endif()
    execute_process(COMMAND ${OUT}/limitsh${host_exe} OUTPUT_VARIABLE goth RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0 OR NOT goth STREQUAL want)
        message(FATAL_ERROR "vklimits.h (${rc}):\n${goth}\nctil --eval:\n${want}")
    endif()
    message("${want}")
elseif(PART STREQUAL "spec")
    # a spec-mode vklimits.lisp in place of the build's
    execute_process(COMMAND ${CMAKE_COMMAND} -DMODE=spec -DSPEC=${SPEC} -DAPI=${API} -DPREFIX=${PREFIX}
            -DOUT=${OUT}/spec -P ${VKDEVICE} RESULT_VARIABLE rc)
    if(NOT rc EQUAL 0)
        message(FATAL_ERROR "vkdevice.cmake MODE=spec failed")
    endif()
    set(lisp)
    foreach(f ${LISP})
        if(f MATCHES "/vklimits\\.lisp$")
            set(f ${OUT}/spec/vklimits.lisp)
        elseif(f MATCHES "/gpumodel\\.lisp$")
            # the build GPU's cost model, which the spec's device is not
            continue()
        endif()
        list(APPEND lisp ${f})
    endforeach()
    ctil_eval(o ${lisp} ${T}/limspec.lisp)
    golden_check("${o}" ${EXPECTED})
else()
    message(FATAL_ERROR "PART=${PART}: load, fold, device or spec")
endif()

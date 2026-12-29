# SPDX-License-Identifier: GPL-3.0-or-later
# DXIL shader ISA: grammar, semantics, cost model, LLVM 3.7 bitcode and DXBC container emitter.
set(dxil_dir ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(dxil_sem ${XSPE_CORE} ${XSPE_DXIL} ${dxil_dir}/sem.lisp)
xspe_eval_test(dxil_emit ${XSPE_CORE} ${XSPE_DXIL} ${dxil_dir}/emit.lisp)
xspe_eval_test(dxil_psv0 ${XSPE_CORE} ${XSPE_DXIL} ${dxil_dir}/psv0.lisp)

find_program(XSPE_DXC dxc HINTS "C:/VulkanSDK/1.4.341.1/Bin" "$ENV{VULKAN_SDK}/Bin")
set(dxil_val_target "")
set(dxil_dll_path "")
if(WIN32)
    add_executable(dxilval ${dxil_dir}/dxilval.c)
    set(dxil_val_target $<TARGET_FILE:dxilval>)
    file(GLOB dxil_dlls "C:/Program Files (x86)/Windows Kits/10/bin/*/x64/dxil.dll")
    list(SORT dxil_dlls ORDER DESCENDING)
    if(dxil_dlls)
        list(GET dxil_dlls 0 dxil_dll_path)
    endif()
endif()

xspe_validation_test(NAME dxil_emit_val TOOLS DXC DXILVAL DXIL_DLL
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/dxil_emit_val.rsp -DDXC=${XSPE_DXC}
        -DDXILVAL=${dxil_val_target} -DDXIL_DLL=${dxil_dll_path}
        "-DINPUT=${XSPE_CORE};${XSPE_DXIL};${dxil_dir}/emit.lisp"
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/dxil
        -DEXPECTED=${XSPE_GOLDEN_DIR}/dxil_emit_val.dxo
        -DACCEPT=${XSPE_ACCEPT} -P ${dxil_dir}/emitval.cmake)
set_tests_properties(dxil_emit_val PROPERTIES LABELS golden)

xspe_validation_test(NAME dxil_vs_svpos_val TOOLS DXC DXILVAL DXIL_DLL
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/dxil_emit_val.rsp -DDXC=${XSPE_DXC}
        -DDXILVAL=${dxil_val_target} -DDXIL_DLL=${dxil_dll_path}
        "-DINPUT=${XSPE_CORE};${XSPE_DXIL};${dxil_dir}/vs_svpos.lisp"
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/dxil_vs_svpos
        -P ${dxil_dir}/vssvposval.cmake)

xspe_validation_test(NAME dxil_ps_nonvar_val TOOLS DXC DXILVAL DXIL_DLL
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/dxil_emit_val.rsp -DDXC=${XSPE_DXC}
        -DDXILVAL=${dxil_val_target} -DDXIL_DLL=${dxil_dll_path}
        "-DINPUT=${XSPE_CORE};${XSPE_DXIL};${dxil_dir}/ps_nonvar.lisp"
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/dxil_ps_nonvar
        -P ${dxil_dir}/psnonvarval.cmake)

xspe_validation_test(NAME dxil_psv0_val TOOLS DXILVAL DXIL_DLL
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/dxil_emit_val.rsp
        -DDXILVAL=${dxil_val_target} -DDXIL_DLL=${dxil_dll_path}
        "-DINPUT=${XSPE_CORE};${XSPE_DXIL};${dxil_dir}/psv0.lisp"
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/dxil_psv0
        -P ${dxil_dir}/psv0val.cmake)

xspe_validation_test(NAME dxil_lds_atomic_val TOOLS DXC DXILVAL DXIL_DLL
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> ${xspe_test_caches} -DCTIL_OPTS=@${xspe_ctil_optdir}/dxil_emit_val.rsp -DDXC=${XSPE_DXC}
        -DDXILVAL=${dxil_val_target} -DDXIL_DLL=${dxil_dll_path}
        "-DINPUT=${XSPE_CORE};${XSPE_DXIL};${dxil_dir}/lds_atomic.lisp"
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/dxil_lds_atomic
        -P ${dxil_dir}/ldsatomicval.cmake)

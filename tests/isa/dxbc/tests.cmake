# SPDX-License-Identifier: GPL-3.0-or-later
# DXBC SM 5.0/5.1 shader ISA: opcodes, semantics, cost model, SHDR/SHEX decoder & DXBC emitter.
set(dxbc_dir ${CMAKE_CURRENT_LIST_DIR})
xspe_eval_test(dxbc_sem ${XSPE_CORE} ${XSPE_DXBC} ${dxbc_dir}/sem.lisp)
xspe_eval_test(dxbc_emit ${XSPE_CORE} ${XSPE_DXBC} ${dxbc_dir}/emit.lisp)

find_program(XSPE_FXC fxc HINTS "C:/Program Files (x86)/Windows Kits/10/bin/10.0.26100.0/x64")
if(NOT XSPE_FXC)
    file(GLOB xspe_fxc_bins "C:/Program Files (x86)/Windows Kits/10/bin/*/x64/fxc.exe")
    list(SORT xspe_fxc_bins ORDER DESCENDING)
    if(xspe_fxc_bins)
        list(GET xspe_fxc_bins 0 XSPE_FXC)
    endif()
endif()
set(dxbc_val_target "")
set(dxbc_dll_path "")
if(WIN32)
    add_executable(dxbcval ${dxbc_dir}/dxbcval.c)
    set(dxbc_val_target $<TARGET_FILE:dxbcval>)
    file(GLOB dxbc_dlls "C:/Program Files (x86)/Windows Kits/10/bin/*/x64/d3dcompiler_47.dll")
    list(SORT dxbc_dlls ORDER DESCENDING)
    if(dxbc_dlls)
        list(GET dxbc_dlls 0 dxbc_dll_path)
    elseif(EXISTS "C:/Windows/System32/d3dcompiler_47.dll")
        set(dxbc_dll_path "C:/Windows/System32/d3dcompiler_47.dll")
    endif()
endif()

add_test(NAME dxbc_emit_val
    COMMAND ${CMAKE_COMMAND} -DCTIL=$<TARGET_FILE:ctil> -DFXC=${XSPE_FXC}
        -DDXBCVAL=${dxbc_val_target} -DDXBC_DLL=${dxbc_dll_path}
        "-DINPUT=${XSPE_CORE};${XSPE_DXBC};${dxbc_dir}/emit.lisp"
        -DOUT=${CMAKE_CURRENT_BINARY_DIR}/dxbc
        -DEXPECTED=${XSPE_GOLDEN_DIR}/dxbc_emit_val.dxbc
        -DACCEPT=${XSPE_ACCEPT} -P ${dxbc_dir}/emitval.cmake)
set_tests_properties(dxbc_emit_val PROPERTIES LABELS golden)

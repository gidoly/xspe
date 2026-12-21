# SPDX-License-Identifier: GPL-3.0-or-later
# The Wii machine (src/sys/wii on src/sys/gc), in a build of it (XSPE_MACHINE=wii: Broadway CPU
# model broadway, MEM2 at 10000000h, Hollywood MMIO and minimal synchronous IOS HLE):
# - wii_dev: MEM2, Broadway high BATs, Hollywood registers and IOS IPC on hand-made cases;
# - wii_low / lower_wii_low: an assembled Broadway DOL boots, checks PVR, executes code from MEM2,
#   issues IOS IPC calls with external IRQ handling, and renders a 4-bar XFB in MEM2;
# - wii_rec / wii_rec_same: an assembled .dol run by the wii binary (interpreted and recompiled).
if(XSPE_MACHINE STREQUAL "wii")
    set(wii_t ${CMAKE_CURRENT_LIST_DIR})
    set(wii_lisp ${XSPE_CORE} ${XSPE_BUILD_LISP} ${XSPE_LIB} ${XSPE_PPC_MACHINE} ${XSPE_GX} ${XSPE_GC} ${XSPE_WII})
    xspe_eval_test(wii_dev ${wii_lisp} ${wii_t}/dev.lisp)
    xspe_eval_test(wii_dsp_aidma ${wii_lisp} ${wii_t}/dsp_aidma.lisp)
    xspe_eval_test(wii_si_exi ${wii_lisp} ${wii_t}/si_exi.lisp)
    xspe_eval_test(wii_bus_mmio ${wii_lisp} ${wii_t}/bus_mmio.lisp)
    xspe_eval_test(wii_vi_pi ${wii_lisp} ${wii_t}/vi_pi.lisp)
    xspe_eval_test(wii_gx_pe_irq ${wii_lisp} ${wii_t}/gx_pe_irq.lisp)
    xspe_eval_test(wii_disc ${wii_lisp} ${wii_t}/disc.lisp)
    xspe_eval_test(wii_di_ext ${wii_lisp} ${wii_t}/di_ext.lisp)
    xspe_eval_test(wii_ios ${wii_lisp} ${wii_t}/ios.lisp)
    xspe_eval_test(wii_es_ext ${wii_lisp} ${wii_t}/es_ext.lisp)
    xspe_eval_test(wii_bt ${wii_lisp} ${wii_t}/bt.lisp)
    xspe_eval_test(wii_bt_ext ${wii_lisp} ${wii_t}/bt_ext.lisp)
    xspe_eval_test(wii_bt_classic ${wii_lisp} ${wii_t}/bt_classic.lisp)
    xspe_eval_test(wii_bt_mplus ${wii_lisp} ${wii_t}/bt_mplus.lisp)
    xspe_eval_test(wii_bt_board ${wii_lisp} ${wii_t}/bt_board.lisp)
    xspe_eval_test(wii_bt_guitar ${wii_lisp} ${wii_t}/bt_guitar.lisp)
    xspe_eval_test(wii_net_crypto ${wii_lisp} ${wii_t}/net_crypto.lisp)
    xspe_eval_test(wii_ssl ${wii_lisp} ${wii_t}/ssl.lisp)
    xspe_eval_test(wii_wd ${wii_lisp} ${wii_t}/wd.lisp)
    xspe_eval_test(wii_so ${wii_lisp} ${wii_t}/so.lisp)
    xspe_eval_test(wii_kd_time ${wii_lisp} ${wii_t}/kd_time.lisp)
    xspe_eval_test(wii_wbfs ${wii_lisp} ${wii_t}/wbfs.lisp)
    xspe_eval_test(wii_sdio ${wii_lisp} ${wii_t}/sdio.lisp)
    xspe_eval_test(wii_kbd ${wii_lisp} ${wii_t}/kbd.lisp)
    xspe_eval_test(wii_stm_usb ${wii_lisp} ${wii_t}/stm_usb.lisp)
    xspe_eval_test(wii_hw_fs ${wii_lisp} ${wii_t}/hw_fs.lisp)
    xspe_eval_test(wii_hw_alarm_crypto ${wii_lisp} ${wii_t}/hw_alarm_crypto.lisp)
    xspe_eval_test(wii_hw_gpio ${wii_lisp} ${wii_t}/hw_gpio.lisp)
    xspe_eval_test(wii_hw_ipc_resets ${wii_lisp} ${wii_t}/hw_ipc_resets.lisp)
    xspe_eval_test(wii_low ${wii_lisp} ${wii_t}/low.lisp ${wii_t}/run.lisp)
    xspe_lower_test(wii_low ${wii_lisp} ${wii_t}/low.lisp)
endif()
if(XSPE_MACHINE STREQUAL "wii" AND TARGET ${XSPE_PREFIX})
    find_program(XSPE_LLVM_MC llvm-mc)
    find_program(XSPE_LLVM_OBJCOPY llvm-objcopy)
    if(NOT XSPE_LLVM_MC OR NOT XSPE_LLVM_OBJCOPY)
        message(STATUS "wii_rec, wii_rec_same: not registered, they need llvm-mc and llvm-objcopy")
    else()
        set(wii_out ${CMAKE_CURRENT_BINARY_DIR}/wii)
        add_test(NAME wii_dol COMMAND ${CMAKE_COMMAND} -DMC=${XSPE_LLVM_MC} -DOBJCOPY=${XSPE_LLVM_OBJCOPY}
            -DSRC=${CMAKE_CURRENT_LIST_DIR} -DOUT=${wii_out} -P ${CMAKE_CURRENT_LIST_DIR}/mkdol.cmake)
        set_tests_properties(wii_dol PROPERTIES FIXTURES_SETUP wii_dol)
        add_test(NAME wii_rec COMMAND $<TARGET_FILE:${XSPE_PREFIX}> --headless --no-gpu --deterministic --frames 4
            --peek 0x10200000 ${wii_out}/prog.dol)
        set_tests_properties(wii_rec PROPERTIES FIXTURES_REQUIRED wii_dol
            PASS_REGULAR_EXPRESSION "peek 10200000 00087102\npeek 10200004 00000021\npeek 10200008 04000001\npeek 1020000C 00000000\npeek 10200010 0000012C\npeek 10200014 600D600D")
        if(XSPE_MACHINE_REC_PAIRS AND NOT XSPE_MACHINE_INTERP)
            add_test(NAME wii_rec_same COMMAND ${CMAKE_COMMAND} -DKIT=$<TARGET_FILE:${XSPE_PREFIX}>
                -DROMS=${wii_out}/prog.dol -DFRAMES=4 "-DARGS=--frame-hash;1"
                -P ${PROJECT_SOURCE_DIR}/tests/sys/gba/same.cmake)
            set_tests_properties(wii_rec_same PROPERTIES FIXTURES_REQUIRED wii_dol)
        endif()
    endif()
endif()

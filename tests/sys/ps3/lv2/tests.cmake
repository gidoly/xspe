# SPDX-License-Identifier: GPL-3.0-or-later
# HLE firmware: SHA-1/NIDs, the calling convention and dispatchers, LV2 and
# sysPrxForUser, the libraries. Each checks itself (an error shows in the
# golden output as the exit status).
set(hle_tests ${CMAKE_CURRENT_LIST_DIR})
# The kit's --watch refuses a malformed value, naming it.
if(TARGET ${XSPE_PREFIX} AND XSPE_MACHINE STREQUAL "ps3")
    add_test(NAME kit_watch_cli
        COMMAND ${CMAKE_COMMAND} -DKIT=$<TARGET_FILE:${XSPE_PREFIX}> -P ${hle_tests}/watchcli.cmake)
    # the scheduler a run picks: host threads, or with --deterministic the deterministic one
    add_test(NAME kit_threads
        COMMAND ${CMAKE_COMMAND} -DKIT=$<TARGET_FILE:${XSPE_PREFIX}> -DHOST=${XSPE_THREADS_HOST} -DMODE=${XSPE_MODE}
            -P ${hle_tests}/threadsopt.cmake)
endif()

# All below load LV2's libraries, which an lle build does not have (src/sys/ps3/machine.cmake).
if(XSPE_MODE STREQUAL "lle")
    return()
endif()
foreach(t nid calls libs trap audio game sync2 csync save gcm sysdev pngdec jpgdec match mmap rtc net nodevice np osk spurs spurswkl spuwaits flash statecheck lsnotify liblv2 lv2ext rec vsh vblankhz)
    xspe_eval_test(hle_${t} ${XSPE_CORE} ${XSPE_LIB} ${XSPE_PPC} ${XSPE_SPU} ${XSPE_RSX} ${XSPE_LV2} ${hle_tests}/check.lisp ${hle_tests}/${t}.lisp)
endforeach()

# The mmapper's areas in a build whose 32-bit host has addresses for fewer than the console.
xspe_eval_test(hle_areas32 ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/tests/core/hostmap-build.lisp ${XSPE_LIB} ${XSPE_PPC} ${XSPE_SPU} ${XSPE_RSX} ${XSPE_LV2}
    ${hle_tests}/check.lisp ${hle_tests}/areas32.lisp)

# cellAudio platform deadlines, proportional catch-up, drift-free forget, and unlocked host output.
xspe_eval_test(hle_audioper ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/tests/sched/hostmode.lisp ${XSPE_LIB} ${XSPE_PPC} ${XSPE_SPU} ${XSPE_RSX} ${XSPE_LV2}
    ${hle_tests}/check.lisp ${hle_tests}/audioper.lisp)

# Unlocked host FS I/O under host-thread scheduler: lock release, deferred close, and deterministic fallback.
xspe_eval_test(hle_fsunlock ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/tests/sched/hostmode.lisp ${XSPE_LIB} ${XSPE_PPC} ${XSPE_SPU} ${XSPE_RSX} ${XSPE_LV2}
    ${hle_tests}/check.lisp ${hle_tests}/fsunlock.lisp)

# The firmware's flash codecs: an SPU's call decoded in its turn, on host threads with the machine lock let go.
xspe_eval_test(hle_codec ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/tests/sched/hostmode.lisp ${XSPE_LIB} ${XSPE_PPC} ${XSPE_SPU} ${XSPE_RSX} ${XSPE_LV2}
    ${hle_tests}/check.lisp ${hle_tests}/codec.lisp)

# Default-off RSX-WORK inline check (#5288) and threaded vblank->flip visibility ordering (#5169).
xspe_eval_test(hle_gcmstream ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/tests/sched/hostmode.lisp ${XSPE_LIB} ${XSPE_PPC} ${XSPE_SPU} ${XSPE_RSX} ${XSPE_LV2}
    ${hle_tests}/check.lisp ${hle_tests}/gcmstream.lisp)

# SPURS non-nested line locks, SPU event mailboxes, restart cleanup, event queue destroy with SPU waiters, and mfc-later-p.
xspe_eval_test(hle_spurslock ${XSPE_CORE} ${PROJECT_SOURCE_DIR}/tests/sched/hostmode.lisp ${XSPE_LIB} ${XSPE_PPC} ${XSPE_SPU} ${XSPE_RSX} ${XSPE_LV2}
    ${hle_tests}/check.lisp ${hle_tests}/spurslock.lisp)

# The flip log: a line per flip with the RSX's counts and the time each part spent.
xspe_eval_test(hle_timeline ${XSPE_CORE} ${XSPE_LIB} ${XSPE_PPC} ${XSPE_SPU} ${XSPE_RSX} ${XSPE_LV2} ${hle_tests}/check.lisp
    ${hle_tests}/timeline.lisp)
# The watch on guest memory: a PPU thread's stores, an SPU's DMA put, a write beside the range.
xspe_eval_test(hle_watch ${XSPE_CORE} ${XSPE_LIB} ${XSPE_PPC} ${XSPE_SPU} ${XSPE_RSX} ${XSPE_LV2} ${hle_tests}/check.lisp
    ${hle_tests}/schedprg.lisp ${hle_tests}/watch.lisp)
# Atomic increments of four threads with lwarx and stwcx. (casprg.lisp), and
# with an SPU's getllar and putllc on the same line (spucas.lisp).
xspe_eval_test(hle_cas ${XSPE_CORE} ${XSPE_LIB} ${XSPE_PPC} ${XSPE_SPU} ${XSPE_RSX} ${XSPE_LV2} ${hle_tests}/check.lisp
    ${hle_tests}/schedprg.lisp ${hle_tests}/casprg.lisp ${hle_tests}/spucas.lisp ${hle_tests}/spuhost.lisp
    ${hle_tests}/sputhrprg.lisp ${hle_tests}/cas.lisp)

# The scheduler: multi-thread programs and every LV2 synchronization object.
# Two PPU threads over libnet's loopback: a recv that waits for the other thread's send, one SO_RCVTIMEO ends.
xspe_eval_test(hle_netwait ${XSPE_CORE} ${XSPE_LIB} ${XSPE_PPC} ${XSPE_SPU} ${XSPE_RSX} ${XSPE_LV2} ${hle_tests}/check.lisp
    ${hle_tests}/schedprg.lisp ${hle_tests}/netprg.lisp)
xspe_eval_test(hle_sched ${XSPE_CORE} ${XSPE_LIB} ${XSPE_PPC} ${XSPE_SPU} ${XSPE_RSX} ${XSPE_LV2} ${hle_tests}/check.lisp
    ${hle_tests}/schedprg.lisp ${hle_tests}/sched.lisp)

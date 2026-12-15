# SPDX-License-Identifier: GPL-3.0-or-later
# XSPE_THREADS (sched or host) chose the guest threads' scheduler at
# configure time until a kit carried both: now each run picks one
# (--deterministic the deterministic scheduler, host threads otherwise;
# src/core/sched/README.md), and the build's switch is threads-host
# (XSPE_THREADS_HOST: whether the kit carries host threads at all). A value
# of the old key, given or left in a tree's cache, is read and mapped to the
# switch with a note, and leaves the cache, so the note shows once.
macro(xspe_threads_map)
    if(DEFINED CACHE{XSPE_THREADS})
        set(xt_given "$CACHE{XSPE_THREADS}")
        if(xt_given STREQUAL "host")
            set(xt_to ON)
            set(xt_what "this build carries host threads, and a run uses them unless --deterministic")
        elseif(xt_given STREQUAL "sched")
            set(xt_to OFF)
            string(CONCAT xt_what "this build carries the deterministic scheduler alone; -UXSPE_THREADS_HOST takes "
                "the machine's default (ON for ps3 and nx, where --deterministic picks the deterministic scheduler)")
        else()
            message(FATAL_ERROR "XSPE_THREADS=${xt_given} is neither host nor sched, the two values it took. The build's "
                "switch is now XSPE_THREADS_HOST: ON carries host threads (a run uses them unless --deterministic), "
                "OFF the deterministic scheduler alone")
        endif()
        if(DEFINED CACHE{XSPE_THREADS_HOST})
            set(xt_new "$CACHE{XSPE_THREADS_HOST}")
            if((xt_new AND NOT xt_to) OR (xt_to AND NOT xt_new))
                message(FATAL_ERROR "XSPE_THREADS=${xt_given} maps to XSPE_THREADS_HOST=${xt_to}, and "
                    "XSPE_THREADS_HOST=${xt_new} is given too: keep one (-UXSPE_THREADS drops the old key)")
            endif()
        endif()
        set(XSPE_THREADS_HOST ${xt_to} CACHE BOOL
            "the kit carries host threads (src/core/sched/host.lisp): a run uses them unless --deterministic" FORCE)
        message(NOTICE "XSPE_THREADS=${xt_given} is read as XSPE_THREADS_HOST=${xt_to}: ${xt_what}. "
            "XSPE_THREADS leaves the cache.")
        unset(XSPE_THREADS CACHE)
    endif()
endmacro()

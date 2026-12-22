;;;; package.lisp - the SCHED package: the thread machinery that the OS HLE areas share.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One machinery for the guest threads of every OS that the kit emulates at
;;;; a high level (src/core/sched/README.md): the thread table, the virtual clock,
;;;; blocking and waking on sync objects, and the run loop. LV2
;;;; (src/sys/ps3/lv2) and Horizon's kernel (src/os/horizon/kernel) use it.
;;;; Each system keeps its policy (priorities, core masks, the bodies of its
;;;; calls) and gives it to the machinery through the OS- hooks (hooks.lisp).

(defpackage :sched
  (:use :cl :core)
  (:export
    ;; the table (table.lisp)
    #:thread-max #:thread-free #:thread-created #:thread-ready #:thread-waiting #:thread-zombie
    #:wait-none #:no-deadline
    #:*thr-state* #:*thr-fresh* #:*thr-wait* #:*thr-mark* #:*thr-wobj* #:*thr-deadline* #:*thr-seq*
    #:*thr-stamp* #:*thr-warg0* #:*thr-warg1* #:*thr-warg2* #:*thr-prio* #:*thr-core* #:*thr-mask*
    #:*thr-host* #:*thr-current* #:*thr-waiting-bits* #:*thr-ready-bits* #:*thr-ready-dirty* #:*thr-marked-bits*
    #:*thr-wait-buckets*
    #:*sched-seq* #:*sched-switch* #:sched-threads-reset
    #:unit-max #:*unit-host* #:*unit-running* #:*unit-parked*
    ;; the clock (table.lisp)
    #:*sched-steps* #:*clock-skip-steps* #:*clock-ipus* #:clock-steps #:clock-now #:clock-now-up #:clock-ticks
    #:clock-advance-to #:clock-skip #:clock-deadline #:define-machine-state
    #:clock-reset
    ;; the hooks a system defines again (hooks.lisp)
    #:os-setup #:os-call-p #:os-call #:os-call-weak #:os-call-not-weak #:os-step #:os-fault-p #:os-set-result #:os-timeout #:os-pick
    #:os-tick #:os-expire #:os-next-deadline #:os-slice-begin #:os-slice-done #:os-exit-p #:os-busy-p
    #:os-idle-run #:os-stall-dump #:*sched-dump* #:os-units-dispatch #:os-unit-ready-p #:os-unit-recheck #:os-unit-begin #:os-unit-run
    #:os-unit-end #:os-host-core-limit
    ;; blocking and waking (wait.lisp)
    #:sched-block #:sched-wait-bit-set #:sched-wait-bit-clear #:sched-waiting-bits-any-p
    #:sched-wait-bucket #:sched-wait-bucket-set #:sched-wait-bucket-clear
    #:sched-ready-bit-set #:sched-ready-bit-clear #:sched-ready-bits-sync
    #:sched-mark-bit-set #:sched-mark-bit-clear #:sched-mark-set
    #:sched-signal #:sched-resume #:sched-requeue #:sched-wake #:sched-earlier #:sched-waiter
    #:sched-waiters #:sched-clear-marks #:sched-kill-all #:sched-runs-before #:sched-waiting-p
    ;; the run (run.lisp, host.lisp)
    #:sched-stop-max-steps #:sched-stop-exception #:sched-stop-hle-todo #:sched-stop-hle-unknown
    #:sched-stop-syscall-todo #:sched-stop-syscall-unknown #:sched-stop-exit #:sched-stop-deadlock
    #:sched-stop-running
    #:*sched-quantum* #:*sched-stop* #:*sched-ran* #:*sched-stamp* #:*sched-last* #:*sched-idle*
    #:*sched-until* #:sched-stop-thread #:sched-reset #:sched-expire #:sched-next-deadline #:sched-budget #:sched-slice
    #:sched-loop #:sched-host-mode-p #:*sched-host* #:sched-unit-wake #:sched-unit-locked #:sched-stop-world
    #:sched-resume-world #:*thr-held-core* #:sched-host-core-waiters-p #:sched-host-core-keep-p #:sched-host-quantum #:sched-host-spawn
    #:*sched-spawn-pending* #:sched-spawn-arm #:sched-host-start-needed-p #:sched-ready-p
    #:sched-host-need-yield-p #:sched-host-unlock-step #:sched-host-relock-step #:sched-host-yield-wait
    ;; the host's threads (hosts.lisp)
    #:host-sched-usec #:host-sched-lock #:host-sched-unlock #:host-sched-self #:host-sched-held
    ;; calls without the machine lock (host.lisp)
    #:sched-weak-held-p #:sched-self #:*thr-weak*
    ;; solver-driven concurrency, syncpoint & lock diversification (conc.lisp)
    #:+sched-conc-kinds-max+ #:+sched-conc-lock-slot+
    #:*sched-conc-table* #:*sched-conc-state* #:*sched-conc-calibrated*
    #:*sched-conc-exec-packed* #:*sched-conc-lock-mode*
    #:*sched-conc-slot-lock-mode* #:*sched-conc-slot-weak-probe*
    #:*sched-conc-spin-hits* #:*sched-conc-futex-sleeps*
    #:*sched-conc-weak-hits* #:*sched-conc-weak-upgrades* #:*sched-conc-weak-bypasses* #:*sched-conc-pinned*
    #:sched-conc-reset #:sched-conc-calibrate #:sched-conc-set-kind-hint #:sched-conc-set-cluster
    #:sched-conc-tier-add #:sched-conc-topology
    #:sched-conc-select-exec #:sched-conc-host-threads #:sched-conc-role-first #:sched-conc-role-end
    #:sched-conc-pin-thread
    #:sched-conc-observe-wait #:sched-conc-pick-sync-way #:sched-conc-sync-spin-budget
    #:sched-conc-lock-slot #:sched-conc-lock-mode
    #:sched-conc-try-weak-p #:sched-conc-observe-lock-turn))

;;;; package.lisp - the OS.HORIZON.KERNEL package: Horizon's kernel, high-level emulated.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The threads and their synchronization of Horizon's kernel
;;;; (src/os/horizon/kernel/README.md), on the thread machinery (src/core/sched):
;;;; the SVCs that create, start, end and schedule threads, the mutexes and
;;;; condition variables of guest memory (address arbitration),
;;;; WaitSynchronization, and the events and shared memory the services
;;;; keep. The SVCs' registers come from the table the build
;;;; generates from ScarletNX's hos.svc (svcdef.lisp).

(defpackage :os.horizon.kernel
  (:use :cl :core :lib :isa.a64 :os.horizon :sched)
  (:export
    ;; the kernel's results (thread.lisp)
    #:rc-ok #:rc-invalid-address #:rc-out-of-resource #:rc-invalid-current-memory #:rc-invalid-priority
    #:rc-invalid-core-id #:rc-invalid-handle #:rc-invalid-pointer #:rc-invalid-combination #:rc-timed-out
    #:rc-out-of-range #:rc-invalid-enum-value #:rc-invalid-state #:rc-out-of-handles #:rc-not-found
    #:rc-session-closed #:rc-message-too-large #:rc-invalid-size #:rc-invalid-new-memory-permission
    ;; the threads (thread.lisp)
    #:*k-cpu* #:*k-tls* #:*k-id* #:proc32-p #:k-reg #:k-set-reg #:k-pc #:k-lr #:k-sp #:k-exc
    #:vm-alloc-map #:kernel-reset #:kernel-boot #:kernel-run #:*k-exit* #:thread-handle #:thread-current-core
    ;; the handles (thread.lisp): the kinds, and what another kind's area uses
    #:handle-max #:handle-none #:handle-thread #:handle-session #:handle-new-kind #:handle-object #:handle-close
    #:handle-closed #:handle-server-session #:handle-client-session #:handle-light-server-session
    #:handle-light-client-session #:handle-server-port #:handle-client-port #:ksess-send
    #:kport-connect-named #:*ksess-new-cli*
    ;; events (event.lisp) and shared memory (shmem.lisp), which the services keep and hand out
    #:handle-event #:handle-wevent #:event-max #:event-new #:event-new-handle #:event-new-writable #:event-give #:event-signal #:event-clear
    #:event-signaled-p #:event-unref #:sync-waiting-event-p #:event-signal-hook
    #:handle-shmem #:shm-max #:shm-new #:shm-new-handle #:shm-at #:shm-mapped-at #:shm-unref #:shm-map-free
    #:+pl-shm-size+ #:+pl-fonts+ #:*pl-off* #:*pl-size* #:*pl-shm* #:pl-make #:pl-reset
    #:host-time-usec #:+time-deterministic-epoch+
    #:handle-tmem #:tmem-max #:tmem-at #:tmem-size #:tmem-ref #:tmem-unref
    ;; the memory map (vmem.lisp): the check of an IPC user buffer, the heap a program sets and the line the end of a
    ;; run gives it
    #:vm-ipc-user-buffer #:vm-mapped #:vm-mapped-run #:vm-gpu-sharable-p #:vm-heap-set #:vm-say-heap #:vm-state-loaded
    ;; the process's code views (codemem.lisp) and the process's handle (info.lisp), for ldr:ro's NROs and NRRs;
    ;; the code that goes with an unload (thread.lisp)
    #:cm-map-code #:cm-unmap-code #:cm-find-free #:cm-set-code-perm #:info-process-handle-p #:perm-none #:perm-r
    #:perm-rw #:perm-rx #:os-code-gone
    ;; the SVCs (svc.lisp, dispatch.lisp)
    #:defsvc #:svc-dispatch #:svc-registers-gone #:*k-svc-switched*
    ;; what the nn hooks (src/os/horizon/nn) describe their functions with: the trap, the threads' handles,
    ;; the words of mutexes and condition variables and their waits (thread.lisp, sync.lisp)
    #:+hook-trap+ #:hook-trap #:hook-trap-weak #:hook-weak-allow-p #:hook-install #:hook-restore
    #:hook-suspend-save #:hook-suspend-restore #:ipc-suspend-save #:ipc-suspend-restore
    #:horizon-without-machine #:*k-todo*
    #:nn-audio-tick #:nn-audio-next-deadline #:os-run #:os-run-host #:os-stack-sync #:os-weak-call #:*k-handle* #:*k-svc-pc* #:+handle-wait+
    #:word-cas #:mutex-wait #:mutex-hand-on #:mutex-hand-on-word #:cv-take-mutex #:lock-tag-live-p #:say-lock-taken
    #:thread-object #:addr-wake #:addr-signal #:cv-signal #:ns-usec #:wait-sleep #:wait-lock #:wait-cv #:wait-addr #:+cores+
    ;; a request that waits in the kernel (thread.lisp): the services park it, IPC writes no reply then
    #:wait-request #:request-park #:request-late-p #:request-resume #:do-parked-requests #:*k-parked*
    #:*k-late*))

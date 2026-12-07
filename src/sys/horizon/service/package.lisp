;;;; package.lisp - the SYS.HORIZON.SERVICE package: Horizon's services, the bodies of their IPC commands.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each service is a file of DEFSERVICE forms (src/sys/horizon/ipc/iface.lisp)
;;;; on the interface table that tools/swipcgen generates from ScarletNX's
;;;; .swipc files (src/sys/horizon/service/README.md). The IPC area serves
;;;; the requests and makes the dispatch from these bodies.

(defpackage :sys.horizon.service
  (:use :cl :core :lib :isa.a64 :isa.sm53 :sys.horizon :sched :sys.horizon.kernel :sys.horizon.ipc
        :sys.horizon.fs)
  (:export
    ;; the results (sm.lisp, set.lisp)
    #:rc-sm-invalid-name #:rc-sm-not-registered #:rc-sm-not-allowed #:rc-set-language-out-of-range
    ;; the system's settings (set.lisp)
    #:*set-language*
    ;; nvdrv syncpoint allocator (nvdrv.lisp)
    #:nv-syncpt-alloc #:nv-syncpt-free))

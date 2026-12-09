;;;; package.lisp - the SYS.HORIZON.NN package: the SDK's functions that the kit describes, its nn hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A hook takes a function that a program's module exports (nn::os's
;;;; locks, the C library's, the allocators') at its entry, and does what
;;;; the function does, on the guest's own data, with the kernel's waits
;;;; (src/sys/horizon/nn/README.md). The declarations come from ScarletNX's
;;;; .hook files (gen/hooks.lisp, from tools/hookgen); the bodies are
;;;; DEFHOOK forms.

(defpackage :sys.horizon.nn
  (:use :cl :core :lib :isa.a64 :sys.horizon :sched :sys.horizon.kernel)
  (:export
    ;; the forms (hook.lisp, gen/hooks.lisp)
    #:defhook-family #:defhook-struct #:defhook-decl #:defhook #:field #:struct-size
    ;; a body's helpers (hook.lisp)
    #:hook-tag #:hook-block #:hook-block-resume #:hook-resumed #:hook-woke #:hook-retry #:hook-original
    ;; the install, dynamic resolution and counts (dispatch.lisp)
    #:hook-install #:hook-trap #:hook-call-guest #:hook-resolve-stub #:hook-lookup-trace #:+hook-entries+ #:*hook-sites* #:*hook-site-addr*
    #:*hook-site-entry* #:*hook-calls* #:*hook-missed* #:*hook-undescribed* #:*hook-aliases*
    #:*hook-no-original* #:*hook-full* #:hook-say-name))

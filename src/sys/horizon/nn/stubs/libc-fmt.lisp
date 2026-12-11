;;;; libc-fmt.lisp - the nn functions of the family libc-fmt with no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; Each function a DEFHOOK with no body (../hook.lisp): its prototype, and the versions it holds for; its own
;;;; code runs. First taken from ScarletNX's .hook files ([SCARLETNX]).
;;;; putchar stays undescribed so its own code runs (tested by horizon_nn_run).

(in-package :sys.horizon.nn)

(defhook libc-putchar "putchar"
  :family libc-fmt :ret :i32 :args ((ch :i32)))

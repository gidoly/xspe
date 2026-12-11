;;;; libc-wide.lisp - the nn functions of the family libc-wide with no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; Each function a DEFHOOK with no body (../hook.lisp): its prototype, and the versions it holds for; its own
;;;; code runs. First taken from ScarletNX's .hook files ([SCARLETNX]).

(in-package :sys.horizon.nn)

(defhook libc-wcstod "wcstod"
  :family libc-wide :ret :f64 :args ((s :addr) (end :addr)))

(defhook libc-wcstof "wcstof"
  :family libc-wide :ret :f32 :args ((s :addr) (end :addr)))

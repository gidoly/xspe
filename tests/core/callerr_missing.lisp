;;;; callerr_missing.lisp - defcall must reject omitted side-effect keys, naming what was given and required.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defstruct (ecall (:conc-name ecall-))
  (pc 0 :type (unsigned-byte 16)))

;; Missing :memory -> must fail naming :memory and required keys
(defcall bad-missing-mem (cpu ecall) ((ch u7)) u32
  (:channels nil
   :blocking nil
   :registers nil
   :flags nil
   :end-block t)
  ch)

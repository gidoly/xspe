;;;; callerr_slot.lisp - defcall must reject undeclared state slots, naming slot given and slots in effect.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defstruct (ecall2 (:conc-name ecall2-))
  (pc 0 :type (unsigned-byte 16))
  (status 0 :type (unsigned-byte 32)))

;; Unknown channel slot NONEXISTENT -> must fail naming NONEXISTENT and slots in effect
(defcall bad-slot (cpu ecall2) ((ch u7)) u32
  (:memory nil
   :channels (:read (nonexistent) :write nil)
   :blocking nil
   :registers nil
   :flags nil
   :end-block t)
  ch)

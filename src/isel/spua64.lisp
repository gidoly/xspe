;;;; spua64.lisp - SPU -> A64: thin generic DEFINSN client over front.lisp and the derived A64 NEON/FP host layer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(spu-a64-search spu-a64-tilings spu-a64-tilings-of verify-spu-a64
            prove-spu-a64-variant prove-spu-a64 print-spu-a64 print-spu-a64-proofs))

  (defvar *spu-a64-tilings* nil
    "precomputed SPU -> A64 plans when generated or cached in this process")

  ;; FPSCR double rounding modes (bits 104-107, src/isa/spu/float.lisp's DP-RM): 0 = round to nearest even,
  ;; the SPU's reset value (same seed as spux86.lisp).
  (defparameter *spu-a64-seeds* '((fpscr 104 4 0)))

  (defun spu-a64-search (&optional names (strategy :cover) &key (part 0) (parts 1))
    "SPU -> A64 variants via the generic DEFINSN front (GUEST-SEARCH)"
    (guest-search 'isa.spu::spu (isel-host :a64) :names names :strategy strategy :seeds *spu-a64-seeds*
                  :part part :parts parts))

  (defun spu-a64-tilings ()
    "SPU-A64-SEARCH's result, cached via PAIR-SEARCH"
    (or *spu-a64-tilings* (pair-search "SPU -> A64" #'spu-a64-search)))

  (defun spu-a64-tilings-of (&optional names)
    (if names
        (pair-search (format nil "SPU -> A64:~{ ~(~A~)~}" names) (lambda () (spu-a64-search names)))
        (spu-a64-tilings)))

  (defun verify-spu-a64 (name variant samples)
    (verify-guest-variant 'isa.spu::spu (isel-host :a64) name variant samples))

  (defun prove-spu-a64-variant (name variant)
    (prove-guest-variant 'isa.spu::spu (isel-host :a64) name variant))

  (defun prove-spu-a64 (&optional (tilings (spu-a64-tilings)))
    (prove-guest-tilings 'isa.spu::spu (isel-host :a64) tilings))

  (defun print-spu-a64 (&optional (samples 0) names)
    (print-guest-tilings 'isa.spu::spu (isel-host :a64)
                         (spu-a64-tilings-of names)
                         :samples samples))

  (defun print-spu-a64-proofs (&optional names)
    (print-guest-proofs "spu -> a64" 'isa.spu::spu (isel-host :a64)
                        (spu-a64-tilings-of names))))

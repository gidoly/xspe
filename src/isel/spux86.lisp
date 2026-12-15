;;;; spux86.lisp - SPU -> x86-64: first 128-bit / secondary-space client of the generic front (front.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(spu-x86-search spu-x86-tilings spu-x86-tilings-of verify-spu-x86 prove-spu-variant
            prove-spu-x86 print-spu-x86 print-spu-x86-proofs dump-spu-x86-tilings))

  (defvar *spu-x86-tilings* nil
    "precomputed SPU -> x86-64 plans when generated at build time")

  ;; the FPSCR's double rounding modes, a slice's two bits each (bits 104-107 read as one:
  ;; src/isa/spu/float.lisp's DP-RM), 0, round to nearest even, as the SPU starts and as no game
  ;; seen changes them (the seeds of front.lisp, as the PPU's FPSCR[RN])
  (defparameter *spu-seeds* '((fpscr 104 4 0)))

  (defun spu-x86-search (&optional names (strategy :best) &key (part 0) (parts 1))
    "SPU -> x86-64 variants via the generic DEFINSN front (GUEST-SEARCH)"
    (guest-search 'isa.spu::spu (isel-host :x86) :names names :strategy strategy :seeds *spu-seeds*
                  :part part :parts parts))

  (defun spu-x86-tilings ()
    "SPU-X86-SEARCH's result, from the build's file when there is one, its search limited (PAIR-SEARCH)"
    (or *spu-x86-tilings* (pair-search "SPU -> x86-64" #'spu-x86-search)))

  (defun spu-x86-tilings-of (&optional names)
    "SPU-X86-TILINGS, or with NAMES the plans of those instructions alone, through the build's search
     cache too (PAIR-SEARCH): a test that asks for them again, or runs again on the same inputs, reads
     them back instead of searching again"
    (if names
        (pair-search (format nil "SPU -> x86-64:~{ ~(~A~)~}" names) (lambda () (spu-x86-search names)))
        (spu-x86-tilings)))

  (defun verify-spu-x86 (name variant samples)
    (verify-guest-variant 'isa.spu::spu (isel-host :x86) name variant samples))

  (defun prove-spu-variant (name variant)
    (prove-guest-variant 'isa.spu::spu (isel-host :x86) name variant))

  (defun prove-spu-x86 (&optional (tilings (spu-x86-tilings)))
    (prove-guest-tilings 'isa.spu::spu (isel-host :x86) tilings))

  (defun print-spu-x86 (&optional (samples 0) names)
    (print-guest-tilings 'isa.spu::spu (isel-host :x86)
                         (spu-x86-tilings-of names)
                         :samples samples))

  (defun print-spu-x86-proofs (&optional names)
    (print-guest-proofs "spu -> x86-64" 'isa.spu::spu (isel-host :x86)
                        (spu-x86-tilings-of names)))

  (defun dump-spu-x86-tilings ()
    (dump-guest-tilings 'isel::*spu-x86-tilings* (spu-x86-search)
                        "spux86pl.lisp - the SPU -> x86-64 plans of this build. GENERATED.")))

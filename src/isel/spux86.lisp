;;;; spux86.lisp - SPU -> x86-64: the auto pair, every instruction searched, sampled and proved (autopair.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The SPU (src/isa/spu) as a guest and x86-64 as a host, the first 128-bit / secondary-space client of
;;;; the generic front (front.lisp). Its plans are the auto pair's: no list, each variant checked on samples
;;;; and proved by SAT. Its seed, the FPSCR's double-precision rounding modes (bits 104-107, 0 at reset:
;;;; round to nearest even), comes from the description (GUEST-SEEDS, seeds.lisp). It searches with :best
;;;; (each case's cheapest proved plan of the cover, the e-graph and enumeration: BEST-SEARCH-VARIANTS),
;;;; where the cover alone writes stop's STATUS dearer (an AND with a 64-bit mask, where an OR and an XOR
;;;; take short immediates). Each instruction's clock is an hour, the hour its suites get (*PAIR-SEARCH-LIMIT*,
;;;; tests/isel/tests.cmake): fms's search ends within the budget (12.5M steps) but past the default 900 s
;;;; on a loaded machine (906 s, and 246 s more for its proof, at a load of 15 to 20 on 12 CPUs).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(spu-x86-search spu-x86-tilings spu-x86-tilings-of verify-spu-x86 prove-spu-variant
            prove-spu-x86 print-spu-x86 print-spu-x86-proofs))

  (defvar *spu-x86-tilings* nil
    "SPU-X86-TILINGS, once known (a test sets it to the plans of some instructions alone)")

  (defun spu-x86-search (&optional names (strategy :best) &key (part 0) (parts 1))
    "SPU -> x86-64 variants via the generic DEFINSN front (GUEST-SEARCH), under the SPU's seeds"
    (guest-search 'isa.spu::spu (isel-host :x86) :names names :strategy strategy
                  :seeds (guest-seeds 'isa.spu::spu) :part part :parts parts))

  (defun spu-x86-tilings ()
    "the recompiler's plans: the auto pair's (SPUX86-PLANS, below), kept once in a run of ctil"
    (or *spu-x86-tilings* (setq *spu-x86-tilings* (spux86-plans))))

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
    "the plans of NAMES, or of every SPU instruction (one with none named among those not native: the auto
     pair's plans list only the planned)"
    (print-guest-tilings 'isa.spu::spu (isel-host :x86)
                         (if names
                             (spu-x86-tilings-of names)
                             (let ((plans (spu-x86-tilings)))
                               (loop for i in (isa-insn-list 'isa.spu::spu)
                                     collect (or (assoc (insn-name i) plans) (list (insn-name i))))))
                         :samples samples))

  (defun print-spu-x86-proofs (&optional names)
    (print-guest-proofs "spu -> x86-64" 'isa.spu::spu (isel-host :x86)
                        (spu-x86-tilings-of names))))

;; the recompiler's plans with no list; a kit searches them ahead (cmake/pairplans.cmake)
(define-auto-pair "spux86" :guest isa.spu::spu :host :x86 :var *spux86-auto* :strategy :best :limit 3600)

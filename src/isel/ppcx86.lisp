;;;; ppcx86.lisp - PowerPC -> x86-64: the auto pair, every instruction searched, sampled and proved (autopair.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The PPU (src/isa/ppc) as a guest and x86-64 as a host, a client of the generic front (front.lisp). Its
;;;; plans are the auto pair's: no list, each variant checked on samples and proved by SAT, its state as the
;;;; description declares it (GUEST-SLOTS, GUEST-FILES: FPSCR a slot, the FPRs and VRs files). Its seeds come
;;;; from the description too (GUEST-SEEDS, seeds.lisp): FPSCR[RN] at 0, and VSCR[NJ] at the value the
;;;; machine's system starts a thread with (src/sys/ps3/start.lisp: 1, LV2's), each plan guarded by them.
;;;; It searches with :best (each case's cheapest proved plan of the cover, the e-graph and enumeration), its
;;;; scalar instructions with the tiles of the pair without the VRs (:narrow-scalar, GUEST-SEARCH): with the
;;;; 128-bit set the cover finds costlier plans for some (lha, srad, cntlzw) or ones MCA prices dearer.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; for the recompiler (src/rec/ppc.lisp)
  (export '(ppu-x86-tilings ppu-writes ppu-guards print-ppu-x86))

  (defun ppu-effects (insn assume)
    "GUEST-EFFECTS of PPU instruction INSN under ASSUME, in the x86-64 host's terms"
    (guest-effects 'isa.ppc::ppu insn assume :host (isel-host :x86)))

  (defvar *ppu-x86-tilings* nil
    "PPU-X86-TILINGS, once known (a test sets it to the plans of some instructions alone)")

  (defun ppu-x86-tilings ()
    "the recompiler's plans: the auto pair's (PPCX86-PLANS, below), kept once in a run of ctil"
    (or *ppu-x86-tilings* (setq *ppu-x86-tilings* (ppcx86-plans))))

  (defmacro with-ppu-x86 (&body body)
    "BODY with the cover's hooks bound to the x86-64 host's table and the PPU"
    `(with-isel-host ((isel-host :x86))
       (let ((*static-p* #'static-p)
             (*uwidth-leaf* (guest-uwidth-leaf-for 'isa.ppc::ppu))
             (*pure-fns* (guest-readers 'isa.ppc::ppu))
             (*prove-isa* 'isa.ppc::ppu))
         ,@body)))

  (defun ppu-x86-search (&optional names (strategy :best))
    "PPU -> x86-64 variants via the generic DEFINSN front (GUEST-SEARCH), under the PPU's seeds"
    (guest-search 'isa.ppc::ppu (isel-host :x86)
                  :names names :strategy strategy :seeds (guest-seeds 'isa.ppc::ppu) :narrow-scalar t))

  (defun verify-ppu (name variant samples)
    (verify-guest-variant 'isa.ppc::ppu (isel-host :x86) name variant samples))

  (defun print-ppu-x86 (&optional (samples 0))
    (print-guest-tilings 'isa.ppc::ppu (isel-host :x86) (ppu-x86-tilings) :samples samples)))

;; the recompiler's plans with no list; a kit searches them ahead (cmake/pairplans.cmake)
(define-auto-pair "ppcx86" :guest isa.ppc::ppu :host :x86 :var *ppcx86-auto* :strategy :best :narrow-scalar t)

;;;; ppca64.lisp - PowerPC -> A64: thin client over the generic DEFINSN front (front.lisp), as ppcx86.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The PPU on the A64 host (a64.lisp): the same slots, files and seeds as the x86-64 pair, the host table
;;;; :a64. A PPU GPR is 64 bits and so is an A64 register, so no instruction is split (ppci386.lisp's halves);
;;;; the FPU and VMX have no A64 tiles yet, so their instructions stay in the interpreter, called from the block.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(ppu-a64-tilings ppu-a64-vec-tilings ppu-a64-search ppu-a64-vec-search print-ppu-a64))

  (defvar *ppu-a64-tilings* nil "the scalar integer plans, once searched in this process")
  (defvar *ppu-a64-vec-tilings* nil "the full integer + VMX/FP plans, once searched in this process")

  (defun ppu-a64-search (&optional names (strategy :cover) &key (part 0) (parts 1))
    "PPU -> A64 integer/scalar variants via the generic DEFINSN front (GUEST-SEARCH)"
    (guest-search 'isa.ppc::ppu (isel-host :a64)
                  :names names :strategy strategy
                  :slots *ppu-slots* :files '(fpr)
                  :extra-readers *ppu-extra-readers* :fpr-compat t :seeds *ppu-seeds* :narrow-scalar t
                  :part part :parts parts))

  (defun ppu-a64-vec-search (&optional names (strategy :cover) &key (part 0) (parts 1))
    "PPU -> A64 full variants (integer + scalar FP + VMX 128-bit NEON) via the generic DEFINSN front"
    (guest-search 'isa.ppc::ppu (isel-host :a64)
                  :names names :strategy strategy
                  :slots *ppu-slots* :files *ppu-files*
                  :extra-readers *ppu-extra-readers* :fpr-compat t :seeds *ppu-seeds* :narrow-scalar t
                  :part part :parts parts))

  (defun ppu-a64-tilings ()
    "PPU-A64-SEARCH's result"
    (or *ppu-a64-tilings* (setq *ppu-a64-tilings* (pair-search "PPU -> A64" #'ppu-a64-search))))

  (defun ppu-a64-vec-tilings ()
    "PPU-A64-VEC-SEARCH's result (integer + VMX/FP)"
    (or *ppu-a64-vec-tilings* (setq *ppu-a64-vec-tilings* (pair-search "PPU -> A64 (vec)" #'ppu-a64-vec-search))))

  (defun print-ppu-a64 (&optional (samples 0))
    (print-guest-tilings 'isa.ppc::ppu (isel-host :a64) (ppu-a64-tilings)
                         :samples samples :slots *ppu-slots* :files *ppu-files*
                         :extra-readers *ppu-extra-readers*)))

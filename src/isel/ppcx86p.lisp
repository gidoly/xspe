;;;; ppcx86p.lisp - PowerPC -> x86-64: every plan proved equal to PPU semantics (via front.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(prove-ppu-x86 print-ppu-x86-proofs))

  (defun prove-ppu-variant (name variant)
    (prove-guest-variant 'isa.ppc::ppu (isel-host :x86) name variant))

  (defvar *ppu-pinned* 0 "variants proved only under their own register numbers")

  (defun prove-ppu-x86 ()
    (multiple-value-bind (rows pinned)
        (prove-guest-tilings 'isa.ppc::ppu (isel-host :x86) (ppu-x86-tilings))
      (setq *ppu-pinned* pinned)
      rows))

  (defun print-ppu-x86-proofs ()
    (prove-report "ppu -> x86-64" (prove-ppu-x86))
    (format t "ppu -> x86-64: ~D proved only under the variant's register numbers~%" *ppu-pinned*)))

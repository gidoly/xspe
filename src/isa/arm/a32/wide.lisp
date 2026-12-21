;;;; wide.lisp - AArch32 in the low 32 bits of the wide space (XSPE_A32_WIDE).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded right after state.lisp (before any DEFA32 body expands) when the
;;;; build's machine sets XSPE_A32_WIDE (src/isa/arm/files.cmake). Only active
;;;; when the build carries :services (a Horizon kit or test that loads
;;;; build.lisp), so standalone ISA tests in tests/isa/arm/a32/ stay on flat memory.

(in-package :isa.a32)

(defmacro define-arm-wide-mem ()
  (when (build-has :services)
    '(defmem arm :order :le :addr-width 32 :space 32)))

(define-arm-wide-mem)

;;;; fmodelunsafe.lisp - the build's float model: unsafe (XSPE_FLOAT_MODEL, src/isel/files.cmake; docs/float.md, "The float model").
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One switch for every grv back end (i915's EU, the x86-64 CPU's, SPIR-V's), read when the kit is built:
;;;;   :exact   every float kind of grv.lisp is its core meaning, bit for bit; a host whose native form
;;;;            differs (gen 9's MATH) gets an exact sequence, or no plan
;;;;   :unsafe  the kinds marked :approx-ok (the non-primitive IEEE functions: fdiv, fsqrt, frcp, frsq,
;;;;            the transcendentals) take the host's fastest native form, with no exactness asked; FP
;;;;            contraction is free (grv.lisp's rules of :model :unsafe; fmad and ffma plan as either).
;;;;            The primitives (add sub mul fma, comparisons, conversions, min max) stay exact.
;;;; The first file of XSPE_ISEL_GRV, before grv.lisp: grv.lisp, grvrules.lisp and the back ends read it at build time.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *grv-float-model* :unsafe))

;;;; package.lisp - the REC package: the recompiler (guest code -> x86-64 machine code).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :rec
  (:use :cl :core :isel)
  (:export
    ;; the host register map (regmap.lisp)
    #:*rec-regmap* #:rec-reg
    ;; the run loop (run.lisp): a drop-in for the guest's run loop
    #:rec-run #:rec-run-one #:rec-run-until-hook #:rec-reset #:rec-step #:rec-translate
    #:*rec-blocks* #:*rec-native* #:*rec-fallback* #:rec-entered #:rec-linked #:*rec-enabled*
    #:rec-ran #:rec-ran-native #:*rec-resets* #:*rec-lock-waits* #:rec-say-fallbacks
    ;; the emitters made from the isel plans (gen.lisp)
    #:rec-native #:rec-ends-block-p #:rec-hook-p #:rec-covered-names))

;; the x86 family's forms by their names (emitx86.lisp, genx86.lisp), in a build whose CPU host is x86-64 or IA-32:
;; an A64 build loads no isa/x86
(eval-when (:compile-toplevel :load-toplevel :execute)
  (when (find-package :isa.x86) (use-package :isa.x86 :rec)))

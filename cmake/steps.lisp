;;;; steps.lisp - <build>/gen/stepspl.lisp: which of the build host's instructions run the kernels' steps.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Run by cmake/hosthw.cmake (cmake/isplans.cmake) with the host's ISA, its stephost.lisp and the steps
;;;; (src/core/crypto/shastep.lisp) loaded; cmake/stepsc.lisp then writes those instructions in C.

(in-package :core)

(defvar *build-steps-isa* (first (find-if (lambda (h) (find-isa (first h))) *step-hosts*)))
;; the plans, and in a build that asks its CPU (STEP-ASKS-P) those that need no question
(defvar *build-steps*
  (let ((finds (step-finds *build-steps-isa* (step-allowed *build-steps-isa*))))
    (list (step-plans *build-steps-isa* finds)
          (and (step-asks-p *build-steps-isa*) (step-plans *build-steps-isa* finds (step-floor *build-steps-isa*))))))
(step-write-lisp *build-steps-isa* (first *build-steps*) (second *build-steps*))

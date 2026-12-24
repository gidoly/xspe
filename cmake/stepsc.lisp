;;;; stepsc.lisp - <build>/gen/stepgen.h: the instructions of <build>/gen/stepspl.lisp (cmake/steps.lisp, run before) in C.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(step-write-c *build-steps-isa* (append (first *build-steps*) (second *build-steps*)))

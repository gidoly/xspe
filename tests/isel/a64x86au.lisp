;;;; a64x86au.lisp - every A64 instruction on the x86-64 table, with no list: which have a proved plan, and why not.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; GUEST-PLANS (src/isel/autopair.lisp), as the recompiler's build makes them (A64X86-PLANS): each
;;;; instruction searched alone with a time limit, its variants checked on samples and proved by SAT,
;;;; only the proved ones kept. Part PART of 16 (ctil --set part=K, tests/isel/tests.cmake): the
;;;; instructions whose downcased name hashes to K modulo 16 (64-bit FNV-1a), each test a sixteenth of
;;;; the search. The lines: the count, then the refusals by their reason, then the instructions with a
;;;; plan. No cost is printed (the plans' costs are the build CPU's). An instruction's search is cut by
;;;; an effort budget (*AUTO-PAIR-BUDGET*, a count of its steps), the same on every machine; the clock
;;;; only stops a search that would not end, and such an instruction would be said timed out, this
;;;; machine's.

(in-package :isel)

(let ((part (parse-integer (%setting "part"))))
  (multiple-value-bind (plans refusals) (guest-plans 'isa.a64::a64 (isel-host :x86) :part part :parts 16)
    (print-auto-pair (format nil "a64 -> x86-64, part ~D of 16" (1+ part)) 'isa.a64::a64 plans refusals
                     :part part :parts 16)
    (format t "with a plan:~{ ~(~A~)~}~%" (mapcar #'first plans))))

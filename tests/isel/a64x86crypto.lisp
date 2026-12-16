;;;; a64x86crypto.lisp - A64 non-loop crypto & CRC instructions on x86-64 (znver4).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Checks GUEST-PLANS on znver4 across all 13 non-loop crypto and CRC A64
;;;; instructions (AES, SHA-1/SHA-256 schedule/rotate, CRC32C, CRC32): every
;;;; instruction must have a full SAT-proved plan with zero refusals.

(in-package :isel)

(let ((core:*cost-cpu* 'isa.x86::znver4)
      (targets '(isa.a64::aese-advsimd
                 isa.a64::aesd-advsimd
                 isa.a64::aesmc-advsimd
                 isa.a64::aesimc-advsimd
                 isa.a64::sha1h-advsimd
                 isa.a64::sha1su0-advsimd
                 isa.a64::sha1su1-advsimd
                 isa.a64::sha256su0-advsimd
                 isa.a64::sha256su1-advsimd
                 isa.a64::crc32-32
                 isa.a64::crc32-64
                 isa.a64::crc32c-32
                 isa.a64::crc32c-64)))
  (multiple-value-bind (plans refusals) (guest-plans 'isa.a64::a64 (isel-host :x86) :names targets)
    (print-auto-pair "a64 crypto & crc -> x86-64 (znver4)" 'isa.a64::a64 plans refusals)
    (format t "with a plan:~{ ~(~A~)~}~%" (mapcar #'first plans))))

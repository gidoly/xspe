;;;; a64hwset.lisp - the A64 host's native kernel files loaded in one process, as cmake/hosthw.cmake loads them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An A64 host's build makes all its SIMD and crypto kernels in one ctil run, so a name two of the files
;;;; define stops the build. Each file's own test (core_adlerhw, core_crchw ...) loads that file alone and
;;;; cannot see it. Here the six are loaded together, and each emits from the :a78c model's plan after all
;;;; the others are in: the bytes it gives, a whole number of instructions.

(in-package :core)

(defun kernel-line (name bytes total)
  (format t "~A: ~D bytes, ~A~%" name total
          (if (and bytes (> total 0) (= (length bytes) total) (= (mod total 4) 0)) "ok" "WRONG")))

(defmacro kernel (name form)
  `(multiple-value-bind (bytes total) ,form (kernel-line ,name bytes total)))

(kernel "aes-ctr" (isa.a64::a64-emit-aes-ctr (aes-counter-plan 'isa.a64::a64 :a78c :rounds 10)))
(kernel "crc32" (isa.a64::a64-emit-crc32 (crc-plan 'isa.a64::a64 :a78c :poly #xEDB88320)))
(kernel "ghash" (isa.a64::a64-emit-ghash (ghash-plan 'isa.a64::a64 :a78c)))
(kernel "aes-gcm" (isa.a64::a64-emit-aes-gcm (aes-gcm-plan 'isa.a64::a64 :a78c :rounds 10)))
(kernel "adler32" (isa.a64::a64-emit-adler32 (adler-plan 'isa.a64::a64 :a78c)))
(kernel "lz4" (isa.a64::a64-emit-decomp-lz4 (decomp-plan 'isa.a64::a64 :a78c)))
(kernel "xxh64" (isa.a64::a64-emit-decomp-xxh64 (decomp-plan 'isa.a64::a64 :a78c)))

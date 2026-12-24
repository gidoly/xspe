;;;; stephost.lisp - what a step's instruction needs of an A64 host, and how a running program asks for it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; core/stepplan.lisp. A DEFINSN of a later Armv8 says its feature (:feature); those that Armv8.0 has but not every CPU
;;;; ([ARMARM] A2.2) stand here. The bits are Linux's of AT_HWCAP and AT_HWCAP2 (arch/arm64/include/uapi/asm/hwcap.h),
;;;; which the build CPU's model has too (cmake/hostcpu.cmake); a build for another machine has none and asks.

(in-package :isa.a64)

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; (feature :hwcap word bit), the word 0 AT_HWCAP or 1 AT_HWCAP2
  (defparameter *step-hwcaps* '((:aes :hwcap 0 3) (:pmull :hwcap 0 4) (:sha1 :hwcap 0 5) (:sha2 :hwcap 0 6) (:crc32 :hwcap 0 7)
                                (:rdm :hwcap 0 12) (:dotprod :hwcap 0 20) (:i8mm :hwcap 1 13)))

  (core:define-step-host a64
    :needs (lambda (i)
             (append (getf (insn-props i) :feature)
                     (loop for (feature . insns) in '((:aes aese-advsimd aesd-advsimd aesmc-advsimd aesimc-advsimd)
                                                      (:pmull pmull-advsimd)       ; of 64 bits; that of 8 every CPU has
                                                      (:crc32 crc32-32 crc32-64 crc32c-32 crc32c-64)
                                                      (:sha1 sha1c-advsimd sha1p-advsimd sha1m-advsimd sha1h-advsimd
                                                             sha1su0-advsimd sha1su1-advsimd)
                                                      (:sha2 sha256h-advsimd sha256h2-advsimd sha256su0-advsimd
                                                             sha256su1-advsimd))
                           when (member (insn-name i) insns) collect feature)))
    ;; the CPU that the build is made on has said its HWCAP words; of another one a build has names at most (XSPE_A64_FEATURES)
    :has (lambda (feature)
           (let ((host (find-model 'host nil)) (probe (cddr (assoc feature *step-hwcaps*))))
             (or (and probe (logbitp (second probe) (or (getf host (if (= (first probe) 0) :hwcap :hwcap2)) 0)))
                 (and host (listp (getf host :features)) (member feature (getf host :features)) t))))
    :probed (lambda () (integerp (getf (find-model 'host nil) :hwcap)))
    :probes *step-hwcaps*))

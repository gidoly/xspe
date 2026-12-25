;;;; stephost.lisp - what a step's instruction needs of an A64 host, and how a running program asks for it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; core/stepplan.lisp. A DEFINSN of a later Armv8 says its feature (:feature); those that Armv8.0 has but not every CPU
;;;; ([ARMARM] A2.2) stand here. A feature has the name that the build CPU's probe gives it (cmake/hostcpu.c), and a bit of
;;;; HOST-A64-FEATURES where a running program asks: that Linux, FreeBSD, macOS, iOS and Windows each answer in their own way
;;;; is that function's matter (tools/ctil/resolute/common/cpuidrt.h).

(in-package :isa.a64)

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
  ;; what the CPU that the build is made on has said, or the build was told (XSPE_A64_FEATURES)
  :has (lambda (feature)
         (let ((features (getf (find-model 'host nil) :features))) (and (listp features) (member feature features) t)))
  :probed (lambda () (equal (getf (find-model 'host nil) :source) "native"))
  ;; (feature :a64 bit)
  :probes (loop for feature in *a64-hwcap-feature-order* for bit from 0 collect (list feature :a64 bit)))

;;;; stephost.lisp - what a step's instruction needs of an x86-64 host, and how a running program asks for it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; core/stepplan.lisp. A form says in :cpuid what it needs ([SDM] Vol. 2, CPUID Feature Flag); SSE and SSE2 every
;;;; x86-64 has. A build that asks its CPU (STEP-ASKS-P) runs a kernel's instructions behind one question to CPUID ([SDM]
;;;; Vol. 2A, CPUID, table 3-8), and asks only for what a legacy-coded form needs: for a VEX or EVEX one it would have to ask
;;;; the system about its registers as well. Those are used where the build's level has them.

(in-package :isa.x86)

(core:define-step-host x86
  :needs (lambda (i) (remove-if (lambda (f) (member f '(:sse :sse2))) (x86f-cpuid (find-x86-form (insn-name i)))))
  ;; the features that instruction selection takes too (cmake/hostcpu.cmake); :all is a build for no one CPU (XSPE_X86_FEATURES)
  :has (lambda (feature) (and (find-model 'host nil) (listp (model-features 'host)) (model-has-all 'host (list feature))))
  :probed (lambda () (< 0 (or (getf (find-model 'host nil) :cpu-family) 0)))
  ;; (feature :cpuid leaf subleaf register bit), the register 0 EAX to 3 EDX
  :probes '((:sse3 :cpuid 1 0 2 0) (:pclmulqdq :cpuid 1 0 2 1) (:ssse3 :cpuid 1 0 2 9) (:sse4-1 :cpuid 1 0 2 19)
            (:sse4-2 :cpuid 1 0 2 20) (:aes :cpuid 1 0 2 25) (:sha :cpuid 7 0 1 29))
  :price (lambda (i) (multiple-value-bind (cost class) (x86-form-cost (insn-name i)) (and cost class (list (cost-lat cost) (cost-rtp cost))))))

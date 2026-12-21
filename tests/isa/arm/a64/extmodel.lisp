;;;; extmodel.lisp - test-only A64 model enabling extended ARMv8.x/v9.x EL0 features (a64_extfeat).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.a64)

(defmodel extfeat :family a64 :isa a64
  :doc "A64 test model with HBC, BF16, JSCVT, FRINTTS, BTI, CHK, CLRBHB, CSDB, DGH, GCS and PAuth"
  :features (:lor :rcpc :rcpc2 :lse :rdm :dotprod :fp16 :flagm :ras :pauth :pauth2 :qarma5
             :hbc :bf16 :jscvt :frintts :bti :chk :clrbhb :csdb :dgh :gcs)
  :va-bits 39)

;; SPDX-License-Identifier: GPL-3.0-or-later
;; Synthetic unit test for src/isa/nvsass/cost.lisp (always runs with zero DocumentSASS tables):
;; empty-model safety, mnemonic normalization, op-sets/class/pipe lookup, cost-units,
;; pairwise latency queries, and pipeline occupancy queries.
(in-package :isa.nvsass)

(let ((fails 0) (checks 0))
  (labels ((chk (label ok)
             (incf checks)
             (unless ok
               (incf fails)
               (format t "FAIL ~A~%" label))))

    ;; 1. Empty-model safety when DocumentSASS cost tables are absent
    (chk "absent-model-nil" (null (find-cost-model 'nvsass-missing nil)))
    (chk "absent-op-sets-nil" (null (nvsass-op-sets-of 'iadd3-rr 'nvsass-missing)))
    (chk "absent-op-class-nil" (null (nvsass-op-class 'iadd3-rr 'nvsass-missing)))
    (chk "absent-op-pipe-nil" (null (nvsass-op-pipe 'iadd3-rr 'nvsass-missing)))
    (chk "absent-insn-cost-nil" (null (nvsass-insn-cost 'iadd3-rr 'nvsass-missing)))
    (chk "absent-cost-units-nil" (null (nvsass-insn-cost-units 'iadd3-rr 'nvsass-missing)))
    (chk "absent-pair-lat-nil" (null (nvsass-pair-latency 'iadd3-rr 'iadd3-rr :model 'nvsass-missing)))
    (chk "absent-occ-nil" (null (nvsass-pipeline-occupancy 'iadd3-rr 'nvsass-missing)))

    ;; 2. Mnemonic normalization
    (chk "base-iadd3" (string= (nvsass-mnemonic-base 'iadd3-rr) "IADD3"))
    (chk "base-imad-wide" (string= (nvsass-mnemonic-base 'imad-wide-rr) "IMAD"))
    (chk "base-uiadd3-ri" (string= (nvsass-mnemonic-base 'uiadd3-ri) "UIADD3"))

    ;; 3. Synthetic DocumentSASS-shaped defcostmodel verification
    (defcostmodel nvsass-synth :isa :nvsass :role :gpu :unit :cycle
      :doc "Synthetic SASS cost model for unit testing cost.lisp"
      :props
      (:sm "sm_synth"
       :pipeline-occupancy ((:fxu-ops :fxu-occupancy 2) (:fmai-ops :fmai-occupancy 2))
       :true-gpr ((:fxu-ops (:fxu-ops 6) (:fmai-without-imad 6))
                  (:fmai-without-imad (:fxu-ops 5) (:fmai-without-imad 4)))
       :output-gpr ((:fxu-ops (:fxu-ops 2) (:fmai-ops 2)))
       :true-pred ((:fxu-ops (:fxu-ops 5)))
       :op-sets ((:all-ops "FFMA" "IADD3")
                 (:fmai-ops "FFMA")
                 (:fmai-without-imad "FFMA")
                 (:fmalighter-pipe "FFMA")
                 (:fxu-ops "IADD3")
                 (:int-pipe "IADD3")))
      :rows
      ((:fxu-ops (:x 6 2 1 "FXU" :synth))
       (:fmai-without-imad (:x 4 2 1 "FMAI" :synth))))

    (chk "synth-op-sets" (= (length (nvsass-op-sets-of 'iadd3-rr 'nvsass-synth)) 3))
    (chk "synth-class-fxu" (eq (nvsass-op-class 'iadd3-rr 'nvsass-synth) :fxu-ops))
    (chk "synth-class-fmai" (eq (nvsass-op-class "FFMA" 'nvsass-synth) :fmai-without-imad))
    (chk "synth-pipe-int" (eq (nvsass-op-pipe 'iadd3-rr 'nvsass-synth) :int-pipe))
    (chk "synth-pipe-fma" (eq (nvsass-op-pipe "FFMA" 'nvsass-synth) :fmalighter-pipe))
    (chk "synth-units-iadd3" (eql (nvsass-insn-cost-units 'iadd3-rr 'nvsass-synth) 2006))
    (chk "synth-units-ffma" (eql (nvsass-insn-cost-units "FFMA" 'nvsass-synth) 2004))
    (chk "synth-true-gpr" (eql (nvsass-pair-latency 'iadd3-rr 'iadd3-rr :table :true-gpr :model 'nvsass-synth) 6))
    (chk "synth-true-fma" (eql (nvsass-pair-latency "FFMA" "FFMA" :table :true-gpr :model 'nvsass-synth) 4))
    (chk "synth-output-gpr" (eql (nvsass-pair-latency 'iadd3-rr "FFMA" :table :output-gpr :model 'nvsass-synth) 2))
    (chk "synth-true-pred" (eql (nvsass-pair-latency 'iadd3-rr 'iadd3-rr :table :true-pred :model 'nvsass-synth) 5))
    (multiple-value-bind (res cyc) (nvsass-pipeline-occupancy 'iadd3-rr 'nvsass-synth)
      (chk "synth-occ-res" (eq res :fxu-occupancy))
      (chk "synth-occ-cyc" (eql cyc 2))))

  (format t "nvsass_cost_api: ~D/~D passed~%" (- checks fails) checks)
  (format t "~:[FAIL~;PASS~]~%" (= fails 0)))

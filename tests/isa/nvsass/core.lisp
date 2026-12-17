;; SPDX-License-Identifier: GPL-3.0-or-later
;; Tests unified nvsass model descriptors, compile-time dispatch helpers, and shared cost queries.
(in-package :isa.nvsass)

(let ((m (nvsass-model))
      (cm (nvsass-default-cost-model)))
  (format t "model=~(~A~) sm=~A arch=~S bits=~D gpr=~D ugpr=~D~%"
          m
          (nvsass-model-value :sm)
          (nvsass-model-value :arch)
          (nvsass-model-value :insn-bits)
          (nvsass-model-value :gpr-count)
          (nvsass-model-value :ugpr-count))
  (format t "has control-words=~S uniform=~S tensor=~S qmma=~S~%"
          (nvsass-model-has :control-words)
          (nvsass-model-has :uniform-datapath)
          (nvsass-model-has :tensor-mma)
          (nvsass-model-has :fp8-qmma))
  (format t "case=~A cost-model=~(~A~)~%"
          (nvsass-model-case
            (:sm53 "maxwell-64")
            (:sm75 "turing-128")
            ((:sm80 :sm86 :sm87) "ampere-128")
            (:sm89 "ada-128")
            ((:sm90 :sm90a) "hopper-128")
            ((:sm100 :sm100a :sm100f :sm103 :sm103a :sm103f
              :sm110 :sm110a :sm110f :sm120 :sm120a :sm120f
              :sm121 :sm121a :sm121f) "blackwell-128")
            (t "unknown"))
          cm)
  (if cm
      (multiple-value-bind (occ-res occ-cyc) (nvsass-pipeline-occupancy 'iadd3-rr)
        (format t "base=~A ~A ~A class=~S pipe=~S units=~S~%"
                (nvsass-mnemonic-base 'iadd3-rr)
                (nvsass-mnemonic-base 'imad-wide-rr)
                (nvsass-mnemonic-base 'uiadd3-ri)
                (nvsass-op-class 'iadd3-rr)
                (nvsass-op-pipe 'iadd3-rr)
                (nvsass-insn-cost-units 'iadd3-rr))
        (format t "ffma-units=~S qmma-units=~S pair-iadd3=~S pair-ffma=~S occ=~S/~S~%"
                (nvsass-insn-cost-units "FFMA")
                (nvsass-insn-cost-units 'qmma)
                (nvsass-pair-latency 'iadd3-rr 'iadd3-rr :table :true-gpr)
                (nvsass-pair-latency "FFMA" "FFMA" :table :true-gpr)
                occ-res occ-cyc))
      (format t "no-cost op-class=~S op-pipe=~S units=~S pair=~S occ=~S~%"
              (nvsass-op-class 'iadd3-rr)
              (nvsass-op-pipe 'iadd3-rr)
              (nvsass-insn-cost-units 'iadd3-rr)
              (nvsass-pair-latency 'iadd3-rr 'iadd3-rr)
              (nvsass-pipeline-occupancy 'iadd3-rr))))

;; SPDX-License-Identifier: GPL-3.0-or-later
;; SM86 DocumentSASS scheduling cost model checks (skipped when no DocumentSASS dir is configured).
(in-package :isa.nvsass)

(let ((fails 0) (checks 0))
  (labels ((chk (label got want)
             (incf checks)
             (unless (eql got want)
               (incf fails)
               (format t "FAIL ~A: got ~S want ~S~%" label got want))))
    (if (null (find-cost-model 'nvsass-sm86 nil))
        (progn
          (chk "default-cost-nil" (nvsass-default-cost-model) nil)
          (chk "query-class-nil" (nvsass-op-class 'iadd3-rr) nil)
          (if (= fails 0)
              (format t "skipped: no DocumentSASS dir~%")
              (format t "FAIL empty-cost-checks (~D/~D)~%" (- checks fails) checks)))
        (progn
          (chk "iadd3-class" (nvsass-op-class 'iadd3-rr) :fxu-ops)
          (chk "iadd3-pipe" (nvsass-op-pipe 'iadd3-rr) :int-pipe)
          (chk "imad-class" (nvsass-op-class 'imad-rr) :imad-op)
          (chk "hmma-class" (nvsass-op-class "HMMA") :hmma-op)
          (chk "qmma-absent" (nvsass-op-class "QMMA") nil)
          (chk "true-gpr-iadd3->iadd3" (nvsass-pair-latency 'iadd3-rr 'iadd3-rr :table :true-gpr) 6)
          (chk "true-gpr-ffma->ffma" (nvsass-pair-latency "FFMA" "FFMA" :table :true-gpr) 4)
          (chk "true-gpr-hmma->mio-fast" (nvsass-pair-latency "HMMA" "MUFU" :table :true-gpr) 22)
          (chk "true-ugpr-uiadd3->uiadd3" (nvsass-pair-latency 'uiadd3-rr 'uiadd3-rr :table :true-ugpr) 4)
          (format t "sm86_cost: ~D/~D passed~%" (- checks fails) checks)
          (format t "~:[FAIL~;PASS~]~%" (= fails 0))))))

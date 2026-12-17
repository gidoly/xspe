;; SPDX-License-Identifier: GPL-3.0-or-later
;; All 9 DocumentSASS scheduling cost models built from -DXSPE_DOCUMENTSASS_DIR=<dir>
;; (skipped cleanly with "skipped: no DocumentSASS dir" when absent).
(in-package :isa.nvsass)

(let ((fails 0) (checks 0)
      (models '(nvsass-sm75 nvsass-sm80 nvsass-sm86 nvsass-sm89 nvsass-sm90
                nvsass-sm100 nvsass-sm103 nvsass-sm110 nvsass-sm120)))
  (labels ((chk (label ok)
             (incf checks)
             (unless ok
               (incf fails)
               (format t "FAIL ~A~%" label))))
    (if (null (find-cost-model 'nvsass-sm75 nil))
        (progn
          (chk "default-cost-nil" (null (nvsass-default-cost-model)))
          (chk "query-units-nil" (null (nvsass-insn-cost-units 'iadd3-rr 'nvsass-sm75)))
          (if (= fails 0)
              (format t "skipped: no DocumentSASS dir~%")
              (format t "FAIL empty-cost-checks (~D/~D)~%" (- checks fails) checks)))
        (progn
          (dolist (m models)
            (let* ((cm (find-cost-model m nil))
                   (classes (and cm (cost-model-classes cm)))
                   (props (and cm (costm-props cm)))
                   (true-gpr (getf props :true-gpr))
                   (op-sets (getf props :op-sets))
                   (fxu (and cm (or (cost-class-entry cm :fxu-ops)
                                    (cost-class-entry cm :fxu-without-dualalu))))
                   (cls (nvsass-op-class 'iadd3-rr m))
                   (pipe (nvsass-op-pipe 'iadd3-rr m))
                   (units (nvsass-insn-cost-units 'iadd3-rr m))
                   (lat (nvsass-pair-latency 'iadd3-rr 'iadd3-rr :table :true-gpr :model m)))
              (chk (format nil "~A-loaded" m) (not (null cm)))
              (chk (format nil "~A-classes" m) (>= (length classes) 10))
              (chk (format nil "~A-true-gpr" m) (>= (length true-gpr) 5))
              (chk (format nil "~A-op-sets" m) (>= (length op-sets) 10))
              (chk (format nil "~A-fxu-entry" m) (and fxu (> (cost-units fxu) 0)))
              (chk (format nil "~A-query-class" m) (not (null cls)))
              (chk (format nil "~A-query-pipe" m) (not (null pipe)))
              (chk (format nil "~A-query-units" m) (eql units (and fxu (cost-units fxu))))
              (chk (format nil "~A-query-pair" m) (and (integerp lat) (> lat 0)))
              (format t "~A: ~D classes, ~D true-gpr rows, cls=~S pipe=~S units=~D iadd3->iadd3=~D~%"
                      m (length classes) (length true-gpr) cls pipe units lat)))
          (format t "nvsass_all_costs: ~D/~D passed~%" (- checks fails) checks)
          (format t "~:[FAIL~;PASS~]~%" (= fails 0))))))

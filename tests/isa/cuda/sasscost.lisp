;; SPDX-License-Identifier: GPL-3.0-or-later
;; DocumentSASS scheduling cost models for SM75, SM80, SM90, SM100, SM103, SM110, SM120.
(in-package :isa.cuda)

(let ((fails 0) (checks 0)
      (models '(sm75-sass sm80-sass sm90-sass sm100-sass sm103-sass sm110-sass sm120-sass)))
  (labels ((chk (label ok)
             (incf checks)
             (unless ok
               (incf fails)
               (format t "FAIL ~A~%" label))))
    (dolist (m models)
      (let* ((cm (find-cost-model m))
             (classes (cost-model-classes cm))
             (props (costm-props cm))
             (true-gpr (getf props :true-gpr))
             (op-sets (getf props :op-sets))
             (fxu (or (cost-class-entry cm :fxu-ops)
                      (cost-class-entry cm :fxu-without-dualalu))))
        (chk (format nil "~A-loaded" m) (not (null cm)))
        (chk (format nil "~A-classes" m) (>= (length classes) 10))
        (chk (format nil "~A-true-gpr" m) (>= (length true-gpr) 5))
        (chk (format nil "~A-op-sets" m) (>= (length op-sets) 10))
        (chk (format nil "~A-fxu-entry" m) (and fxu (> (cost-units fxu) 0)))
        (format t "~A: ~D classes, ~D true-gpr rows, fxu lat=~D rtp=~D units=~D~%"
                m (length classes) (length true-gpr)
                (cost-lat fxu) (cost-rtp fxu) (cost-units fxu)))))
  (format t "cuda_sass_cost: ~D/~D passed~%" (- checks fails) checks)
  (format t "~:[FAIL~;PASS~]~%" (= fails 0)))

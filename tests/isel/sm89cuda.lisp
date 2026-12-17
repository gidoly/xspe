;;;; sm89cuda.lisp - SM89 -> CUDA/PTX SAT-matched instruction selection and PTX emission.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(print-sm89cuda-tilings)

(multiple-value-bind (proved total) (sm89cuda-prove-all)
  (unless (= proved total)
    (error "isel_sm89cuda FAILED: ~D/~D ops SAT-proved" proved total)))

;; End-to-end PTX emission from SM89 operations (using distinct input register names %in*)
(let ((ptx (sm89->cuda-translate
            "sm89_kernel"
            '((t0 isa.nvsass::iadd3-rr ("%in0" "%in1" "%in2"))
              (t1 (isa.nvsass::sgxt-rr (:signed . 0)) (t0 "%in3"))
              (t2 (isa.nvsass::flo-rr (:sh . 1) (:signed . 0) (:inv . 0)) (t1))
              (p0 (isa.nvsass::isetp-rr (:cmp . 1) (:signed . 0)) (t2 "%in4"))
              (res isa.nvsass::sel-rr (t1 t0 p0))))))
  (unless (and (search ".visible .entry sm89_kernel" ptx)
               (search "add.u32" ptx)
               (search "bfe.u32" ptx)
               (search "clz.b32" ptx)
               (search "setp.lt.u32" ptx)
               (search "selp.b32" ptx))
    (error "isel_sm89cuda FAILED: missing expected PTX instructions in:~%~A" ptx))
  (format t "sm89->cuda translate: ok (~D bytes)~%" (length ptx)))

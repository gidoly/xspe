;;;; spvcuda.lisp - SPIR-V -> CUDA/PTX SAT-matched instruction selection and PTX emission test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(multiple-value-bind (proved total results) (spvcuda-prove-all)
  (unless (= proved total)
    (dolist (r results)
      (unless (eq (fourth r) :proved)
        (format t "FAIL spv->cuda: ~S -> ~S~%" (first r) (fourth r))))
    (error "isel_spvcuda: only ~D/~D integer ops proved by SAT" proved total))
  (format t "spv->cuda int: ~D/~D proved by SAT~%" proved total))

;; Float matching check
(let* ((flts (remove :float (spvcuda-tilings) :key #'second :test-not #'eq))
       (matched (count :matched flts :key #'seventh)))
  (unless (= matched (length flts))
    (dolist (r flts)
      (unless (eq (seventh r) :matched)
        (format t "FAIL spv->cuda float: ~S -> ~S~%" (first r) (seventh r))))
    (error "isel_spvcuda: only ~D/~D float ops matched" matched (length flts)))
  (format t "spv->cuda float: ~D/~D matched~%" matched (length flts)))

;; End-to-end SPIR-V -> PTX translation check (including operand-permuted OpSelect -> selp
;; and guarded shift OpShiftLeftLogical -> shl)
(let ((ptx (spv->cuda-translate
            "spv_kernel"
            '(("t0" "OpIAdd" :u32 (:u32 :u32) ("%r0" "%r1"))
              ("t1" "OpShiftLeftLogical" :u32 (:u32 :u32) ("t0" "%r2"))
              ("c0" "OpULessThan" :bool (:u32 :u32) ("t1" "%r3"))
              ("t2" "OpSelect" :u32 (:bool :u32 :u32) ("c0" "t1" "%r0"))
              ("f0" "OpFAdd" :f32 (:f32 :f32) ("%r4" "%r5"))))))
  (unless (and (search "add.u32" ptx)
               (search "shl.b32" ptx)
               (search "setp.lt.u32" ptx)
               (search "selp.b32" ptx)
               (search "add.f32" ptx))
    (error "isel_spvcuda: unexpected PTX output:~%~A" ptx))
  (format t "spv->cuda translate: ok (~D bytes)~%" (length ptx)))

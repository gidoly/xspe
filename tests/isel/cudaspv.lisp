;;;; cudaspv.lisp - CUDA/PTX -> SPIR-V SAT-matched instruction selection and SPIR-V emission test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(multiple-value-bind (proved total results) (cudaspv-prove-all)
  (unless (= proved total)
    (dolist (r results)
      (unless (eq (fourth r) :proved)
        (format t "FAIL cuda->spv: ~S -> ~S~%" (first r) (fourth r))))
    (error "isel_cudaspv: only ~D/~D integer ops proved by SAT" proved total))
  (format t "cuda->spv int: ~D/~D proved by SAT~%" proved total))

;; Float matching check
(let* ((flts (remove :float (cudaspv-tilings) :key #'second :test-not #'eq))
       (matched (count :matched flts :key #'seventh)))
  (unless (= matched (length flts))
    (dolist (r flts)
      (unless (eq (seventh r) :matched)
        (format t "FAIL cuda->spv float: ~S -> ~S~%" (first r) (seventh r))))
    (error "isel_cudaspv: only ~D/~D float ops matched" matched (length flts)))
  (format t "cuda->spv float: ~D/~D matched~%" matched (length flts)))

;; End-to-end CUDA -> SPIR-V translation check (including multi-op mad.lo -> OpIAdd(OpIMul),
;; clamping shift shl -> OpSelect + OpUGreaterThanEqual + OpShiftLeftLogical + OpBitwiseAnd,
;; and operand-permuted selp -> OpSelect)
(multiple-value-bind (words n)
    (cuda->spv-translate
     '(("t0" "mad.lo" :u32 (:u32 :u32 :u32) (3 4 5))
       ("t1" "shl" :u32 (:u32 :u32) ("t0" 2))
       ("c0" "setp.lt.u" :bool (:u32 :u32) ("t1" 100))
       ("t2" "selp" :u32 (:u32 :u32 :bool) ("t1" "t0" "c0"))
       ("f0" "add.f" :f32 (:f32 :f32) (#x3F800000 #x40000000))))
  (unless (and (> n 20) (= (aref words 0) #x07230203))
    (error "isel_cudaspv: invalid SPIR-V module (n=~D, magic=~X)" n (aref words 0)))
  (format t "cuda->spv translate: ok (~D words, magic #x~X)~%" n (aref words 0)))

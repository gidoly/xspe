;;;; dxilspv.lisp - DXIL -> SPIR-V SAT-matched instruction selection and SPIR-V emission test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defvar *dxilspv-out* nil)

(multiple-value-bind (proved total results) (dxilspv-prove-all)
  (unless (= proved total)
    (dolist (r results)
      (unless (eq (fourth r) :proved)
        (format t "FAIL dxil->spv: ~S -> ~S~%" (first r) (fourth r))))
    (error "isel_dxilspv: only ~D/~D integer ops proved by SAT" proved total))
  (format t "dxil->spv int: ~D/~D proved by SAT~%" proved total))

;; Float matching check
(let* ((flts (remove :float (dxilspv-tilings) :key #'second :test-not #'eq))
       (matched (count :matched flts :key #'seventh)))
  (unless (= matched (length flts))
    (dolist (r flts)
      (unless (eq (seventh r) :matched)
        (format t "FAIL dxil->spv float: ~S -> ~S~%" (first r) (seventh r))))
    (error "isel_dxilspv: only ~D/~D float ops matched" matched (length flts)))
  (format t "dxil->spv float: ~D/~D matched~%" matched (length flts)))

;; End-to-end DXIL -> SPIR-V module translation (covering integer, SAT-rewritten
;; firstbithi / ubfe / bfi, and float ops)
(multiple-value-bind (words nwords)
    (dxil->spv-translate
     '((r1 "add" :u32 (:u32 :u32) (a b))
       (r2 "bfrev" :u32 (:u32) (r1))
       (r3 "countbits" :u32 (:u32) (r2))
       (r4 "firstbithi" :u32 (:u32) (r3))
       (r5 "ubfe" :u32 (:u32 :u32 :u32) (r1 4 8))
       (r6 "bfi" :u32 (:u32 :u32 :u32 :u32) (8 4 r4 r5))
       (f1 "fadd" :f32 (:f32 :f32) (#x3F800000 #x40000000))
       (f2 "fabs" :f32 (:f32) (f1))
       (f3 "fmad" :f32 (:f32 :f32 :f32) (f2 f1 #x40400000))
       (b1 "fcmp.ord" :bool (:f32 :f32) (f3 f1))
       (r7 "select" :u32 (:bool :u32 :u32) (b1 r6 r1))))
  (unless (and (> nwords 5) (= (aref words 0) #x07230203))
    (error "isel_dxilspv: bad SPIR-V header (~D words, magic ~X)" nwords (aref words 0)))
  (when *dxilspv-out*
    (with-open-file (f *dxilspv-out* :direction :output :element-type '(unsigned-byte 8)
                                     :if-exists :supersede)
      (dotimes (i nwords)
        (let ((w (aref words i)))
          (write-byte (ldb (byte 8 0) w) f)
          (write-byte (ldb (byte 8 8) w) f)
          (write-byte (ldb (byte 8 16) w) f)
          (write-byte (ldb (byte 8 24) w) f)))))
  (format t "dxil->spv translate: ok (~D words, ~D bytes)~%" nwords (* 4 nwords)))

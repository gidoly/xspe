;;;; dxbcspv.lisp - DXBC -> SPIR-V SAT-matched instruction selection and SPIR-V emission test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defvar *dxbcspv-out* nil)

(multiple-value-bind (proved total results) (dxbcspv-prove-all)
  (unless (= proved total)
    (dolist (r results)
      (unless (eq (fourth r) :proved)
        (format t "FAIL dxbc->spv: ~S -> ~S~%" (first r) (fourth r))))
    (error "isel_dxbcspv: only ~D/~D integer ops proved by SAT" proved total))
  (format t "dxbc->spv int: ~D/~D proved by SAT~%" proved total))

;; Float matching check
(let* ((flts (remove :float (dxbcspv-tilings) :key #'second :test-not #'eq))
       (matched (count :matched flts :key #'seventh)))
  (unless (= matched (length flts))
    (dolist (r flts)
      (unless (eq (seventh r) :matched)
        (format t "FAIL dxbc->spv float: ~S -> ~S~%" (first r) (seventh r))))
    (error "isel_dxbcspv: only ~D/~D float ops matched" matched (length flts)))
  (format t "dxbc->spv float: ~D/~D matched~%" matched (length flts)))

;; End-to-end DXBC -> SPIR-V module translation (covering integer, masked shifts,
;; udiv.q guard, firstbit_hi/shi, ubfe/ibfe/bfi, and float ops)
(multiple-value-bind (words nwords)
    (dxbc->spv-translate
     '((r1 "iadd" :u32 (:u32 :u32) (a b))
       (r2 "imad" :u32 (:u32 :u32 :u32) (r1 a 3))
       (r3 "bfrev" :u32 (:u32) (r2))
       (r4 "countbits" :u32 (:u32) (r3))
       (r5 "firstbit_shi" :u32 (:u32) (r4))
       (r6 "ubfe" :u32 (:u32 :u32 :u32) (8 4 r1))
       (r7 "ibfe" :u32 (:u32 :u32 :u32) (8 4 r2))
       (r8 "bfi" :u32 (:u32 :u32 :u32 :u32) (8 4 r5 r6))
       (r9 "udiv.q" :u32 (:u32 :u32) (r8 b))
       (f1 "add" :f32 (:f32 :f32) (#x3F800000 #x40000000))
       (f2 "frc" :f32 (:f32) (f1))
       (f3 "mad" :f32 (:f32 :f32 :f32) (f2 f1 #x40400000))
       (f4 "round_ne" :f32 (:f32) (f3))
       (r10 "lt" :u32 (:f32 :f32) (f4 f1))
       (r11 "movc" :u32 (:u32 :u32 :u32) (r10 r9 r7))))
  (unless (and (> nwords 5) (= (aref words 0) #x07230203))
    (error "isel_dxbcspv: bad SPIR-V header (~D words, magic ~X)" nwords (aref words 0)))
  (when *dxbcspv-out*
    (with-open-file (f *dxbcspv-out* :direction :output :element-type '(unsigned-byte 8)
                                     :if-exists :supersede)
      (dotimes (i nwords)
        (let ((w (aref words i)))
          (write-byte (ldb (byte 8 0) w) f)
          (write-byte (ldb (byte 8 8) w) f)
          (write-byte (ldb (byte 8 16) w) f)
          (write-byte (ldb (byte 8 24) w) f)))))
  (format t "dxbc->spv translate: ok (~D words, ~D bytes)~%" nwords (* 4 nwords)))

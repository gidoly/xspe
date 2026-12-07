;;;; spvdxil.lisp - SPIR-V -> DXIL SAT-matched instruction selection and DXBC/DXIL emission test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defvar *spvdxil-out* nil)

(multiple-value-bind (proved total results) (spvdxil-prove-all)
  (unless (= proved total)
    (dolist (r results)
      (unless (eq (fourth r) :proved)
        (format t "FAIL spv->dxil: ~S -> ~S~%" (first r) (fourth r))))
    (error "isel_spvdxil: only ~D/~D integer ops proved by SAT" proved total))
  (format t "spv->dxil int: ~D/~D proved by SAT~%" proved total))

;; Float matching check
(let* ((flts (remove :float (spvdxil-tilings) :key #'second :test-not #'eq))
       (matched (count :matched flts :key #'seventh)))
  (unless (= matched (length flts))
    (dolist (r flts)
      (unless (eq (seventh r) :matched)
        (format t "FAIL spv->dxil float: ~S -> ~S~%" (first r) (seventh r))))
    (error "isel_spvdxil: only ~D/~D float ops matched" matched (length flts)))
  (format t "spv->dxil float: ~D/~D matched~%" matched (length flts)))

;; End-to-end SPIR-V -> DXIL compute shader translation (covering integer bitfield
;; & SAT-rewritten ops, plus float negation, FAbs, Fma, NMin, Fract, compare, Select)
(multiple-value-bind (bytes len)
    (spv->dxil-translate
     `((r1 "OpIAdd" :u32 (:u32 :u32) (a b))
       (r2 "OpBitReverse" :u32 (:u32) (r1))
       (r3 "OpBitCount" :u32 (:u32) (r2))
       (r4 (glsl "FindUMsb") :u32 (:u32) (r3))
       (r5 "OpBitFieldUExtract" :u32 (:u32 :u32 :u32) (r1 4 8))
       (r6 "OpBitFieldInsert" :u32 (:u32 :u32 :u32 :u32) (r5 r4 2 6))
       (r7 "OpSNegate" :u32 (:u32) (r6))
       (r8 "OpNot" :u32 (:u32) (r7))
       (r9 (glsl "UMax") :u32 (:u32 :u32) (r8 c))
       (f1 "OpFAdd" :f32 (:f32 :f32) (x y))
       (f2 "OpFNegate" :f32 (:f32) (f1))
       (f3 (glsl "FAbs") :f32 (:f32) (f2))
       (f4 (glsl "Fma") :f32 (:f32 :f32 :f32) (f3 x y))
       (f5 (glsl "NMin") :f32 (:f32 :f32) (f4 z))
       (f6 (glsl "Fract") :f32 (:f32) (f5))
       (b1 "OpFOrdLessThan" :bool (:f32 :f32) (f6 x))
       (f7 "OpSelect" :f32 (:bool :f32 :f32) (b1 f5 f6))))
  (let ((magic (logior (aref bytes 0)
                       (ash (aref bytes 1) 8)
                       (ash (aref bytes 2) 16)
                       (ash (aref bytes 3) 24))))
    (unless (and (> len 64) (= magic #x43425844))
      (error "isel_spvdxil: invalid DXBC container (~D bytes, magic ~X)" len magic)))
  (when *spvdxil-out*
    (with-open-file (f *spvdxil-out* :direction :output :element-type '(unsigned-byte 8)
                                     :if-exists :supersede)
      (dotimes (i len) (write-byte (aref bytes i) f))))
  (format t "spv->dxil translate: ok (~D bytes)~%" len))

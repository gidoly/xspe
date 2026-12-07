;;;; spvdxbc.lisp - SPIR-V -> DXBC SAT-matched instruction selection and DXBC emission test.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defvar *spvdxbc-out* nil)

(multiple-value-bind (proved total results) (spvdxbc-prove-all)
  (unless (= proved total)
    (dolist (r results)
      (unless (eq (fourth r) :proved)
        (format t "FAIL spv->dxbc: ~S -> ~S~%" (first r) (fourth r))))
    (error "isel_spvdxbc: only ~D/~D integer ops proved by SAT" proved total))
  (format t "spv->dxbc int: ~D/~D proved by SAT~%" proved total))

;; Float matching check
(let* ((flts (remove :float (spvdxbc-tilings) :key #'second :test-not #'eq))
       (matched (count :matched flts :key #'seventh)))
  (unless (= matched (length flts))
    (dolist (r flts)
      (unless (eq (seventh r) :matched)
        (format t "FAIL spv->dxbc float: ~S -> ~S~%" (first r) (seventh r))))
    (error "isel_spvdxbc: only ~D/~D float ops matched" matched (length flts)))
  (format t "spv->dxbc float: ~D/~D matched~%" matched (length flts)))

;; End-to-end SPIR-V -> DXBC compute shader translation (covering integer bitfield,
;; FindUMsb, OpSDiv, OpFRem, OpIsNan, FAbs, Fma, NMin, Fract, compare, Select)
(multiple-value-bind (bytes len)
    (spv->dxbc-translate
     `((r1 "OpIAdd" :u32 (:u32 :u32) (a b))
       (r2 "OpISub" :u32 (:u32 :u32) (r1 b))
       (r3 "OpSDiv" :u32 (:u32 :u32) (r2 a))
       (r4 (isa.spirv::glsl "FindUMsb") :u32 (:u32) (r3))
       (r5 "OpBitFieldUExtract" :u32 (:u32 :u32 :u32) (r1 4 8))
       (r6 "OpBitFieldInsert" :u32 (:u32 :u32 :u32 :u32) (r5 r4 2 6))
       (r7 "OpSNegate" :u32 (:u32) (r6))
       (r8 "OpNot" :u32 (:u32) (r7))
       (r9 (isa.spirv::glsl "UMax") :u32 (:u32 :u32) (r8 c))
       (f1 "OpFAdd" :f32 (:f32 :f32) (x y))
       (f2 "OpFNegate" :f32 (:f32) (f1))
       (f3 (isa.spirv::glsl "FAbs") :f32 (:f32) (f2))
       (f4 (isa.spirv::glsl "Fma") :f32 (:f32 :f32 :f32) (f3 x y))
       (f5 (isa.spirv::glsl "NMin") :f32 (:f32 :f32) (f4 z))
       (f6 "OpFRem" :f32 (:f32 :f32) (f5 x))
       (b1 "OpFOrdLessThan" :bool (:f32 :f32) (f6 x))
       (b2 "OpIsNan" :bool (:f32) (f6))
       (b3 "OpLogicalOr" :bool (:bool :bool) (b1 b2))
       (f7 "OpSelect" :f32 (:bool :f32 :f32) (b3 f5 f6))))
  (let ((magic (logior (aref bytes 0)
                       (ash (aref bytes 1) 8)
                       (ash (aref bytes 2) 16)
                       (ash (aref bytes 3) 24))))
    (unless (and (> len 64) (= magic #x43425844))
      (error "isel_spvdxbc: invalid DXBC container (~D bytes, magic ~X)" len magic)))
  (when *spvdxbc-out*
    (with-open-file (f *spvdxbc-out* :direction :output :element-type '(unsigned-byte 8)
                                     :if-exists :supersede)
      (dotimes (i len) (write-byte (aref bytes i) f))))
  (format t "spv->dxbc translate: ok (~D bytes)~%" len))

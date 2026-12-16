;;;; flow.lisp - CRX branches, jumps, calls, compare-and-branch, traps, and system control.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crx)

(defun crx-cmp-cond-p (cond4 width src dst)
  "Pure comparison predicate matching CRX condition COND4 on DST vs SRC at WIDTH bits."
  (declare (type (unsigned-byte 4) cond4) (type u8 width) (type u32 src dst))
  (let* ((mask (if (= width 32) #xFFFFFFFF (1- (ash 1 width))))
         (ud (logand dst mask))
         (us (logand src mask))
         (sd (crx-sign32 ud width))
         (ss (crx-sign32 us width)))
    (declare (type u32 mask ud us) (type (signed-byte 64) sd ss))
    (case cond4
      (0  (= ud us))
      (1  (/= ud us))
      (4  (> ud us))
      (5  (<= ud us))
      (6  (> sd ss))
      (7  (<= sd ss))
      (10 (< ud us))
      (11 (>= ud us))
      (12 (< sd ss))
      (13 (>= sd ss))
      (t  nil))))

;;; ---- No-operand control instructions (0x3002..0x3007) ----

(defcrx nop "00110000 00000010 ----------------"
  (:asm "nop")
  nil)

(defcrx retx "00110000 00000011 ----------------"
  (:asm "retx")
  (branch-to (reg gpr 14)))

(defcrx di "00110000 00000100 ----------------"
  (:asm "di")
  (crx-set-psr-bit cpu +psr-e+ 0)
  (crx-set-psr-bit cpu +psr-i+ 0))

(defcrx ei "00110000 00000101 ----------------"
  (:asm "ei")
  (crx-set-psr-bit cpu +psr-e+ 1)
  (crx-set-psr-bit cpu +psr-i+ 1))

(defcrx wait "00110000 00000110 ----------------"
  (:asm "wait")
  (setf (crx-cpu-stop cpu) 1))

(defcrx eiwait "00110000 00000111 ----------------"
  (:asm "eiwait")
  (crx-set-psr-bit cpu +psr-e+ 1)
  (crx-set-psr-bit cpu +psr-i+ 1)
  (setf (crx-cpu-stop cpu) 1))

;;; ---- Conditional branch b<cc>/br (0x70..0x7E with 8/16/32-bit escape) ----

(defcrx bcond "0111 cc:4 d8:8 w1:16"
  (:asm "bcond" cc d8 w1)
  (when (= cc 15) (raise :illegal))
  (when (crx-cond-p cc (crx-cpu-psr cpu))
    (let ((off 0))
      (declare (type (signed-byte 64) off))
      (cond
        ((= d8 #x7E) (setq off (ash (sext 16 w1) 1)))
        ((= d8 #x7F) (setq off (ash (the (signed-byte 64) (crx-sign32 (crx-i32 w1) 32)) 1)))
        (t           (setq off (ash (sext 8 d8) 1))))
      (branch-to (pc-rel off)))))

;;; ---- Branch if equal/not-equal to zero (0xB0..0xB5, dispu5 = 2*u4 + 2) ----

(defmacro def-crx-b0 (name opc8 width neg)
  `(defcrx ,name ,(format nil "~8,'0B u4:4 rd:4 ----------------" opc8)
     (:asm ,(string-downcase (symbol-name name)) rd u4)
     (let ((v (crx-read-gpr-w rd ,width)))
       (declare (type u32 v))
       (when ,(if neg '(/= v 0) '(= v 0))
         (branch-to (pc-rel (+ (ash u4 1) 2)))))))

(def-crx-b0 beq0b #xB0 8  nil)
(def-crx-b0 bne0b #xB1 8  t)
(def-crx-b0 beq0w #xB2 16 nil)
(def-crx-b0 bne0w #xB3 16 t)
(def-crx-b0 beq0d #xB4 32 nil)
(def-crx-b0 bne0d #xB5 32 t)

;;; ---- Compare and branch (0x308..0x30E disps9, 0x318..0x31E disps25) ----

(defmacro def-crx-cmpbr-pair (stem opc-short opc-long width imm-p)
  `(progn
     (defcrx ,(intern (format nil "~A-S" (symbol-name stem)))
             ,(format nil "0011 0000 ~4,'0B s4:4 rd:4 c4:4 d8:8" opc-short)
       (:asm ,(string-downcase (symbol-name stem)) c4 s4 rd d8)
       (let ((src ,(if imm-p
                       '(if (= s4 14) (crx-cst4 (logand (crx-w2) #xF)) (crx-cst4 s4))
                       `(crx-read-gpr-w s4 ,width)))
             (dst (crx-read-gpr-w rd ,width)))
         (declare (type u32 src dst))
         (when (crx-cmp-cond-p c4 ,width src dst)
           (branch-to (pc-rel (ash (sext 8 d8) 1))))))
     (defcrx ,(intern (format nil "~A-L" (symbol-name stem)))
             ,(format nil "0011 0001 ~4,'0B s4:4 rd:4 c4:4 d8h:8" opc-long)
       (:asm ,(string-downcase (symbol-name stem)) c4 s4 rd d8h)
       (let ((src ,(if imm-p '(crx-cst4 s4) `(crx-read-gpr-w s4 ,width)))
             (dst (crx-read-gpr-w rd ,width))
             (d24 (logior (ash d8h 16) (crx-w2))))
         (declare (type u32 src dst d24))
         (when (crx-cmp-cond-p c4 ,width src dst)
           (branch-to (pc-rel (ash (sext 24 d24) 1))))))))

(def-crx-cmpbr-pair cmpbr-rb #x8 #x8 8  nil)
(def-crx-cmpbr-pair cmpbr-rw #x9 #x9 16 nil)
(def-crx-cmpbr-pair cmpbr-rd #xA #xA 32 nil)
(def-crx-cmpbr-pair cmpbr-ib #xC #xC 8  t)
(def-crx-cmpbr-pair cmpbr-iw #xD #xD 16 t)
(def-crx-cmpbr-pair cmpbr-id #xE #xE 32 t)

;;; ---- Indirect conditional jump & jump-and-link ----

(defcrx jcond "1011 1010 cc:4 rs:4 ----------------"
  (:asm "jcond" cc rs)
  (when (= cc 15) (raise :illegal))
  (when (crx-cond-p cc (crx-cpu-psr cpu))
    (branch-to (reg gpr rs))))

(defcrx bal17 "0011 0000 0111 rd:4 d16:16"
  (:asm "bal" rd d16)
  (set-reg gpr rd (wrap 32 (+ (insn-pc) 4)))
  (branch-to (pc-rel (ash (sext 16 d16) 1))))

(defcrx bal32 "0011 0001 0111 rd:4 d16h:16"
  (:asm "bal" rd d16h)
  (set-reg gpr rd (wrap 32 (+ (insn-pc) 6)))
  (branch-to (pc-rel (ash (the (signed-byte 64) (crx-sign32 (crx-i32 d16h) 32)) 1))))

(defcrx jal-ra "1111 1111 1000 rs:4 ----------------"
  (:asm "jal" rs)
  (let ((target (reg gpr rs)))
    (declare (type u32 target))
    (set-reg gpr 14 (wrap 32 (+ (insn-pc) 2)))
    (branch-to target)))

(defcrx jal-reg2 "00110000 00001000 00110111 rd:4 rs:4"
  (:asm "jal" rd rs)
  (let ((target (reg gpr rs)))
    (declare (type u32 target))
    (set-reg gpr rd (wrap 32 (+ (insn-pc) 4)))
    (branch-to target)))

(defcrx jalid "00110000 00001000 00110011 rd:4 rs:4"
  (:asm "jalid" rd rs)
  (let ((target (reg gpr rs)))
    (declare (type u32 target))
    (set-reg gpr rd (wrap 32 (+ (insn-pc) 4)))
    (branch-to target)))

;;; ---- Decrement and branch (dbnzb/dbnzw/dbnzd) ----

(defmacro def-crx-dbnz (name opc17 opc32 width)
  `(progn
     (defcrx ,(intern (format nil "~A-17" (symbol-name name)))
             ,(format nil "0011 0000 ~4,'0B rd:4 d16:16" opc17)
       (:asm ,(string-downcase (symbol-name name)) rd d16)
       (let ((nv (logand (wrap 32 (1- (crx-read-gpr-w rd ,width)))
                         ,(if (= width 32) #xFFFFFFFF (1- (ash 1 width))))))
         (declare (type u32 nv))
         (crx-write-gpr-w rd ,width nv)
         (when (/= nv 0)
           (branch-to (pc-rel (ash (sext 16 d16) 1))))))
     (defcrx ,(intern (format nil "~A-32" (symbol-name name)))
             ,(format nil "0011 0001 ~4,'0B rd:4 d16h:16" opc32)
       (:asm ,(string-downcase (symbol-name name)) rd d16h)
       (let ((nv (logand (wrap 32 (1- (crx-read-gpr-w rd ,width)))
                         ,(if (= width 32) #xFFFFFFFF (1- (ash 1 width))))))
         (declare (type u32 nv))
         (crx-write-gpr-w rd ,width nv)
         (when (/= nv 0)
           (branch-to (pc-rel (ash (the (signed-byte 64) (crx-sign32 (crx-i32 d16h) 32)) 1))))))))

(def-crx-dbnz dbnzb #x4 #x4 8)
(def-crx-dbnz dbnzw #x5 #x5 16)
(def-crx-dbnz dbnzd #x6 #x6 32)

;;; ---- Trap, processor/coprocessor control, cache ----

(defcrx excp "1111 1111 1111 vec:4 ----------------"
  (:asm "excp" vec)
  (setf (crx-cpu-exc-vec cpu) vec)
  (if (= vec 6) (raise :div-zero) (raise :trap)))

(defcrx getrfid "1111 1111 1001 rd:4 ----------------"
  (:asm "getrfid" rd)
  (set-reg gpr rd (reg gpr 14)))

(defcrx setrfid "1111 1111 1010 rs:4 ----------------"
  (:asm "setrfid" rs)
  (set-reg gpr 14 (reg gpr rs)))

(defcrx mtpr "00110000 00001001 rs:8 pd:8"
  (:asm "mtpr" rs pd)
  (crx-write-preg cpu pd (crx-read-preg cpu rs)))

(defcrx mfpr "00110000 00001010 ps:8 rd:8"
  (:asm "mfpr" ps rd)
  (crx-write-preg cpu rd (crx-read-preg cpu ps)))

(defcrx cinv "00110000 00010000 00000000 0000 u4:4"
  (:asm "cinv" u4)
  nil)

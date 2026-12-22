;;;; exec.lisp - Sony SPC700 complete 256-opcode (00h..FFh) definsn definitions, decoder, executor, step and run.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.spc700)

;;; ---- 6-Operation ALU Dispatch (OR/AND/EOR/CMP/ADC/SBC) ------------------------------------------

(defun spc-alu-apply (cpu kind dst src)
  "apply ALU KIND (0=OR, 1=AND, 2=EOR, 3=CMP, 4=ADC, 5=SBC) to DST and SRC"
  (declare (type spc700 cpu) (type u8 kind dst src))
  (case kind
    (0 (spc-or8  cpu dst src))
    (1 (spc-and8 cpu dst src))
    (2 (spc-eor8 cpu dst src))
    (3 (spc-cmp8 cpu dst src) dst)
    (4 (spc-adc8 cpu dst src))
    (t (spc-sbc8 cpu dst src))))

;;; ---- Compile-Time Definsn Helpers ---------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun spc-bits8 (op)
    (format nil "~8,'0B" op))

  (defun spc-sym (&rest parts)
    (intern (apply #'concatenate 'string (mapcar #'string-upcase parts)) :isa.spc700)))

(defmacro defspc (op name doc &body body)
  `(definsn spc700 ,name ,(spc-bits8 op)
     (:doc ,doc)
     ,@body
     nil))

(defmacro defspc-alu-family (prefix kind wb)
  (let ((even-hi (ash kind 5))
        (odd-hi  (logior (ash kind 5) #x10)))
    (flet ((apply-a (src-form)
             (if (= wb 1)
                 `(setf (spc700-a cpu) (spc-alu-apply cpu ,kind (spc700-a cpu) ,src-form))
                 `(spc-alu-apply cpu ,kind (spc700-a cpu) ,src-form)))
           (apply-mem (ea-sym src-form)
             (if (= wb 1)
                 `(spc-wr8 ,ea-sym (spc-alu-apply cpu ,kind (spc-rd8 ,ea-sym) ,src-form))
                 `(spc-alu-apply cpu ,kind (spc-rd8 ,ea-sym) ,src-form))))
      `(progn
         (defspc ,(logior even-hi #x04) ,(spc-sym prefix "-a-dp") ,(format nil "~A A, dp" prefix)
           ,(apply-a '(spc-rd8 (spc-dp-addr cpu (spc-fetch8 cpu))))
           (spc-add-cycles cpu 3))
         (defspc ,(logior even-hi #x05) ,(spc-sym prefix "-a-abs") ,(format nil "~A A, !a16" prefix)
           ,(apply-a '(spc-rd8 (spc-fetch16 cpu)))
           (spc-add-cycles cpu 4))
         (defspc ,(logior even-hi #x06) ,(spc-sym prefix "-a-ix") ,(format nil "~A A, (X)" prefix)
           ,(apply-a '(spc-rd8 (spc-dp-addr cpu (spc700-x cpu))))
           (spc-add-cycles cpu 3))
         (defspc ,(logior even-hi #x07) ,(spc-sym prefix "-a-dpx-ind") ,(format nil "~A A, [dp+X]" prefix)
           (let* ((ptr (logand (+ (spc-fetch8 cpu) (spc700-x cpu)) #xFF))
                  (ea (spc-dp-rd16 cpu ptr)))
             (declare (type u8 ptr) (type u16 ea))
             ,(apply-a '(spc-rd8 ea)))
           (spc-add-cycles cpu 6))
         (defspc ,(logior even-hi #x08) ,(spc-sym prefix "-a-imm") ,(format nil "~A A, #imm" prefix)
           ,(apply-a '(spc-fetch8 cpu))
           (spc-add-cycles cpu 2))
         (defspc ,(logior even-hi #x09) ,(spc-sym prefix "-dp-dp") ,(format nil "~A dp_dst, dp_src" prefix)
           (let* ((src-v (spc-rd8 (spc-dp-addr cpu (spc-fetch8 cpu))))
                  (dst-ea (spc-dp-addr cpu (spc-fetch8 cpu))))
             (declare (type u8 src-v) (type u16 dst-ea))
             ,(apply-mem 'dst-ea 'src-v))
           (spc-add-cycles cpu 6))
         (defspc ,(logior odd-hi #x04) ,(spc-sym prefix "-a-dpx") ,(format nil "~A A, dp+X" prefix)
           (let ((ea (spc-dp-addr cpu (logand (+ (spc-fetch8 cpu) (spc700-x cpu)) #xFF))))
             (declare (type u16 ea))
             ,(apply-a '(spc-rd8 ea)))
           (spc-add-cycles cpu 4))
         (defspc ,(logior odd-hi #x05) ,(spc-sym prefix "-a-abs-x") ,(format nil "~A A, !a16+X" prefix)
           (let ((ea (logand (+ (spc-fetch16 cpu) (spc700-x cpu)) #xFFFF)))
             (declare (type u16 ea))
             ,(apply-a '(spc-rd8 ea)))
           (spc-add-cycles cpu 5))
         (defspc ,(logior odd-hi #x06) ,(spc-sym prefix "-a-abs-y") ,(format nil "~A A, !a16+Y" prefix)
           (let ((ea (logand (+ (spc-fetch16 cpu) (spc700-y cpu)) #xFFFF)))
             (declare (type u16 ea))
             ,(apply-a '(spc-rd8 ea)))
           (spc-add-cycles cpu 5))
         (defspc ,(logior odd-hi #x07) ,(spc-sym prefix "-a-dp-indy") ,(format nil "~A A, [dp]+Y" prefix)
           (let ((ea (logand (+ (spc-dp-rd16 cpu (spc-fetch8 cpu)) (spc700-y cpu)) #xFFFF)))
             (declare (type u16 ea))
             ,(apply-a '(spc-rd8 ea)))
           (spc-add-cycles cpu 6))
         (defspc ,(logior odd-hi #x08) ,(spc-sym prefix "-dp-imm") ,(format nil "~A dp, #imm" prefix)
           (let* ((imm (spc-fetch8 cpu))
                  (ea (spc-dp-addr cpu (spc-fetch8 cpu))))
             (declare (type u8 imm) (type u16 ea))
             ,(apply-mem 'ea 'imm))
           (spc-add-cycles cpu 5))
         (defspc ,(logior odd-hi #x09) ,(spc-sym prefix "-ix-iy") ,(format nil "~A (X), (Y)" prefix)
           (let* ((src-v (spc-rd8 (spc-dp-addr cpu (spc700-y cpu))))
                  (dst-ea (spc-dp-addr cpu (spc700-x cpu))))
             (declare (type u8 src-v) (type u16 dst-ea))
             ,(apply-mem 'dst-ea 'src-v))
           (spc-add-cycles cpu 5))))))

;;; ---- Bitfield Families: TCALL (x1), SET1/CLR1 (x2), BBS/BBC (x3) -------------------------------

(definsn spc700 tcall "n:4 0001"
  (:asm "tcall" n)
  (:doc "Table Call (vectors FFDEh - 2*n)")
  (let ((vec (- #xFFDE (* n 2))))
    (declare (type u16 vec))
    (spc-push16 cpu (spc700-pc cpu))
    (setf (spc700-pc cpu) (spc-rd16 vec))
    (spc-add-cycles cpu 8))
  nil)

(definsn spc700 set1 "b:3 0 0010"
  (:asm "set1" b)
  (:doc "Set bit B of direct-page byte")
  (let* ((ea (spc-dp-addr cpu (spc-fetch8 cpu)))
         (mask (ash 1 b))
         (v (spc-rd8 ea)))
    (declare (type u16 ea) (type u8 mask v))
    (spc-wr8 ea (logior v mask))
    (spc-add-cycles cpu 4))
  nil)

(definsn spc700 clr1 "b:3 1 0010"
  (:asm "clr1" b)
  (:doc "Clear bit B of direct-page byte")
  (let* ((ea (spc-dp-addr cpu (spc-fetch8 cpu)))
         (mask (ash 1 b))
         (v (spc-rd8 ea)))
    (declare (type u16 ea) (type u8 mask v))
    (spc-wr8 ea (logand v (logxor #xFF mask)))
    (spc-add-cycles cpu 4))
  nil)

(definsn spc700 bbs "b:3 0 0011"
  (:asm "bbs" b)
  (:doc "Branch if bit B of direct-page byte is set")
  (let* ((ea (spc-dp-addr cpu (spc-fetch8 cpu)))
         (rel (spc-fetch8 cpu))
         (bit-set (if (/= (logand (spc-rd8 ea) (ash 1 b)) 0) 1 0)))
    (declare (type u16 ea) (type u8 rel bit-set))
    (spc-add-cycles cpu 5)
    (spc-branch cpu rel bit-set))
  nil)

(definsn spc700 bbc "b:3 1 0011"
  (:asm "bbc" b)
  (:doc "Branch if bit B of direct-page byte is clear")
  (let* ((ea (spc-dp-addr cpu (spc-fetch8 cpu)))
         (rel (spc-fetch8 cpu))
         (bit-set (if (/= (logand (spc-rd8 ea) (ash 1 b)) 0) 1 0)))
    (declare (type u16 ea) (type u8 rel bit-set))
    (spc-add-cycles cpu 5)
    (spc-branch cpu rel (logxor bit-set 1)))
  nil)

;;; ---- 6-Operation ALU Group (04..BF, low nibble 4..9) --------------------------------------------

(defspc-alu-family "or"  0 1)
(defspc-alu-family "and" 1 1)
(defspc-alu-family "eor" 2 1)
(defspc-alu-family "cmp" 3 0)
(defspc-alu-family "adc" 4 1)
(defspc-alu-family "sbc" 5 1)

;;; ---- Low Nibble 0: Flags & Conditional Branches -------------------------------------------------

(defspc #x00 nop  "NOP"  (spc-add-cycles cpu 2))
(defspc #x10 bpl  "BPL rel" (let ((r (spc-fetch8 cpu))) (spc-add-cycles cpu 2) (spc-branch cpu r (if (= (logand (spc700-psw cpu) +psw-n+) 0) 1 0))))
(defspc #x20 clrp "CLRP" (spc-set-flag cpu +psw-p+ 0) (spc-add-cycles cpu 2))
(defspc #x30 bmi  "BMI rel" (let ((r (spc-fetch8 cpu))) (spc-add-cycles cpu 2) (spc-branch cpu r (if (/= (logand (spc700-psw cpu) +psw-n+) 0) 1 0))))
(defspc #x40 setp "SETP" (spc-set-flag cpu +psw-p+ 1) (spc-add-cycles cpu 2))
(defspc #x50 bvc  "BVC rel" (let ((r (spc-fetch8 cpu))) (spc-add-cycles cpu 2) (spc-branch cpu r (if (= (logand (spc700-psw cpu) +psw-v+) 0) 1 0))))
(defspc #x60 clrc "CLRC" (spc-set-flag cpu +psw-c+ 0) (spc-add-cycles cpu 2))
(defspc #x70 bvs  "BVS rel" (let ((r (spc-fetch8 cpu))) (spc-add-cycles cpu 2) (spc-branch cpu r (if (/= (logand (spc700-psw cpu) +psw-v+) 0) 1 0))))
(defspc #x80 setc "SETC" (spc-set-flag cpu +psw-c+ 1) (spc-add-cycles cpu 2))
(defspc #x90 bcc  "BCC rel" (let ((r (spc-fetch8 cpu))) (spc-add-cycles cpu 2) (spc-branch cpu r (if (= (logand (spc700-psw cpu) +psw-c+) 0) 1 0))))
(defspc #xA0 ei   "EI"   (spc-set-flag cpu +psw-i+ 1) (spc-add-cycles cpu 3))
(defspc #xB0 bcs  "BCS rel" (let ((r (spc-fetch8 cpu))) (spc-add-cycles cpu 2) (spc-branch cpu r (if (/= (logand (spc700-psw cpu) +psw-c+) 0) 1 0))))
(defspc #xC0 di   "DI"   (spc-set-flag cpu +psw-i+ 0) (spc-add-cycles cpu 3))
(defspc #xD0 bne  "BNE rel" (let ((r (spc-fetch8 cpu))) (spc-add-cycles cpu 2) (spc-branch cpu r (if (= (logand (spc700-psw cpu) +psw-z+) 0) 1 0))))
(defspc #xE0 clrv "CLRV" (spc-set-flag cpu (logior +psw-v+ +psw-h+) 0) (spc-add-cycles cpu 2))
(defspc #xF0 beq  "BEQ rel" (let ((r (spc-fetch8 cpu))) (spc-add-cycles cpu 2) (spc-branch cpu r (if (/= (logand (spc700-psw cpu) +psw-z+) 0) 1 0))))

;;; ---- C4..F9: MOV A/X & CMP X, #imm --------------------------------------------------------------

(defspc #xC4 mov-dp-a      "MOV dp, A"      (spc-wr8 (spc-dp-addr cpu (spc-fetch8 cpu)) (spc700-a cpu)) (spc-add-cycles cpu 4))
(defspc #xC5 mov-abs-a     "MOV !a16, A"    (spc-wr8 (spc-fetch16 cpu) (spc700-a cpu)) (spc-add-cycles cpu 5))
(defspc #xC6 mov-ix-a      "MOV (X), A"     (spc-wr8 (spc-dp-addr cpu (spc700-x cpu)) (spc700-a cpu)) (spc-add-cycles cpu 4))
(defspc #xC7 mov-dpx-ind-a "MOV [dp+X], A"  (spc-wr8 (spc-dp-rd16 cpu (logand (+ (spc-fetch8 cpu) (spc700-x cpu)) #xFF)) (spc700-a cpu)) (spc-add-cycles cpu 7))
(defspc #xC8 cmp-x-imm     "CMP X, #imm"    (spc-cmp8 cpu (spc700-x cpu) (spc-fetch8 cpu)) (spc-add-cycles cpu 2))
(defspc #xC9 mov-abs-x     "MOV !a16, X"    (spc-wr8 (spc-fetch16 cpu) (spc700-x cpu)) (spc-add-cycles cpu 5))
(defspc #xD4 mov-dpx-a     "MOV dp+X, A"    (spc-wr8 (spc-dp-addr cpu (logand (+ (spc-fetch8 cpu) (spc700-x cpu)) #xFF)) (spc700-a cpu)) (spc-add-cycles cpu 5))
(defspc #xD5 mov-abs-x-a   "MOV !a16+X, A"  (spc-wr8 (logand (+ (spc-fetch16 cpu) (spc700-x cpu)) #xFFFF) (spc700-a cpu)) (spc-add-cycles cpu 6))
(defspc #xD6 mov-abs-y-a   "MOV !a16+Y, A"  (spc-wr8 (logand (+ (spc-fetch16 cpu) (spc700-y cpu)) #xFFFF) (spc700-a cpu)) (spc-add-cycles cpu 6))
(defspc #xD7 mov-dp-indy-a "MOV [dp]+Y, A"  (spc-wr8 (logand (+ (spc-dp-rd16 cpu (spc-fetch8 cpu)) (spc700-y cpu)) #xFFFF) (spc700-a cpu)) (spc-add-cycles cpu 7))
(defspc #xD8 mov-dp-x      "MOV dp, X"      (spc-wr8 (spc-dp-addr cpu (spc-fetch8 cpu)) (spc700-x cpu)) (spc-add-cycles cpu 4))
(defspc #xD9 mov-dpy-x     "MOV dp+Y, X"    (spc-wr8 (spc-dp-addr cpu (logand (+ (spc-fetch8 cpu) (spc700-y cpu)) #xFF)) (spc700-x cpu)) (spc-add-cycles cpu 5))
(defspc #xE4 mov-a-dp      "MOV A, dp"      (setf (spc700-a cpu) (spc-set-nz8 cpu (spc-rd8 (spc-dp-addr cpu (spc-fetch8 cpu))))) (spc-add-cycles cpu 3))
(defspc #xE5 mov-a-abs     "MOV A, !a16"    (setf (spc700-a cpu) (spc-set-nz8 cpu (spc-rd8 (spc-fetch16 cpu)))) (spc-add-cycles cpu 4))
(defspc #xE6 mov-a-ix      "MOV A, (X)"     (setf (spc700-a cpu) (spc-set-nz8 cpu (spc-rd8 (spc-dp-addr cpu (spc700-x cpu))))) (spc-add-cycles cpu 3))
(defspc #xE7 mov-a-dpx-ind "MOV A, [dp+X]"  (setf (spc700-a cpu) (spc-set-nz8 cpu (spc-rd8 (spc-dp-rd16 cpu (logand (+ (spc-fetch8 cpu) (spc700-x cpu)) #xFF))))) (spc-add-cycles cpu 6))
(defspc #xE8 mov-a-imm     "MOV A, #imm"    (setf (spc700-a cpu) (spc-set-nz8 cpu (spc-fetch8 cpu))) (spc-add-cycles cpu 2))
(defspc #xE9 mov-x-abs     "MOV X, !a16"    (setf (spc700-x cpu) (spc-set-nz8 cpu (spc-rd8 (spc-fetch16 cpu)))) (spc-add-cycles cpu 4))
(defspc #xF4 mov-a-dpx     "MOV A, dp+X"    (setf (spc700-a cpu) (spc-set-nz8 cpu (spc-rd8 (spc-dp-addr cpu (logand (+ (spc-fetch8 cpu) (spc700-x cpu)) #xFF))))) (spc-add-cycles cpu 4))
(defspc #xF5 mov-a-abs-x   "MOV A, !a16+X"  (setf (spc700-a cpu) (spc-set-nz8 cpu (spc-rd8 (logand (+ (spc-fetch16 cpu) (spc700-x cpu)) #xFFFF)))) (spc-add-cycles cpu 5))
(defspc #xF6 mov-a-abs-y   "MOV A, !a16+Y"  (setf (spc700-a cpu) (spc-set-nz8 cpu (spc-rd8 (logand (+ (spc-fetch16 cpu) (spc700-y cpu)) #xFFFF)))) (spc-add-cycles cpu 5))
(defspc #xF7 mov-a-dp-indy "MOV A, [dp]+Y"  (setf (spc700-a cpu) (spc-set-nz8 cpu (spc-rd8 (logand (+ (spc-dp-rd16 cpu (spc-fetch8 cpu)) (spc700-y cpu)) #xFFFF)))) (spc-add-cycles cpu 6))
(defspc #xF8 mov-x-dp      "MOV X, dp"      (setf (spc700-x cpu) (spc-set-nz8 cpu (spc-rd8 (spc-dp-addr cpu (spc-fetch8 cpu))))) (spc-add-cycles cpu 3))
(defspc #xF9 mov-x-dpy     "MOV X, dp+Y"    (setf (spc700-x cpu) (spc-set-nz8 cpu (spc-rd8 (spc-dp-addr cpu (logand (+ (spc-fetch8 cpu) (spc700-y cpu)) #xFF))))) (spc-add-cycles cpu 4))

;;; ---- Low Nibble A: 13-bit Bit Ops, 16-bit YA Ops & MOV dp, dp -----------------------------------

(defspc #x0A or1-c-m "OR1 C, m.b"
  (let* ((w (spc-fetch16 cpu))
         (b (if (/= (logand (spc-rd8 (logand w #x1FFF)) (ash 1 (ash w -13))) 0) 1 0)))
    (when (= b 1) (spc-set-flag cpu +psw-c+ 1))
    (spc-add-cycles cpu 5)))

(defspc #x1A decw "DECW dp"
  (let* ((d (spc-fetch8 cpu))
         (v (logand (- (spc-dp-rd16 cpu d) 1) #xFFFF)))
    (spc-wr8 (spc-dp-addr cpu d) (logand v #xFF))
    (spc-wr8 (spc-dp-addr cpu (logand (+ d 1) #xFF)) (ash v -8))
    (spc-set-nz16 cpu v)
    (spc-add-cycles cpu 6)))

(defspc #x2A or1-c-not-m "OR1 C, /m.b"
  (let* ((w (spc-fetch16 cpu))
         (b (if (/= (logand (spc-rd8 (logand w #x1FFF)) (ash 1 (ash w -13))) 0) 1 0)))
    (when (= b 0) (spc-set-flag cpu +psw-c+ 1))
    (spc-add-cycles cpu 5)))

(defspc #x3A incw "INCW dp"
  (let* ((d (spc-fetch8 cpu))
         (v (logand (+ (spc-dp-rd16 cpu d) 1) #xFFFF)))
    (spc-wr8 (spc-dp-addr cpu d) (logand v #xFF))
    (spc-wr8 (spc-dp-addr cpu (logand (+ d 1) #xFF)) (ash v -8))
    (spc-set-nz16 cpu v)
    (spc-add-cycles cpu 6)))

(defspc #x4A and1-c-m "AND1 C, m.b"
  (let* ((w (spc-fetch16 cpu))
         (b (if (/= (logand (spc-rd8 (logand w #x1FFF)) (ash 1 (ash w -13))) 0) 1 0)))
    (when (= b 0) (spc-set-flag cpu +psw-c+ 0))
    (spc-add-cycles cpu 4)))

(defspc #x5A cmpw "CMPW YA, dp"
  (let* ((ya (spc700-ya cpu))
         (v (spc-dp-rd16 cpu (spc-fetch8 cpu))))
    (spc-set-flag cpu +psw-c+ (if (>= ya v) 1 0))
    (spc-set-nz16 cpu (logand (- ya v) #xFFFF))
    (spc-add-cycles cpu 4)))

(defspc #x6A and1-c-not-m "AND1 C, /m.b"
  (let* ((w (spc-fetch16 cpu))
         (b (if (/= (logand (spc-rd8 (logand w #x1FFF)) (ash 1 (ash w -13))) 0) 1 0)))
    (when (= b 1) (spc-set-flag cpu +psw-c+ 0))
    (spc-add-cycles cpu 4)))

(defspc #x7A addw "ADDW YA, dp"
  (spc-addw cpu (spc700-ya cpu) (spc-dp-rd16 cpu (spc-fetch8 cpu)))
  (spc-add-cycles cpu 5))

(defspc #x8A eor1-c-m "EOR1 C, m.b"
  (let* ((w (spc-fetch16 cpu))
         (b (if (/= (logand (spc-rd8 (logand w #x1FFF)) (ash 1 (ash w -13))) 0) 1 0)))
    (when (= b 1) (setf (spc700-psw cpu) (logxor (spc700-psw cpu) +psw-c+)))
    (spc-add-cycles cpu 5)))

(defspc #x9A subw "SUBW YA, dp"
  (spc-subw cpu (spc700-ya cpu) (spc-dp-rd16 cpu (spc-fetch8 cpu)))
  (spc-add-cycles cpu 5))

(defspc #xAA mov1-c-m "MOV1 C, m.b"
  (let* ((w (spc-fetch16 cpu))
         (b (if (/= (logand (spc-rd8 (logand w #x1FFF)) (ash 1 (ash w -13))) 0) 1 0)))
    (spc-set-flag cpu +psw-c+ b)
    (spc-add-cycles cpu 4)))

(defspc #xBA movw-ya-dp "MOVW YA, dp"
  (spc700-set-ya cpu (spc-set-nz16 cpu (spc-dp-rd16 cpu (spc-fetch8 cpu))))
  (spc-add-cycles cpu 5))

(defspc #xCA mov1-m-c "MOV1 m.b, C"
  (let* ((w (spc-fetch16 cpu))
         (ea (logand w #x1FFF))
         (mask (ash 1 (ash w -13)))
         (v (spc-rd8 ea)))
    (if (/= (logand (spc700-psw cpu) +psw-c+) 0)
        (spc-wr8 ea (logior v mask))
        (spc-wr8 ea (logand v (logxor #xFF mask))))
    (spc-add-cycles cpu 6)))

(defspc #xDA movw-dp-ya "MOVW dp, YA"
  (let ((d (spc-fetch8 cpu)))
    (spc-wr8 (spc-dp-addr cpu d) (spc700-a cpu))
    (spc-wr8 (spc-dp-addr cpu (logand (+ d 1) #xFF)) (spc700-y cpu))
    (spc-add-cycles cpu 5)))

(defspc #xEA not1 "NOT1 m.b"
  (let* ((w (spc-fetch16 cpu))
         (ea (logand w #x1FFF))
         (mask (ash 1 (ash w -13))))
    (spc-wr8 ea (logxor (spc-rd8 ea) mask))
    (spc-add-cycles cpu 5)))

(defspc #xFA mov-dp-dp "MOV dp_dst, dp_src"
  (let* ((v (spc-rd8 (spc-dp-addr cpu (spc-fetch8 cpu))))
         (dst (spc-dp-addr cpu (spc-fetch8 cpu))))
    (spc-wr8 dst v)
    (spc-add-cycles cpu 5)))

;;; ---- Low Nibbles B & C: Shifts, Rotates, INC/DEC, MOV Y -----------------------------------------

(defspc #x0B asl-dp  "ASL dp"   (let ((ea (spc-dp-addr cpu (spc-fetch8 cpu)))) (spc-wr8 ea (spc-asl8 cpu (spc-rd8 ea))) (spc-add-cycles cpu 4)))
(defspc #x0C asl-abs "ASL !a16" (let ((ea (spc-fetch16 cpu))) (spc-wr8 ea (spc-asl8 cpu (spc-rd8 ea))) (spc-add-cycles cpu 5)))
(defspc #x1B asl-dpx "ASL dp+X" (let ((ea (spc-dp-addr cpu (logand (+ (spc-fetch8 cpu) (spc700-x cpu)) #xFF)))) (spc-wr8 ea (spc-asl8 cpu (spc-rd8 ea))) (spc-add-cycles cpu 5)))
(defspc #x1C asl-a   "ASL A"    (setf (spc700-a cpu) (spc-asl8 cpu (spc700-a cpu))) (spc-add-cycles cpu 2))
(defspc #x2B rol-dp  "ROL dp"   (let ((ea (spc-dp-addr cpu (spc-fetch8 cpu)))) (spc-wr8 ea (spc-rol8 cpu (spc-rd8 ea))) (spc-add-cycles cpu 4)))
(defspc #x2C rol-abs "ROL !a16" (let ((ea (spc-fetch16 cpu))) (spc-wr8 ea (spc-rol8 cpu (spc-rd8 ea))) (spc-add-cycles cpu 5)))
(defspc #x3B rol-dpx "ROL dp+X" (let ((ea (spc-dp-addr cpu (logand (+ (spc-fetch8 cpu) (spc700-x cpu)) #xFF)))) (spc-wr8 ea (spc-rol8 cpu (spc-rd8 ea))) (spc-add-cycles cpu 5)))
(defspc #x3C rol-a   "ROL A"    (setf (spc700-a cpu) (spc-rol8 cpu (spc700-a cpu))) (spc-add-cycles cpu 2))
(defspc #x4B lsr-dp  "LSR dp"   (let ((ea (spc-dp-addr cpu (spc-fetch8 cpu)))) (spc-wr8 ea (spc-lsr8 cpu (spc-rd8 ea))) (spc-add-cycles cpu 4)))
(defspc #x4C lsr-abs "LSR !a16" (let ((ea (spc-fetch16 cpu))) (spc-wr8 ea (spc-lsr8 cpu (spc-rd8 ea))) (spc-add-cycles cpu 5)))
(defspc #x5B lsr-dpx "LSR dp+X" (let ((ea (spc-dp-addr cpu (logand (+ (spc-fetch8 cpu) (spc700-x cpu)) #xFF)))) (spc-wr8 ea (spc-lsr8 cpu (spc-rd8 ea))) (spc-add-cycles cpu 5)))
(defspc #x5C lsr-a   "LSR A"    (setf (spc700-a cpu) (spc-lsr8 cpu (spc700-a cpu))) (spc-add-cycles cpu 2))
(defspc #x6B ror-dp  "ROR dp"   (let ((ea (spc-dp-addr cpu (spc-fetch8 cpu)))) (spc-wr8 ea (spc-ror8 cpu (spc-rd8 ea))) (spc-add-cycles cpu 4)))
(defspc #x6C ror-abs "ROR !a16" (let ((ea (spc-fetch16 cpu))) (spc-wr8 ea (spc-ror8 cpu (spc-rd8 ea))) (spc-add-cycles cpu 5)))
(defspc #x7B ror-dpx "ROR dp+X" (let ((ea (spc-dp-addr cpu (logand (+ (spc-fetch8 cpu) (spc700-x cpu)) #xFF)))) (spc-wr8 ea (spc-ror8 cpu (spc-rd8 ea))) (spc-add-cycles cpu 5)))
(defspc #x7C ror-a   "ROR A"    (setf (spc700-a cpu) (spc-ror8 cpu (spc700-a cpu))) (spc-add-cycles cpu 2))
(defspc #x8B dec-dp  "DEC dp"   (let ((ea (spc-dp-addr cpu (spc-fetch8 cpu)))) (spc-wr8 ea (spc-set-nz8 cpu (logand (- (spc-rd8 ea) 1) #xFF))) (spc-add-cycles cpu 4)))
(defspc #x8C dec-abs "DEC !a16" (let ((ea (spc-fetch16 cpu))) (spc-wr8 ea (spc-set-nz8 cpu (logand (- (spc-rd8 ea) 1) #xFF))) (spc-add-cycles cpu 5)))
(defspc #x9B dec-dpx "DEC dp+X" (let ((ea (spc-dp-addr cpu (logand (+ (spc-fetch8 cpu) (spc700-x cpu)) #xFF)))) (spc-wr8 ea (spc-set-nz8 cpu (logand (- (spc-rd8 ea) 1) #xFF))) (spc-add-cycles cpu 5)))
(defspc #x9C dec-a   "DEC A"    (setf (spc700-a cpu) (spc-set-nz8 cpu (logand (- (spc700-a cpu) 1) #xFF))) (spc-add-cycles cpu 2))
(defspc #xAB inc-dp  "INC dp"   (let ((ea (spc-dp-addr cpu (spc-fetch8 cpu)))) (spc-wr8 ea (spc-set-nz8 cpu (logand (+ (spc-rd8 ea) 1) #xFF))) (spc-add-cycles cpu 4)))
(defspc #xAC inc-abs "INC !a16" (let ((ea (spc-fetch16 cpu))) (spc-wr8 ea (spc-set-nz8 cpu (logand (+ (spc-rd8 ea) 1) #xFF))) (spc-add-cycles cpu 5)))
(defspc #xBB inc-dpx "INC dp+X" (let ((ea (spc-dp-addr cpu (logand (+ (spc-fetch8 cpu) (spc700-x cpu)) #xFF)))) (spc-wr8 ea (spc-set-nz8 cpu (logand (+ (spc-rd8 ea) 1) #xFF))) (spc-add-cycles cpu 5)))
(defspc #xBC inc-a   "INC A"    (setf (spc700-a cpu) (spc-set-nz8 cpu (logand (+ (spc700-a cpu) 1) #xFF))) (spc-add-cycles cpu 2))
(defspc #xCB mov-dp-y  "MOV dp, Y"   (spc-wr8 (spc-dp-addr cpu (spc-fetch8 cpu)) (spc700-y cpu)) (spc-add-cycles cpu 4))
(defspc #xCC mov-abs-y "MOV !a16, Y" (spc-wr8 (spc-fetch16 cpu) (spc700-y cpu)) (spc-add-cycles cpu 5))
(defspc #xDB mov-dpx-y "MOV dp+X, Y" (spc-wr8 (spc-dp-addr cpu (logand (+ (spc-fetch8 cpu) (spc700-x cpu)) #xFF)) (spc700-y cpu)) (spc-add-cycles cpu 5))
(defspc #xDC dec-y     "DEC Y"       (setf (spc700-y cpu) (spc-set-nz8 cpu (logand (- (spc700-y cpu) 1) #xFF))) (spc-add-cycles cpu 2))
(defspc #xEB mov-y-dp  "MOV Y, dp"   (setf (spc700-y cpu) (spc-set-nz8 cpu (spc-rd8 (spc-dp-addr cpu (spc-fetch8 cpu))))) (spc-add-cycles cpu 3))
(defspc #xEC mov-y-abs "MOV Y, !a16" (setf (spc700-y cpu) (spc-set-nz8 cpu (spc-rd8 (spc-fetch16 cpu)))) (spc-add-cycles cpu 4))
(defspc #xFB mov-y-dpx "MOV Y, dp+X" (setf (spc700-y cpu) (spc-set-nz8 cpu (spc-rd8 (spc-dp-addr cpu (logand (+ (spc-fetch8 cpu) (spc700-x cpu)) #xFF))))) (spc-add-cycles cpu 4))
(defspc #xFC inc-y     "INC Y"       (setf (spc700-y cpu) (spc-set-nz8 cpu (logand (+ (spc700-y cpu) 1) #xFF))) (spc-add-cycles cpu 2))

;;; ---- Low Nibble D: PUSH, Reg Transfers, INC/DEC X, CMP Y, #imm, NOTC ----------------------------

(defspc #x0D push-p    "PUSH PSW"    (spc-push8 cpu (spc700-psw cpu)) (spc-add-cycles cpu 4))
(defspc #x1D dec-x     "DEC X"       (setf (spc700-x cpu) (spc-set-nz8 cpu (logand (- (spc700-x cpu) 1) #xFF))) (spc-add-cycles cpu 2))
(defspc #x2D push-a    "PUSH A"      (spc-push8 cpu (spc700-a cpu)) (spc-add-cycles cpu 4))
(defspc #x3D inc-x     "INC X"       (setf (spc700-x cpu) (spc-set-nz8 cpu (logand (+ (spc700-x cpu) 1) #xFF))) (spc-add-cycles cpu 2))
(defspc #x4D push-x    "PUSH X"      (spc-push8 cpu (spc700-x cpu)) (spc-add-cycles cpu 4))
(defspc #x5D mov-x-a   "MOV X, A"    (setf (spc700-x cpu) (spc-set-nz8 cpu (spc700-a cpu))) (spc-add-cycles cpu 2))
(defspc #x6D push-y    "PUSH Y"      (spc-push8 cpu (spc700-y cpu)) (spc-add-cycles cpu 4))
(defspc #x7D mov-a-x   "MOV A, X"    (setf (spc700-a cpu) (spc-set-nz8 cpu (spc700-x cpu))) (spc-add-cycles cpu 2))
(defspc #x8D mov-y-imm "MOV Y, #imm" (setf (spc700-y cpu) (spc-set-nz8 cpu (spc-fetch8 cpu))) (spc-add-cycles cpu 2))
(defspc #x9D mov-x-sp  "MOV X, SP"   (setf (spc700-x cpu) (spc-set-nz8 cpu (spc700-sp cpu))) (spc-add-cycles cpu 2))
(defspc #xAD cmp-y-imm "CMP Y, #imm" (spc-cmp8 cpu (spc700-y cpu) (spc-fetch8 cpu)) (spc-add-cycles cpu 2))
(defspc #xBD mov-sp-x  "MOV SP, X"   (setf (spc700-sp cpu) (spc700-x cpu)) (spc-add-cycles cpu 2))
(defspc #xCD mov-x-imm "MOV X, #imm" (setf (spc700-x cpu) (spc-set-nz8 cpu (spc-fetch8 cpu))) (spc-add-cycles cpu 2))
(defspc #xDD mov-a-y   "MOV A, Y"    (setf (spc700-a cpu) (spc-set-nz8 cpu (spc700-y cpu))) (spc-add-cycles cpu 2))
(defspc #xED notc      "NOTC"        (setf (spc700-psw cpu) (logxor (spc700-psw cpu) +psw-c+)) (spc-add-cycles cpu 3))
(defspc #xFD mov-y-a   "MOV Y, A"    (setf (spc700-y cpu) (spc-set-nz8 cpu (spc700-a cpu))) (spc-add-cycles cpu 2))

;;; ---- Low Nibble E: TSET1, TCLR1, CMP X/Y, CBNE, DBNZ, POP, DIV, DAS -----------------------------

(defspc #x0E tset1 "TSET1 !a16"
  (let* ((ea (spc-fetch16 cpu)) (v (spc-rd8 ea)))
    (spc-set-nz8 cpu (logand (- (spc700-a cpu) v) #xFF))
    (spc-wr8 ea (logior v (spc700-a cpu)))
    (spc-add-cycles cpu 6)))

(defspc #x1E cmp-x-abs "CMP X, !a16"
  (spc-cmp8 cpu (spc700-x cpu) (spc-rd8 (spc-fetch16 cpu)))
  (spc-add-cycles cpu 4))

(defspc #x2E cbne-dp "CBNE dp, rel"
  (let* ((v (spc-rd8 (spc-dp-addr cpu (spc-fetch8 cpu)))) (r (spc-fetch8 cpu)))
    (spc-add-cycles cpu 5)
    (spc-branch cpu r (if (/= (spc700-a cpu) v) 1 0))))

(defspc #x3E cmp-x-dp "CMP X, dp"
  (spc-cmp8 cpu (spc700-x cpu) (spc-rd8 (spc-dp-addr cpu (spc-fetch8 cpu))))
  (spc-add-cycles cpu 3))

(defspc #x4E tclr1 "TCLR1 !a16"
  (let* ((ea (spc-fetch16 cpu)) (v (spc-rd8 ea)))
    (spc-set-nz8 cpu (logand (- (spc700-a cpu) v) #xFF))
    (spc-wr8 ea (logand v (logxor #xFF (spc700-a cpu))))
    (spc-add-cycles cpu 6)))

(defspc #x5E cmp-y-abs "CMP Y, !a16"
  (spc-cmp8 cpu (spc700-y cpu) (spc-rd8 (spc-fetch16 cpu)))
  (spc-add-cycles cpu 4))

(defspc #x6E dbnz-dp "DBNZ dp, rel"
  (let* ((ea (spc-dp-addr cpu (spc-fetch8 cpu)))
         (nv (logand (- (spc-rd8 ea) 1) #xFF))
         (r (spc-fetch8 cpu)))
    (spc-wr8 ea nv)
    (spc-add-cycles cpu 5)
    (spc-branch cpu r (if (/= nv 0) 1 0))))

(defspc #x7E cmp-y-dp "CMP Y, dp"
  (spc-cmp8 cpu (spc700-y cpu) (spc-rd8 (spc-dp-addr cpu (spc-fetch8 cpu))))
  (spc-add-cycles cpu 3))

(defspc #x8E pop-p "POP PSW"
  (setf (spc700-psw cpu) (spc-pop8 cpu))
  (spc-add-cycles cpu 4))

(defspc #x9E div-ya-x "DIV YA, X"
  (spc-div cpu)
  (spc-add-cycles cpu 12))

(defspc #xAE pop-a "POP A"
  (setf (spc700-a cpu) (spc-pop8 cpu))
  (spc-add-cycles cpu 4))

(defspc #xBE das "DAS A"
  (spc-das cpu)
  (spc-add-cycles cpu 3))

(defspc #xCE pop-x "POP X"
  (setf (spc700-x cpu) (spc-pop8 cpu))
  (spc-add-cycles cpu 4))

(defspc #xDE cbne-dpx "CBNE dp+X, rel"
  (let* ((v (spc-rd8 (spc-dp-addr cpu (logand (+ (spc-fetch8 cpu) (spc700-x cpu)) #xFF))))
         (r (spc-fetch8 cpu)))
    (spc-add-cycles cpu 6)
    (spc-branch cpu r (if (/= (spc700-a cpu) v) 1 0))))

(defspc #xEE pop-y "POP Y"
  (setf (spc700-y cpu) (spc-pop8 cpu))
  (spc-add-cycles cpu 4))

(defspc #xFE dbnz-y "DBNZ Y, rel"
  (let ((ny (logand (- (spc700-y cpu) 1) #xFF)) (r (spc-fetch8 cpu)))
    (setf (spc700-y cpu) ny)
    (spc-add-cycles cpu 4)
    (spc-branch cpu r (if (/= ny 0) 1 0))))

;;; ---- Low Nibble F: BRK, JMP, BRA, CALL, PCALL, RET, RETI, MOV, XCN, MUL, DAA, SLEEP, STOP -------

(defspc #x0F brk "BRK"
  (spc-push16 cpu (spc700-pc cpu))
  (spc-push8 cpu (spc700-psw cpu))
  (spc-set-flag cpu +psw-b+ 1)
  (spc-set-flag cpu +psw-i+ 0)
  (setf (spc700-pc cpu) (spc-rd16 +vec-brk+))
  (spc-add-cycles cpu 8))

(defspc #x1F jmp-abs-x "JMP [!a16+X]"
  (let ((ea (logand (+ (spc-fetch16 cpu) (spc700-x cpu)) #xFFFF)))
    (setf (spc700-pc cpu) (spc-rd16 ea))
    (spc-add-cycles cpu 6)))

(defspc #x2F bra "BRA rel"
  (let ((r (spc-fetch8 cpu)))
    (spc-add-cycles cpu 2)
    (spc-branch cpu r 1)))

(defspc #x3F call "CALL !a16"
  (let ((t16 (spc-fetch16 cpu)))
    (spc-push16 cpu (spc700-pc cpu))
    (setf (spc700-pc cpu) t16)
    (spc-add-cycles cpu 8)))

(defspc #x4F pcall "PCALL u8"
  (let ((u (spc-fetch8 cpu)))
    (spc-push16 cpu (spc700-pc cpu))
    (setf (spc700-pc cpu) (logior #xFF00 u))
    (spc-add-cycles cpu 6)))

(defspc #x5F jmp-abs "JMP !a16"
  (setf (spc700-pc cpu) (spc-fetch16 cpu))
  (spc-add-cycles cpu 3))

(defspc #x6F ret "RET"
  (setf (spc700-pc cpu) (spc-pop16 cpu))
  (spc-add-cycles cpu 5))

(defspc #x7F reti "RETI"
  (setf (spc700-psw cpu) (spc-pop8 cpu)
        (spc700-pc cpu) (spc-pop16 cpu))
  (spc-add-cycles cpu 6))

(defspc #x8F mov-dp-imm "MOV dp, #imm"
  (let* ((imm (spc-fetch8 cpu)) (dst (spc-dp-addr cpu (spc-fetch8 cpu))))
    (spc-wr8 dst imm)
    (spc-add-cycles cpu 5)))

(defspc #x9F xcn "XCN A"
  (let ((a (spc700-a cpu)))
    (setf (spc700-a cpu) (spc-set-nz8 cpu (logior (ash a -4) (logand (ash a 4) #xF0))))
    (spc-add-cycles cpu 5)))

(defspc #xAF mov-xinc-a "MOV (X)+, A"
  (let ((x (spc700-x cpu)))
    (spc-wr8 (spc-dp-addr cpu x) (spc700-a cpu))
    (setf (spc700-x cpu) (logand (+ x 1) #xFF))
    (spc-add-cycles cpu 4)))

(defspc #xBF mov-a-xinc "MOV A, (X)+"
  (let ((x (spc700-x cpu)))
    (setf (spc700-a cpu) (spc-set-nz8 cpu (spc-rd8 (spc-dp-addr cpu x)))
          (spc700-x cpu) (logand (+ x 1) #xFF))
    (spc-add-cycles cpu 4)))

(defspc #xCF mul-ya "MUL YA"
  (spc-mul cpu)
  (spc-add-cycles cpu 9))

(defspc #xDF daa "DAA A"
  (spc-daa cpu)
  (spc-add-cycles cpu 3))

(defspc #xEF sleep "SLEEP"
  (setf (spc700-stopped cpu) 1)
  (spc-add-cycles cpu 3))

(defspc #xFF stop "STOP"
  (setf (spc700-stopped cpu) 1)
  (spc-add-cycles cpu 3))

;;; ---- Decoder & Executor -------------------------------------------------------------------------

(defun spc700-illegal (cpu insn)
  (declare (type spc700 cpu) (type (unsigned-byte 8) insn))
  (setf (spc700-exc cpu) +exc-refused+
        (spc700-refused cpu) insn)
  nil)

(define-decoder spc700-decode spc700)
(define-executor spc700-execute spc700 :illegal spc700-illegal)

;;; ---- Reset & Single Instruction Execution -------------------------------------------------------

(defun spc700-reset (cpu)
  "reset Sony SPC700 from FFFEh reset vector"
  (declare (type spc700 cpu))
  (let ((pc (spc-rd16 +vec-reset+)))
    (declare (type u16 pc))
    (setf (spc700-a cpu) 0
          (spc700-x cpu) 0
          (spc700-y cpu) 0
          (spc700-sp cpu) #xEF
          (spc700-psw cpu) +psw-z+
          (spc700-pc cpu) pc
          (spc700-npc cpu) pc
          (spc700-stopped cpu) 0
          (spc700-cycles cpu) 0
          (spc700-exc cpu) 0
          (spc700-refused cpu) 0))
  nil)

(defun spc700-step (cpu)
  "execute one Sony SPC700 instruction across the full 256-opcode space"
  (declare (type spc700 cpu))
  (when (/= (spc700-stopped cpu) 0)
    (spc-add-cycles cpu 2)
    (return-from spc700-step nil))
  (let ((op (spc-fetch8 cpu)))
    (declare (type u8 op))
    (spc700-execute cpu op))
  (setf (spc700-npc cpu) (spc700-pc cpu))
  nil)

(defun spc700-run (cpu n)
  "execute up to N Sony SPC700 instructions, stopping on refusal or STOP/SLEEP"
  (declare (type spc700 cpu) (type u32 n))
  (dotimes (i n)
    (when (or (/= (spc700-exc cpu) 0) (/= (spc700-stopped cpu) 0)) (return))
    (spc700-step cpu))
  nil)

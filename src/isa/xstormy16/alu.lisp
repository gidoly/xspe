;;;; alu.lisp - Xstormy16 arithmetic, logic, shifts, rotates, bit ops, multiply and divide.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.xstormy16)

;;; ---- Helpers ----

(defun st-rev16 (v)
  "Bit-reverse the low 16 bits of V."
  (declare (type (unsigned-byte 32) v))
  (let* ((x (logand v #xFFFF))
         (x (logior (ash (logand x #x5555) 1) (logand (ash x -1) #x5555)))
         (x (logior (ash (logand x #x3333) 2) (logand (ash x -2) #x3333)))
         (x (logior (ash (logand x #x0F0F) 4) (logand (ash x -4) #x0F0F))))
    (logior (wrap 16 (ash x 8)) (logand (ash x -8) #xFF))))

(defmacro set-mem-psw8 (addr val)
  "Write byte VAL to ADDR and update PSW Z8/Z16/PT/S keeping Rpsw."
  `(let ((v (wrap 16 ,val)))
     (set-reg gr 14 (logior (logand (reg gr 14) #xFF9C) (st-basic-psw v 0)))
     (set-mem 8 ,addr (wrap 8 v))))

(defmacro set-mem-psw-r0 (val)
  "Set R0 to VAL and update PSW Z8/Z16/PT/S keeping Rpsw."
  `(let ((v (wrap 16 ,val)))
     (set-reg gr 14 (logior (logand (reg gr 14) #xFF9C) (st-basic-psw v 1)))
     (set-reg gr 0 v)))

(defmacro st-rrc (rd sh)
  `(let* ((v (reg gr ,rd))
          (s (logand ,sh #xF))
          (cy (psw-flag +psw-cy+))
          (x17 (logior (ash cy 16) v))
          (r (if (= s 0)
                 x17
                 (logior (ash x17 (- s)) (wrap 17 (ash x17 (- 17 s)))))))
     (set-psw-carry ,rd (wrap 16 r) (logand (ash r -16) 1) 1)))

(defmacro st-rlc (rd sh)
  `(let* ((v (reg gr ,rd))
          (s (logand ,sh #xF))
          (cy (psw-flag +psw-cy+))
          (x17 (logior (ash cy 16) v))
          (r (if (= s 0)
                 x17
                 (logior (wrap 17 (ash x17 s)) (ash x17 (- s 17))))))
     (set-psw-carry ,rd (wrap 16 r) (logand (ash r -16) 1) 1)))

(defmacro st-shr (rd sh)
  `(let* ((v (reg gr ,rd))
          (s (logand ,sh #xF))
          (cy (psw-flag +psw-cy+)))
     (if (= s 0)
         (set-psw-carry ,rd v cy 1)
         (set-psw-carry ,rd (wrap 16 (ash v (- s))) (logand (ash v (- 1 s)) 1) 1))))

(defmacro st-shl (rd sh)
  `(let* ((v (reg gr ,rd))
          (s (logand ,sh #xF))
          (cy (psw-flag +psw-cy+)))
     (if (= s 0)
         (set-psw-carry ,rd v cy 1)
         (set-psw-carry ,rd (wrap 16 (ash v s)) (logand (ash v (- s 16)) 1) 1))))

(defmacro st-asr (rd sh)
  `(let* ((v (reg gr ,rd))
          (s (logand ,sh #xF))
          (cy (psw-flag +psw-cy+))
          (sv (sext 16 v)))
     (if (= s 0)
         (set-psw-carry ,rd v cy 1)
         (set-psw-carry ,rd (wrap 16 (ash sv (- s))) (logand (ash sv (- 1 s)) 1) 1))))

;;; ---- Mask, Swap, Byte/Bit Utility ----

(defst maskgrgr (:w16 3 3 rs rd)
  (:asm "mask" rd rs) (:doc "MASK Rd, Rs")
  (set-psw-basic rd
    (logior (logand (reg gr rd) (lognot (reg gr rs)))
            (logand (psw-reg) (reg gr rs)))
    1))

(defst maskgrimm16 (:w32 3 0 14 rd imm16)
  (:asm "mask" rd imm16) (:doc "MASK Rd, #imm16")
  (set-psw-basic rd
    (logior (logand (reg gr rd) (lognot imm16))
            (logand (psw-reg) imm16))
    1))

(defst swpn (:w16 3 0 9 rd)
  (:asm "swpn" rd) (:doc "SWPN Rd")
  (let ((v (reg gr rd)))
    (set-psw-basic rd
      (logior (logand v #xFF00)
              (logand (ash v 4) #x00F0)
              (logand (ash v -4) #x000F))
      0)))

(defst swpb (:w16 3 0 8 rd)
  (:asm "swpb" rd) (:doc "SWPB Rd")
  (let ((v (reg gr rd)))
    (set-psw-basic rd
      (logior (wrap 16 (ash v 8)) (logand (ash v -8) #xFF))
      1)))

(defst swpw (:w16 3 2 rs rd)
  (:asm "swpw" rd rs) (:doc "SWPW Rd, Rs")
  (let ((tmp (reg gr rs)))
    (set-reg gr rs (reg gr rd))
    (set-psw-basic rd tmp 1)))

(defst cbwgr (:w16 3 0 10 rd)
  (:asm "cbw" rd) (:doc "CBW Rd")
  (set-psw-basic rd (wrap 16 (sext 8 (reg gr rd))) 1))

(defst revgr (:w16 3 0 15 rd)
  (:asm "rev" rd) (:doc "REV Rd")
  (set-psw-basic rd (st-rev16 (reg gr rd)) 1))

(defst notgr (:w16 3 0 11 rd)
  (:asm "not" rd) (:doc "NOT Rd")
  (set-psw-basic rd (lognot (reg gr rd)) 1))

;;; ---- Logic: AND, OR, XOR ----

(defmacro def-logic-family (mnem op2r op2i op3w cl-op)
  (let ((n-gr (intern (format nil "~AGRGR" mnem)))
        (n-i8 (intern (format nil "~AIMM8" mnem)))
        (n-i16 (intern (format nil "~AGRIMM16" mnem)))
        (ms (string-downcase (symbol-name mnem))))
    `(progn
       (defst ,n-gr (:w16 4 ,op2r rs rd)
         (:asm ,ms rd rs)
         (set-psw-basic rd (,cl-op (reg gr rd) (reg gr rs)) 1))
       (defst ,n-i8 (:w16 4 ,op2i immhi immlo)
         (:asm ,ms (:split immhi immlo))
         (let ((rx (rpsw-num))
               (imm8 (logior (ash immhi 4) immlo)))
           (set-psw-basic rx (,cl-op (reg gr rx) imm8) 1)))
       (defst ,n-i16 (:w32 3 1 ,op3w rd imm16)
         (:asm ,ms rd imm16)
         (set-psw-basic rd (,cl-op (reg gr rd) imm16) 1)))))

(def-logic-family and 0 1 0 logand)
(def-logic-family or  2 3 1 logior)
(def-logic-family xor 4 5 2 logxor)

;;; ---- Arithmetic: ADD, ADC, SUB, SBC, INC, DEC ----

(defmacro def-arith-family (mnem op2r op2i4 op2i8 op3w set-mac use-cy)
  (let ((n-gr (intern (format nil "~AGRGR" mnem)))
        (n-i4 (intern (format nil "~AGRIMM4" mnem)))
        (n-i8 (intern (format nil "~AIMM8" mnem)))
        (n-i16 (intern (format nil "~AGRIMM16" mnem)))
        (ms (string-downcase (symbol-name mnem)))
        (cf (if use-cy '(psw-flag +psw-cy+) 0)))
    `(progn
       (defst ,n-gr (:w16 4 ,op2r rs rd)
         (:asm ,ms rd rs)
         (,set-mac rd (reg gr rd) (reg gr rs) ,cf))
       (defst ,n-i4 (:w16 5 ,op2i4 imm4 rd)
         (:asm ,ms rd imm4)
         (,set-mac rd (reg gr rd) imm4 ,cf))
       (defst ,n-i8 (:w16 5 ,op2i8 immhi immlo)
         (:asm ,ms (:split immhi immlo))
         (let ((rx (rpsw-num))
               (imm8 (logior (ash immhi 4) immlo)))
           (,set-mac rx (reg gr rx) imm8 ,cf)))
       (defst ,n-i16 (:w32 3 1 ,op3w rd imm16)
         (:asm ,ms rd imm16)
         (,set-mac rd (reg gr rd) imm16 ,cf)))))

(def-arith-family add  9 1  9 4 set-psw-add nil)
(def-arith-family adc 11 3 11 5 set-psw-add t)
(def-arith-family sub 13 5 13 6 set-psw-sub nil)
(def-arith-family sbc 15 7 15 7 set-psw-sub t)

(defst incgrimm2 (:w16 3 0 ((0 2) (imm2 2)) rd)
  (:asm "inc" rd (:inc imm2)) (:doc "INC Rd, #1..4")
  (set-psw-basic rd (+ (reg gr rd) (+ imm2 1)) 1))

(defst decgrimm2 (:w16 3 0 ((1 2) (imm2 2)) rd)
  (:asm "dec" rd (:inc imm2)) (:doc "DEC Rd, #1..4")
  (set-psw-basic rd (- (reg gr rd) (+ imm2 1)) 1))

;;; ---- Rotates & Shifts ----

(defst rrcgrgr (:w16 3 8 rs rd) (:asm "rrc" rd rs) (st-rrc rd (reg gr rs)))
(defst rrcgrimm4 (:w16 3 9 imm4 rd) (:asm "rrc" rd imm4) (st-rrc rd imm4))
(defst rlcgrgr (:w16 3 10 rs rd) (:asm "rlc" rd rs) (st-rlc rd (reg gr rs)))
(defst rlcgrimm4 (:w16 3 11 imm4 rd) (:asm "rlc" rd imm4) (st-rlc rd imm4))
(defst shrgrgr (:w16 3 12 rs rd) (:asm "shr" rd rs) (st-shr rd (reg gr rs)))
(defst shrgrimm (:w16 3 13 imm4 rd) (:asm "shr" rd imm4) (st-shr rd imm4))
(defst shlgrgr (:w16 3 14 rs rd) (:asm "shl" rd rs) (st-shl rd (reg gr rs)))
(defst shlgrimm (:w16 3 15 imm4 rd) (:asm "shl" rd imm4) (st-shl rd imm4))
(defst asrgrgr (:w16 3 6 rs rd) (:asm "asr" rd rs) (st-asr rd (reg gr rs)))
(defst asrgrimm (:w16 3 7 imm4 rd) (:asm "asr" rd imm4) (st-asr rd imm4))

;;; ---- Bit Set / Clear ----

(defst set1grimm (:w16 0 9 imm4 rd)
  (:asm "set1" rd imm4)
  (set-psw-basic rd (logior (reg gr rd) (ash 1 imm4)) 1))

(defst set1grgr (:w16 0 11 rs rd)
  (:asm "set1" rd rs)
  (set-psw-basic rd (logior (reg gr rd) (ash 1 (logand (reg gr rs) #xF))) 1))

(defst set1lmemimm (:w16 14 ((imm3 3) (1 1)) immhi immlo)
  (:asm "set1" (:split immhi immlo) imm3)
  (let ((a (logior (ash immhi 4) immlo)))
    (set-mem-psw8 a (logior (mem 8 a) (ash 1 imm3)))))

(defst set1hmemimm (:w16 15 ((imm3 3) (1 1)) immhi immlo)
  (:asm "set1" (:hmem immhi immlo) imm3)
  (let ((a (+ #x7F00 (logior (ash immhi 4) immlo))))
    (set-mem-psw8 a (logior (mem 8 a) (ash 1 imm3)))))

(defst clr1grimm (:w16 0 8 imm4 rd)
  (:asm "clr1" rd imm4)
  (set-psw-basic rd (logand (reg gr rd) (lognot (ash 1 imm4))) 1))

(defst clr1grgr (:w16 0 10 rs rd)
  (:asm "clr1" rd rs)
  (set-psw-basic rd (logand (reg gr rd) (lognot (ash 1 (logand (reg gr rs) #xF)))) 1))

(defst clr1lmemimm (:w16 14 ((imm3 3) (0 1)) immhi immlo)
  (:asm "clr1" (:split immhi immlo) imm3)
  (let ((a (logior (ash immhi 4) immlo)))
    (set-mem-psw8 a (logand (mem 8 a) (lognot (ash 1 imm3))))))

(defst clr1hmemimm (:w16 15 ((imm3 3) (0 1)) immhi immlo)
  (:asm "clr1" (:hmem immhi immlo) imm3)
  (let ((a (+ #x7F00 (logior (ash immhi 4) immlo))))
    (set-mem-psw8 a (logand (mem 8 a) (lognot (ash 1 imm3))))))

;;; ---- Multiply & Divide ----

(defst mul (:w16 0 0 13 0)
  (:asm "mul") (:doc "MUL: R1:R0 <- R0 * R2 (unsigned)")
  (let ((val (* (reg gr 0) (reg gr 2))))
    (set-reg gr 14 (logior (logand (reg gr 14) #xFF9C) (st-basic-psw (wrap 16 val) 1)))
    (set-reg gr 0 (wrap 16 val))
    (set-reg gr 1 (wrap 16 (ash val -16)))))

(defst div (:w16 0 0 12 0)
  (:asm "div") (:doc "DIV: R0 <- R0 / R2, R1 <- R0 % R2 (unsigned)")
  (let ((d (reg gr 2)) (n (reg gr 0)))
    (if (= d 0)
        (raise :divide-error)
        (progn
          (set-reg gr 1 (wrap 16 (rem n d)))
          (set-mem-psw-r0 (truncate n d))))))

(defst sdiv (:w16 0 0 12 8)
  (:asm "sdiv") (:doc "SDIV: R0 <- R0 / R2, R1 <- R0 % R2 (signed)")
  (let ((d (sext 16 (reg gr 2))) (n (sext 16 (reg gr 0))))
    (if (= d 0)
        (raise :divide-error)
        (progn
          (set-reg gr 1 (wrap 16 (rem n d)))
          (set-mem-psw-r0 (truncate n d))))))

(defst divlh (:w16 0 0 14 0)
  (:asm "divlh") (:doc "DIVLH: R0 <- R1:R0 / R2, R1 <- R1:R0 % R2 (unsigned)")
  (let ((d (reg gr 2))
        (n (logior (ash (reg gr 1) 16) (reg gr 0))))
    (if (= d 0)
        (raise :divide-error)
        (progn
          (set-reg gr 1 (wrap 16 (rem n d)))
          (set-mem-psw-r0 (truncate n d))))))

(defst sdivlh (:w16 0 0 14 8)
  (:asm "sdivlh") (:doc "SDIVLH: R0 <- R1:R0 / R2, R1 <- R1:R0 % R2 (signed)")
  (let ((d (sext 16 (reg gr 2)))
        (n (sext 32 (logior (ash (reg gr 1) 16) (reg gr 0)))))
    (if (= d 0)
        (raise :divide-error)
        (if (and (= n -2147483648) (= d -1))
            (progn
              (set-reg gr 1 0)
              (set-mem-psw-r0 0))
            (progn
              (set-reg gr 1 (wrap 16 (rem n d)))
              (set-mem-psw-r0 (truncate n d)))))))

;;;; alu.lisp - Toshiba MeP arithmetic, logic, shift, extend, multiply, divide, and DSP instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mep)

;;; ---- Major 0: 16-bit move, negate, compare, subtract ----

(defmep mov 2 "0000 rn:4 rm:4 0000"
  (:asm "mov" rn rm)
  (:doc "Move GPR rm to rn (0x0000 = mov r0, r0 is nop)")
  (set-reg gpr rn (reg gpr rm)))

(defmep neg 2 "0000 rn:4 rm:4 0001"
  (:asm "neg" rn rm)
  (:doc "Negate: rn = -rm")
  (set-reg gpr rn (wrap 32 (- (reg gpr rm)))))

(defmep slt3_r 2 "0000 rn:4 rm:4 0010"
  (:asm "slt3" rn rm)
  (:doc "Set r0 = 1 if signed rn < rm else 0")
  (set-reg gpr 0 (if (< (sext 32 (reg gpr rn)) (sext 32 (reg gpr rm))) 1 0)))

(defmep sltu3_r 2 "0000 rn:4 rm:4 0011"
  (:asm "sltu3" rn rm)
  (:doc "Set r0 = 1 if unsigned rn < rm else 0")
  (set-reg gpr 0 (if (< (reg gpr rn) (reg gpr rm)) 1 0)))

(defmep sub 2 "0000 rn:4 rm:4 0100"
  (:asm "sub" rn rm)
  (:doc "Subtract: rn = rn - rm")
  (set-reg gpr rn (wrap 32 (- (reg gpr rn) (reg gpr rm)))))

;;; ---- Major 1: 16-bit bitwise, mul/div, ssarb, sign/zero extend ----

(defmep or 2 "0001 rn:4 rm:4 0000"
  (:asm "or" rn rm)
  (:doc "Bitwise OR: rn = rn | rm")
  (set-reg gpr rn (logior (reg gpr rn) (reg gpr rm))))

(defmep and 2 "0001 rn:4 rm:4 0001"
  (:asm "and" rn rm)
  (:doc "Bitwise AND: rn = rn & rm")
  (set-reg gpr rn (logand (reg gpr rn) (reg gpr rm))))

(defmep xor 2 "0001 rn:4 rm:4 0010"
  (:asm "xor" rn rm)
  (:doc "Bitwise XOR: rn = rn ^ rm")
  (set-reg gpr rn (logxor (reg gpr rn) (reg gpr rm))))

(defmep nor 2 "0001 rn:4 rm:4 0011"
  (:asm "nor" rn rm)
  (:doc "Bitwise NOR: rn = ~(rn | rm)")
  (set-reg gpr rn (wrap 32 (lognot (logior (reg gpr rn) (reg gpr rm))))))

(defmep mul 2 "0001 rn:4 rm:4 0100"
  (:asm "mul" rn rm)
  (:doc "Signed multiply 32x32 -> hi:lo")
  (let ((p (* (sext 32 (reg gpr rn)) (sext 32 (reg gpr rm)))))
    (setf (aref (mep-cr cpu) +cr-lo+) (wrap 32 p)
          (aref (mep-cr cpu) +cr-hi+) (wrap 32 (ash p -32)))))

(defmep mulu 2 "0001 rn:4 rm:4 0101"
  (:asm "mulu" rn rm)
  (:doc "Unsigned multiply 32x32 -> hi:lo")
  (let ((p (* (reg gpr rn) (reg gpr rm))))
    (setf (aref (mep-cr cpu) +cr-lo+) (wrap 32 p)
          (aref (mep-cr cpu) +cr-hi+) (wrap 32 (ash p -32)))))

(defmep mulr 2 "0001 rn:4 rm:4 0110"
  (:asm "mulr" rn rm)
  (:doc "Signed multiply 32x32 -> lo and rn (low 32 bits)")
  (let ((lo (wrap 32 (* (sext 32 (reg gpr rn)) (sext 32 (reg gpr rm))))))
    (setf (aref (mep-cr cpu) +cr-lo+) lo)
    (set-reg gpr rn lo)))

(defmep mulru 2 "0001 rn:4 rm:4 0111"
  (:asm "mulru" rn rm)
  (:doc "Unsigned multiply 32x32 -> lo and rn (low 32 bits)")
  (let ((lo (wrap 32 (* (reg gpr rn) (reg gpr rm)))))
    (setf (aref (mep-cr cpu) +cr-lo+) lo)
    (set-reg gpr rn lo)))

(defmep div 2 "0001 rn:4 rm:4 1000"
  (:asm "div" rn rm)
  (:doc "Signed divide rn / rm -> lo (quotient), hi (remainder)")
  (let ((a (sext 32 (reg gpr rn)))
        (b (sext 32 (reg gpr rm))))
    (unless (= b 0)
      (if (and (= a #x-80000000) (= b -1))
          (setf (aref (mep-cr cpu) +cr-lo+) #x80000000
                (aref (mep-cr cpu) +cr-hi+) 0)
          (setf (aref (mep-cr cpu) +cr-lo+) (wrap 32 (truncate a b))
                (aref (mep-cr cpu) +cr-hi+) (wrap 32 (rem a b)))))))

(defmep divu 2 "0001 rn:4 rm:4 1001"
  (:asm "divu" rn rm)
  (:doc "Unsigned divide rn / rm -> lo (quotient), hi (remainder)")
  (let ((a (reg gpr rn))
        (b (reg gpr rm)))
    (unless (= b 0)
      (setf (aref (mep-cr cpu) +cr-lo+) (wrap 32 (truncate a b))
            (aref (mep-cr cpu) +cr-hi+) (wrap 32 (rem a b))))))

(defmep ssarb 2 "0001 00 disp2:2 rm:4 1100"
  (:asm "ssarb" disp2 rm)
  (:doc "Set shift amount register for byte alignment: sar = ((rm + disp2) & 3) * 8")
  (setf (aref (mep-cr cpu) +cr-sar+)
        (ash (logand (+ (reg gpr rm) disp2) 3) 3)))

(defmep extb 2 "0001 rn:4 0000 1101"
  (:asm "extb" rn)
  (:doc "Sign-extend low 8 bits of rn to 32 bits")
  (set-reg gpr rn (wrap 32 (sext 8 (reg gpr rn)))))

(defmep exth 2 "0001 rn:4 0010 1101"
  (:asm "exth" rn)
  (:doc "Sign-extend low 16 bits of rn to 32 bits")
  (set-reg gpr rn (wrap 32 (sext 16 (reg gpr rn)))))

(defmep extub 2 "0001 rn:4 1000 1101"
  (:asm "extub" rn)
  (:doc "Zero-extend low 8 bits of rn to 32 bits")
  (set-reg gpr rn (logand (reg gpr rn) #xFF)))

(defmep extuh 2 "0001 rn:4 1010 1101"
  (:asm "extuh" rn)
  (:doc "Zero-extend low 16 bits of rn to 32 bits")
  (set-reg gpr rn (logand (reg gpr rn) #xFFFF)))

;;; ---- Major 2: 16-bit shift-add and register shifts ----

(defmep sl1ad3 2 "0010 rn:4 rm:4 0110"
  (:asm "sl1ad3" rn rm)
  (:doc "Shift left 1 and add: r0 = (rn << 1) + rm")
  (set-reg gpr 0 (wrap 32 (+ (wrap 32 (ash (reg gpr rn) 1)) (reg gpr rm)))))

(defmep sl2ad3 2 "0010 rn:4 rm:4 0111"
  (:asm "sl2ad3" rn rm)
  (:doc "Shift left 2 and add: r0 = (rn << 2) + rm")
  (set-reg gpr 0 (wrap 32 (+ (wrap 32 (ash (reg gpr rn) 2)) (reg gpr rm)))))

(defmep srl 2 "0010 rn:4 rm:4 1100"
  (:asm "srl" rn rm)
  (:doc "Shift right logical by rm[4:0]")
  (set-reg gpr rn (wrap 32 (ash (reg gpr rn) (- (logand (reg gpr rm) 31))))))

(defmep sra 2 "0010 rn:4 rm:4 1101"
  (:asm "sra" rn rm)
  (:doc "Shift right arithmetic by rm[4:0]")
  (set-reg gpr rn (wrap 32 (ash (sext 32 (reg gpr rn)) (- (logand (reg gpr rm) 31))))))

(defmep sll 2 "0010 rn:4 rm:4 1110"
  (:asm "sll" rn rm)
  (:doc "Shift left logical by rm[4:0]")
  (set-reg gpr rn (wrap 32 (ash (reg gpr rn) (logand (reg gpr rm) 31)))))

;;; ---- Major 4: 16-bit SP-relative add3 ----

(defmep add3_sp 2 "0100 rn:4 0 udisp5:5 00"
  (:asm "add3_sp" rn udisp5)
  (:doc "Add scaled unsigned immediate to SP: rn = sp + (udisp5 << 2)")
  (set-reg gpr rn (wrap 32 (+ (reg gpr 15) (ash udisp5 2)))))

;;; ---- Major 5: 16-bit move signed 8-bit immediate ----

(defmep mov_i8 2 "0101 rn:4 simm8:8"
  (:asm "mov_i8" rn simm8)
  (:doc "Move sign-extended 8-bit immediate to rn")
  (set-reg gpr rn (wrap 32 (sext 8 simm8))))

;;; ---- Major 6: 16-bit add imm6, compare/shift imm5 ----

(defmep add_i6 2 "0110 rn:4 simm6:6 00"
  (:asm "add_i6" rn simm6)
  (:doc "Add sign-extended 6-bit immediate: rn = rn + sext6(simm6)")
  (set-reg gpr rn (wrap 32 (+ (reg gpr rn) (sext 6 simm6)))))

(defmep slt3_i5 2 "0110 rn:4 imm5:5 001"
  (:asm "slt3_i5" rn imm5)
  (:doc "Set r0 = 1 if signed rn < imm5 else 0")
  (set-reg gpr 0 (if (< (sext 32 (reg gpr rn)) imm5) 1 0)))

(defmep srl_i5 2 "0110 rn:4 imm5:5 010"
  (:asm "srl_i5" rn imm5)
  (:doc "Shift right logical by 5-bit immediate")
  (set-reg gpr rn (wrap 32 (ash (reg gpr rn) (- imm5)))))

(defmep sra_i5 2 "0110 rn:4 imm5:5 011"
  (:asm "sra_i5" rn imm5)
  (:doc "Shift right arithmetic by 5-bit immediate")
  (set-reg gpr rn (wrap 32 (ash (sext 32 (reg gpr rn)) (- imm5)))))

(defmep sltu3_i5 2 "0110 rn:4 imm5:5 101"
  (:asm "sltu3_i5" rn imm5)
  (:doc "Set r0 = 1 if unsigned rn < imm5 else 0")
  (set-reg gpr 0 (if (< (reg gpr rn) imm5) 1 0)))

(defmep sll_i5 2 "0110 rn:4 imm5:5 110"
  (:asm "sll_i5" rn imm5)
  (:doc "Shift left logical by 5-bit immediate")
  (set-reg gpr rn (wrap 32 (ash (reg gpr rn) imm5))))

(defmep sll3_i5 2 "0110 rn:4 imm5:5 111"
  (:asm "sll3_i5" rn imm5)
  (:doc "Shift left logical into r0: r0 = rn << imm5")
  (set-reg gpr 0 (wrap 32 (ash (reg gpr rn) imm5))))

;;; ---- Major 9: 16-bit 3-register add3 ----

(defmep add3 2 "1001 rn:4 rm:4 rl:4"
  (:asm "add3" rl rn rm)
  (:doc "3-operand add: rl = rn + rm")
  (set-reg gpr rl (wrap 32 (+ (reg gpr rn) (reg gpr rm)))))

;;; ---- Major C: 32-bit 3-operand ALU & 16-bit immediate moves ----

(defmep add3_i16 4 "1100 rn:4 rm:4 0000 simm16:16"
  (:asm "add3_i16" rn rm simm16)
  (:doc "3-operand add signed 16-bit immediate: rn = rm + sext16(simm16)")
  (set-reg gpr rn (wrap 32 (+ (reg gpr rm) (sext 16 simm16)))))

(defmep mov_i16 4 "1100 rn:4 0000 0001 simm16:16"
  (:asm "mov_i16" rn simm16)
  (:doc "Move sign-extended 16-bit immediate to rn")
  (set-reg gpr rn (wrap 32 (sext 16 simm16))))

(defmep movu_i16 4 "1100 rn:4 0001 0001 uimm16:16"
  (:asm "movu_i16" rn uimm16)
  (:doc "Move zero-extended 16-bit immediate to rn")
  (set-reg gpr rn (wrap 32 uimm16)))

(defmep movh 4 "1100 rn:4 0010 0001 uimm16:16"
  (:asm "movh" rn uimm16)
  (:doc "Move 16-bit immediate to upper half of rn: rn = uimm16 << 16")
  (set-reg gpr rn (wrap 32 (ash uimm16 16))))

(defmep slt3_i16 4 "1100 rn:4 rm:4 0010 simm16:16"
  (:asm "slt3_i16" rn rm simm16)
  (:doc "Set rn = 1 if signed rm < sext16(simm16) else 0")
  (set-reg gpr rn (if (< (sext 32 (reg gpr rm)) (sext 16 simm16)) 1 0)))

(defmep sltu3_i16 4 "1100 rn:4 rm:4 0011 uimm16:16"
  (:asm "sltu3_i16" rn rm uimm16)
  (:doc "Set rn = 1 if unsigned rm < uimm16 else 0")
  (set-reg gpr rn (if (< (reg gpr rm) uimm16) 1 0)))

(defmep or3 4 "1100 rn:4 rm:4 0100 uimm16:16"
  (:asm "or3" rn rm uimm16)
  (:doc "3-operand OR with 16-bit unsigned immediate: rn = rm | uimm16")
  (set-reg gpr rn (logior (reg gpr rm) uimm16)))

(defmep and3 4 "1100 rn:4 rm:4 0101 uimm16:16"
  (:asm "and3" rn rm uimm16)
  (:doc "3-operand AND with 16-bit unsigned immediate: rn = rm & uimm16")
  (set-reg gpr rn (logand (reg gpr rm) uimm16)))

(defmep xor3 4 "1100 rn:4 rm:4 0110 uimm16:16"
  (:asm "xor3" rn rm uimm16)
  (:doc "3-operand XOR with 16-bit unsigned immediate: rn = rm ^ uimm16")
  (set-reg gpr rn (logxor (reg gpr rm) uimm16)))

;;; ---- Major D: 32-bit 24-bit unsigned move (r0..r7) ----

(defmep movu_i24 4 "1101 0 rn3:3 imm8lo:8 imm16hi:16"
  (:asm "movu_i24" rn3 imm8lo imm16hi)
  (:doc "Move 24-bit unsigned immediate to r0..r7: rn3 = imm8lo | (imm16hi << 8)")
  (set-reg gpr rn3 (logior imm8lo (ash imm16hi 8))))

;;; ---- Major F (lo4 = 1): 32-bit abs, saturating, min/max, ave, madd, clip ----

(defmep abs 4 "1111 rn:4 rm:4 0001 0000000000000011"
  (:asm "abs" rn rm)
  (:doc "Absolute difference: rn = |sext32(rn) - sext32(rm)|")
  (let ((d (- (sext 32 (reg gpr rn)) (sext 32 (reg gpr rm)))))
    (set-reg gpr rn (wrap 32 (if (< d 0) (- d) d)))))

(defmep sadd 4 "1111 rn:4 rm:4 0001 0000000000000000"
  (:asm "sadd" rn rm)
  (:doc "Signed saturating add (UNVERIFIED encoding)")
  (let ((s (+ (sext 32 (reg gpr rn)) (sext 32 (reg gpr rm)))))
    (set-reg gpr rn (wrap 32 (cond ((> s #x7FFFFFFF) #x7FFFFFFF)
                                   ((< s #x-80000000) #x-80000000)
                                   (t s))))))

(defmep ssub 4 "1111 rn:4 rm:4 0001 0000000000000001"
  (:asm "ssub" rn rm)
  (:doc "Signed saturating subtract (UNVERIFIED encoding)")
  (let ((s (- (sext 32 (reg gpr rn)) (sext 32 (reg gpr rm)))))
    (set-reg gpr rn (wrap 32 (cond ((> s #x7FFFFFFF) #x7FFFFFFF)
                                   ((< s #x-80000000) #x-80000000)
                                   (t s))))))

(defmep ave 4 "1111 rn:4 rm:4 0001 0000000000000010"
  (:asm "ave" rn rm)
  (:doc "Signed average: rn = (sext32(rn) + sext32(rm) + 1) >> 1 (UNVERIFIED encoding)")
  (set-reg gpr rn (wrap 32 (ash (+ (sext 32 (reg gpr rn)) (sext 32 (reg gpr rm)) 1) -1))))

(defmep min 4 "1111 rn:4 rm:4 0001 0000000000000100"
  (:asm "min" rn rm)
  (:doc "Signed minimum: rn = min(rn, rm) (UNVERIFIED encoding)")
  (set-reg gpr rn (if (< (sext 32 (reg gpr rn)) (sext 32 (reg gpr rm)))
                      (reg gpr rn) (reg gpr rm))))

(defmep max 4 "1111 rn:4 rm:4 0001 0000000000000101"
  (:asm "max" rn rm)
  (:doc "Signed maximum: rn = max(rn, rm) (UNVERIFIED encoding)")
  (set-reg gpr rn (if (> (sext 32 (reg gpr rn)) (sext 32 (reg gpr rm)))
                      (reg gpr rn) (reg gpr rm))))

(defmep minu 4 "1111 rn:4 rm:4 0001 0000000000000110"
  (:asm "minu" rn rm)
  (:doc "Unsigned minimum: rn = minu(rn, rm) (UNVERIFIED encoding)")
  (set-reg gpr rn (if (< (reg gpr rn) (reg gpr rm)) (reg gpr rn) (reg gpr rm))))

(defmep maxu 4 "1111 rn:4 rm:4 0001 0000000000000111"
  (:asm "maxu" rn rm)
  (:doc "Unsigned maximum: rn = maxu(rn, rm) (UNVERIFIED encoding)")
  (set-reg gpr rn (if (> (reg gpr rn) (reg gpr rm)) (reg gpr rn) (reg gpr rm))))

(defmep saddu 4 "1111 rn:4 rm:4 0001 0000000000001000"
  (:asm "saddu" rn rm)
  (:doc "Unsigned saturating add (UNVERIFIED encoding)")
  (let ((s (+ (reg gpr rn) (reg gpr rm))))
    (set-reg gpr rn (if (> s #xFFFFFFFF) #xFFFFFFFF s))))

(defmep ssubu 4 "1111 rn:4 rm:4 0001 0000000000001001"
  (:asm "ssubu" rn rm)
  (:doc "Unsigned saturating subtract (UNVERIFIED encoding)")
  (let ((a (reg gpr rn)) (b (reg gpr rm)))
    (set-reg gpr rn (if (< a b) 0 (- a b)))))

(defmep madd 4 "1111 rn:4 rm:4 0001 0000000000010000"
  (:asm "madd" rn rm)
  (:doc "Signed multiply-accumulate into hi:lo (UNVERIFIED encoding)")
  (let* ((acc (logior (ash (sext 32 (aref (mep-cr cpu) +cr-hi+)) 32)
                      (aref (mep-cr cpu) +cr-lo+)))
         (res (+ acc (* (sext 32 (reg gpr rn)) (sext 32 (reg gpr rm))))))
    (setf (aref (mep-cr cpu) +cr-lo+) (wrap 32 res)
          (aref (mep-cr cpu) +cr-hi+) (wrap 32 (ash res -32)))))

(defmep maddu 4 "1111 rn:4 rm:4 0001 0000000000010001"
  (:asm "maddu" rn rm)
  (:doc "Unsigned multiply-accumulate into hi:lo (UNVERIFIED encoding)")
  (let* ((acc (logior (ash (aref (mep-cr cpu) +cr-hi+) 32)
                      (aref (mep-cr cpu) +cr-lo+)))
         (res (+ acc (* (reg gpr rn) (reg gpr rm)))))
    (setf (aref (mep-cr cpu) +cr-lo+) (wrap 32 res)
          (aref (mep-cr cpu) +cr-hi+) (wrap 32 (ash res -32)))))

(defmep maddr 4 "1111 rn:4 rm:4 0001 0000000000010010"
  (:asm "maddr" rn rm)
  (:doc "Signed multiply-accumulate into hi:lo and rn (UNVERIFIED encoding)")
  (let* ((acc (logior (ash (sext 32 (aref (mep-cr cpu) +cr-hi+)) 32)
                      (aref (mep-cr cpu) +cr-lo+)))
         (res (+ acc (* (sext 32 (reg gpr rn)) (sext 32 (reg gpr rm)))))
         (lo (wrap 32 res)))
    (setf (aref (mep-cr cpu) +cr-lo+) lo
          (aref (mep-cr cpu) +cr-hi+) (wrap 32 (ash res -32)))
    (set-reg gpr rn lo)))

(defmep maddru 4 "1111 rn:4 rm:4 0001 0000000000010011"
  (:asm "maddru" rn rm)
  (:doc "Unsigned multiply-accumulate into hi:lo and rn (UNVERIFIED encoding)")
  (let* ((acc (logior (ash (aref (mep-cr cpu) +cr-hi+) 32)
                      (aref (mep-cr cpu) +cr-lo+)))
         (res (+ acc (* (reg gpr rn) (reg gpr rm))))
         (lo (wrap 32 res)))
    (setf (aref (mep-cr cpu) +cr-lo+) lo
          (aref (mep-cr cpu) +cr-hi+) (wrap 32 (ash res -32)))
    (set-reg gpr rn lo)))

(defmep clip 4 "1111 rn:4 0000 0001 00010000000 imm5:5"
  (:asm "clip" rn imm5)
  (:doc "Signed clip rn to [-2^(imm5-1), 2^(imm5-1)-1] (UNVERIFIED encoding)")
  (let* ((v (sext 32 (reg gpr rn)))
         (hi (if (= imm5 0) 0 (- (ash 1 (- imm5 1)) 1)))
         (lo (if (= imm5 0) 0 (- (ash 1 (- imm5 1))))))
    (set-reg gpr rn (wrap 32 (cond ((> v hi) hi) ((< v lo) lo) (t v))))))

(defmep clipu 4 "1111 rn:4 0000 0001 00010000001 imm5:5"
  (:asm "clipu" rn imm5)
  (:doc "Unsigned clip signed rn to [0, 2^imm5 - 1] (UNVERIFIED encoding)")
  (let* ((v (sext 32 (reg gpr rn)))
         (hi (- (ash 1 imm5) 1)))
    (set-reg gpr rn (wrap 32 (cond ((< v 0) 0) ((> v hi) hi) (t v))))))

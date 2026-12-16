;;;; src/isa/fr/alu.lisp - Fujitsu FR / FR60 ALU, logical, bit RMW, multiply/step-divide,
;;;;                      shift, immediate, move, and flag instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.fr)

(defun fr-set-nzv-flags (cpu n-p z-p v-p)
  (declare (type fr cpu))
  (setf (fr-ps cpu)
        (logior (logand (fr-ps cpu) (lognot #xE))
                (if n-p 8 0)
                (if z-p 4 0)
                (if v-p 2 0)))
  0)

(defun fr-set-nzc-flags (cpu r c-p)
  (declare (type fr cpu) (type (unsigned-byte 32) r))
  (let ((u (wrap 32 r)))
    (setf (fr-ps cpu)
          (logior (logand (fr-ps cpu) (lognot #xD))
                  (if (logbitp 31 u) 8 0)
                  (if (= u 0) 4 0)
                  (if c-p 1 0))))
  0)

;;; ---- Add / Subtract / Compare ----

(definsn fr add "10100110 rj:4 ri:4"
  (:asm "add" rj ri)
  (:doc "Add Rj to Ri updating N,Z,V,C.")
  (set-reg gpr ri (fr-set-nzvc-add cpu (reg gpr ri) (reg gpr rj) 0)))

(definsn fr addi4 "10100100 i4:4 ri:4"
  (:asm "add" (imm i4) ri)
  (:doc "Add zero-extended 4-bit immediate to Ri updating N,Z,V,C.")
  (set-reg gpr ri (fr-set-nzvc-add cpu (reg gpr ri) i4 0)))

(definsn fr add2 "10100101 i4:4 ri:4"
  (:asm "add2" (imm i4) ri)
  (:doc "Add minus-extended 4-bit immediate (-16..-1) to Ri updating N,Z,V,C.")
  (set-reg gpr ri (fr-set-nzvc-add cpu (reg gpr ri) (logior #xFFFFFFF0 i4) 0)))

(definsn fr addc "10100111 rj:4 ri:4"
  (:asm "addc" rj ri)
  (:doc "Add Rj + C to Ri updating N,Z,V,C.")
  (set-reg gpr ri (fr-set-nzvc-add cpu (reg gpr ri) (reg gpr rj) (logand (fr-ps cpu) 1))))

(definsn fr addn "10100010 rj:4 ri:4"
  (:asm "addn" rj ri)
  (:doc "Add Rj to Ri without changing flags.")
  (set-reg gpr ri (wrap 32 (+ (reg gpr ri) (reg gpr rj)))))

(definsn fr addni4 "10100000 i4:4 ri:4"
  (:asm "addn" (imm i4) ri)
  (:doc "Add zero-extended 4-bit immediate to Ri without changing flags.")
  (set-reg gpr ri (wrap 32 (+ (reg gpr ri) i4))))

(definsn fr addn2 "10100001 i4:4 ri:4"
  (:asm "addn2" (imm i4) ri)
  (:doc "Add minus-extended 4-bit immediate (-16..-1) to Ri without changing flags.")
  (set-reg gpr ri (wrap 32 (+ (reg gpr ri) (logior #xFFFFFFF0 i4)))))

(definsn fr sub "10101100 rj:4 ri:4"
  (:asm "sub" rj ri)
  (:doc "Subtract Rj from Ri updating N,Z,V,C.")
  (set-reg gpr ri (fr-set-nzvc-sub cpu (reg gpr ri) (reg gpr rj) 0)))

(definsn fr subc "10101101 rj:4 ri:4"
  (:asm "subc" rj ri)
  (:doc "Subtract Rj and C from Ri updating N,Z,V,C.")
  (set-reg gpr ri (fr-set-nzvc-sub cpu (reg gpr ri) (reg gpr rj) (logand (fr-ps cpu) 1))))

(definsn fr subn "10101110 rj:4 ri:4"
  (:asm "subn" rj ri)
  (:doc "Subtract Rj from Ri without changing flags.")
  (set-reg gpr ri (wrap 32 (- (reg gpr ri) (reg gpr rj)))))

(definsn fr cmp "10101010 rj:4 ri:4"
  (:asm "cmp" rj ri)
  (:doc "Compare Ri - Rj updating N,Z,V,C.")
  (fr-set-nzvc-sub cpu (reg gpr ri) (reg gpr rj) 0))

(definsn fr cmpi4 "10101000 i4:4 ri:4"
  (:asm "cmp" (imm i4) ri)
  (:doc "Compare Ri - extu(i4) updating N,Z,V,C.")
  (fr-set-nzvc-sub cpu (reg gpr ri) i4 0))

(definsn fr cmp2 "10101001 i4:4 ri:4"
  (:asm "cmp2" (imm i4) ri)
  (:doc "Compare Ri - extn(i4) updating N,Z,V,C.")
  (fr-set-nzvc-sub cpu (reg gpr ri) (logior #xFFFFFFF0 i4) 0))

;;; ---- Logical & Memory RMW ----

(definsn fr andr "10000010 rj:4 ri:4"
  (:asm "and" rj ri)
  (:doc "Ri <- Ri & Rj updating N,Z.")
  (let ((r (wrap 32 (logand (reg gpr ri) (reg gpr rj)))))
    (set-reg gpr ri r)
    (fr-set-nz cpu r)))

(definsn fr andm "10000100 rj:4 ri:4"
  (:asm "and" rj ri)
  (:doc "Word RMW (Ri) <- (Ri) & Rj updating N,Z.")
  (let* ((ea (logand (reg gpr ri) #xFFFFFFFC))
         (r (wrap 32 (logand (mem 32 ea) (reg gpr rj)))))
    (set-mem 32 ea r)
    (fr-set-nz cpu r)))

(definsn fr andh "10000101 rj:4 ri:4"
  (:asm "andh" rj ri)
  (:doc "Halfword RMW (Ri) <- (Ri) & Rj[15:0] updating N,Z.")
  (let* ((ea (logand (reg gpr ri) #xFFFFFFFE))
         (r (logand (mem 16 ea) (logand (reg gpr rj) #xFFFF))))
    (set-mem 16 ea r)
    (fr-set-nz cpu (wrap 32 (sext 16 r)))))

(definsn fr andb "10000110 rj:4 ri:4"
  (:asm "andb" rj ri)
  (:doc "Byte RMW (Ri) <- (Ri) & Rj[7:0] updating N,Z.")
  (let* ((ea (reg gpr ri))
         (r (logand (mem 8 ea) (logand (reg gpr rj) #xFF))))
    (set-mem 8 ea r)
    (fr-set-nz cpu (wrap 32 (sext 8 r)))))

(definsn fr orr "10010010 rj:4 ri:4"
  (:asm "or" rj ri)
  (:doc "Ri <- Ri | Rj updating N,Z.")
  (let ((r (wrap 32 (logior (reg gpr ri) (reg gpr rj)))))
    (set-reg gpr ri r)
    (fr-set-nz cpu r)))

(definsn fr orm "10010100 rj:4 ri:4"
  (:asm "or" rj ri)
  (:doc "Word RMW (Ri) <- (Ri) | Rj updating N,Z.")
  (let* ((ea (logand (reg gpr ri) #xFFFFFFFC))
         (r (wrap 32 (logior (mem 32 ea) (reg gpr rj)))))
    (set-mem 32 ea r)
    (fr-set-nz cpu r)))

(definsn fr orh "10010101 rj:4 ri:4"
  (:asm "orh" rj ri)
  (:doc "Halfword RMW (Ri) <- (Ri) | Rj[15:0] updating N,Z.")
  (let* ((ea (logand (reg gpr ri) #xFFFFFFFE))
         (r (logior (mem 16 ea) (logand (reg gpr rj) #xFFFF))))
    (set-mem 16 ea r)
    (fr-set-nz cpu (wrap 32 (sext 16 r)))))

(definsn fr orb "10010110 rj:4 ri:4"
  (:asm "orb" rj ri)
  (:doc "Byte RMW (Ri) <- (Ri) | Rj[7:0] updating N,Z.")
  (let* ((ea (reg gpr ri))
         (r (logior (mem 8 ea) (logand (reg gpr rj) #xFF))))
    (set-mem 8 ea r)
    (fr-set-nz cpu (wrap 32 (sext 8 r)))))

(definsn fr eorr "10011010 rj:4 ri:4"
  (:asm "eor" rj ri)
  (:doc "Ri <- Ri ^ Rj updating N,Z.")
  (let ((r (wrap 32 (logxor (reg gpr ri) (reg gpr rj)))))
    (set-reg gpr ri r)
    (fr-set-nz cpu r)))

(definsn fr eorm "10011100 rj:4 ri:4"
  (:asm "eor" rj ri)
  (:doc "Word RMW (Ri) <- (Ri) ^ Rj updating N,Z.")
  (let* ((ea (logand (reg gpr ri) #xFFFFFFFC))
         (r (wrap 32 (logxor (mem 32 ea) (reg gpr rj)))))
    (set-mem 32 ea r)
    (fr-set-nz cpu r)))

(definsn fr eorh "10011101 rj:4 ri:4"
  (:asm "eorh" rj ri)
  (:doc "Halfword RMW (Ri) <- (Ri) ^ Rj[15:0] updating N,Z.")
  (let* ((ea (logand (reg gpr ri) #xFFFFFFFE))
         (r (logxor (mem 16 ea) (logand (reg gpr rj) #xFFFF))))
    (set-mem 16 ea r)
    (fr-set-nz cpu (wrap 32 (sext 16 r)))))

(definsn fr eorb "10011110 rj:4 ri:4"
  (:asm "eorb" rj ri)
  (:doc "Byte RMW (Ri) <- (Ri) ^ Rj[7:0] updating N,Z.")
  (let* ((ea (reg gpr ri))
         (r (logxor (mem 8 ea) (logand (reg gpr rj) #xFF))))
    (set-mem 8 ea r)
    (fr-set-nz cpu (wrap 32 (sext 8 r)))))

;;; ---- Bit Operations on Byte at @Ri ----

(definsn fr bandl "10000000 u4:4 ri:4"
  (:asm "bandl" (imm u4) ri)
  (:doc "(Ri) <- (Ri) & (#xF0 | u4)")
  (let ((ea (reg gpr ri)))
    (set-mem 8 ea (logand (mem 8 ea) (logior #xF0 u4)))))

(definsn fr bandh "10000001 u4:4 ri:4"
  (:asm "bandh" (imm u4) ri)
  (:doc "(Ri) <- (Ri) & ((u4 << 4) | #x0F)")
  (let ((ea (reg gpr ri)))
    (set-mem 8 ea (logand (mem 8 ea) (logior (ash u4 4) #x0F)))))

(definsn fr borl "10010000 u4:4 ri:4"
  (:asm "borl" (imm u4) ri)
  (:doc "(Ri) <- (Ri) | u4")
  (let ((ea (reg gpr ri)))
    (set-mem 8 ea (logior (mem 8 ea) u4))))

(definsn fr borh "10010001 u4:4 ri:4"
  (:asm "borh" (imm u4) ri)
  (:doc "(Ri) <- (Ri) | (u4 << 4)")
  (let ((ea (reg gpr ri)))
    (set-mem 8 ea (logior (mem 8 ea) (ash u4 4)))))

(definsn fr beorl "10011000 u4:4 ri:4"
  (:asm "beorl" (imm u4) ri)
  (:doc "(Ri) <- (Ri) ^ u4")
  (let ((ea (reg gpr ri)))
    (set-mem 8 ea (logxor (mem 8 ea) u4))))

(definsn fr beorh "10011001 u4:4 ri:4"
  (:asm "beorh" (imm u4) ri)
  (:doc "(Ri) <- (Ri) ^ (u4 << 4)")
  (let ((ea (reg gpr ri)))
    (set-mem 8 ea (logxor (mem 8 ea) (ash u4 4)))))

(definsn fr btstl "10001000 u4:4 ri:4"
  (:asm "btstl" (imm u4) ri)
  (:doc "Test low nibble (Ri) & u4 updating N=0, Z.")
  (let ((v (logand (mem 8 (reg gpr ri)) u4)))
    (fr-set-nz cpu (if (= v 0) 0 1))))

(definsn fr btsth "10001001 u4:4 ri:4"
  (:asm "btsth" (imm u4) ri)
  (:doc "Test high nibble (Ri) & (u4 << 4) updating N, Z.")
  (let ((v (logand (mem 8 (reg gpr ri)) (ash u4 4))))
    (fr-set-nz cpu (if (logbitp 7 v) #x80000000 (if (= v 0) 0 1)))))

;;; ---- Multiply & Step-Divide ----

(definsn fr mul "10101111 rj:4 ri:4"
  (:asm "mul" rj ri)
  (:doc "Signed 32x32->64 multiply into MDH:MDL updating N,Z,V.")
  (let* ((a (sext 32 (reg gpr ri)))
         (b (sext 32 (reg gpr rj)))
         (prod (* a b))
         (lo (wrap 32 prod))
         (hi (wrap 32 (ash prod -32)))
         (ov (/= hi (if (logbitp 31 lo) #xFFFFFFFF 0))))
    (setf (fr-mdl cpu) lo
          (fr-mdh cpu) hi)
    (fr-set-nzv-flags cpu (< prod 0) (= prod 0) ov)))

(definsn fr mulu "10101011 rj:4 ri:4"
  (:asm "mulu" rj ri)
  (:doc "Unsigned 32x32->64 multiply into MDH:MDL updating N,Z,V.")
  (let* ((a (reg gpr ri))
         (b (reg gpr rj))
         (prod (* a b))
         (lo (wrap 32 prod))
         (hi (wrap 32 (ash prod -32))))
    (setf (fr-mdl cpu) lo
          (fr-mdh cpu) hi)
    (fr-set-nzv-flags cpu (logbitp 31 hi) (= prod 0) (/= hi 0))))

(definsn fr mulh "10111111 rj:4 ri:4"
  (:asm "mulh" rj ri)
  (:doc "Signed 16x16->32 multiply (low halves) into MDL updating N,Z.")
  (let* ((a (sext 16 (logand (reg gpr ri) #xFFFF)))
         (b (sext 16 (logand (reg gpr rj) #xFFFF)))
         (r (wrap 32 (* a b))))
    (setf (fr-mdl cpu) r)
    (fr-set-nz cpu r)))

(definsn fr muluh "10111011 rj:4 ri:4"
  (:asm "muluh" rj ri)
  (:doc "Unsigned 16x16->32 multiply (low halves) into MDL updating N,Z.")
  (let* ((a (logand (reg gpr ri) #xFFFF))
         (b (logand (reg gpr rj) #xFFFF))
         (r (wrap 32 (* a b))))
    (setf (fr-mdl cpu) r)
    (fr-set-nz cpu r)))

(definsn fr div0u "10010111 0101 ri:4"
  (:asm "div0u" ri)
  (:doc "Initialize MDH=0, D0=0, D1=0 for unsigned 32/32 step division.")
  (setf (fr-mdh cpu) (logand (reg gpr ri) 0)
        (fr-ps cpu) (logand (fr-ps cpu) (lognot #x0603))))

(definsn fr div0s "10010111 0100 ri:4"
  (:asm "div0s" ri)
  (:doc "Initialize D0/D1 and sign-extend MDL into MDH for signed step division.")
  (let* ((mdl-neg (logbitp 31 (fr-mdl cpu)))
         (ri-neg (logbitp 31 (reg gpr ri)))
         (d0 (if mdl-neg 1 0))
         (d1 (if (eq mdl-neg ri-neg) 0 1)))
    (setf (fr-mdh cpu) (if mdl-neg #xFFFFFFFF 0)
          (fr-ps cpu) (logior (logand (fr-ps cpu) (lognot #x0600))
                              (ash d0 9)
                              (ash d1 10)))))

(definsn fr div1 "10010111 0110 ri:4"
  (:asm "div1" ri)
  (:doc "One bit-step of MDH:MDL / Ri division (sets V, C).")
  (let* ((mdl (fr-mdl cpu))
         (mdh (fr-mdh cpu))
         (div (reg gpr ri))
         (hi (logior (ash (the (unsigned-byte 64) mdh) 1) (ldb (byte 1 31) mdl)))
         (lo-shift (logand (ash mdl 1) #xFFFFFFFE))
         (d1 (logbitp 10 (fr-ps cpu))))
    (declare (type (unsigned-byte 64) hi))
    (if d1
        (let ((sum (+ hi div)))
          (setf (fr-mdh cpu) (wrap 32 sum)
                (fr-mdl cpu) (logior lo-shift 1)
                (fr-ps cpu) (logand (fr-ps cpu) (lognot 3))))
        (if (>= hi div)
            (setf (fr-mdh cpu) (wrap 32 (- hi div))
                  (fr-mdl cpu) (logior lo-shift 1)
                  (fr-ps cpu) (logand (fr-ps cpu) (lognot 3)))
            (setf (fr-mdh cpu) (wrap 32 hi)
                  (fr-mdl cpu) lo-shift
                  (fr-ps cpu) (logior (logand (fr-ps cpu) (lognot 3)) 1))))))

(definsn fr div2 "10010111 0111 ri:4"
  (:asm "div2" ri)
  (:doc "Signed step-division remainder zero check/correction.")
  (let ((mdh (fr-mdh cpu))
        (div (reg gpr ri)))
    (if (= mdh div)
        (setf (fr-mdh cpu) 0
              (fr-ps cpu) (logand (fr-ps cpu) (lognot 3)))
        (setf (fr-ps cpu) (logand (fr-ps cpu) (lognot 3))))))

(definsn fr div3 "10011111 0110 0000"
  (:asm "div3")
  (:doc "Signed step-division quotient adjustment.")
  (when (logbitp 10 (fr-ps cpu))
    (setf (fr-mdl cpu) (wrap 32 (+ (fr-mdl cpu) 1)))))

(definsn fr div4s "10011111 0111 0000"
  (:asm "div4s")
  (:doc "Signed step-division final sign adjustment.")
  (when (logbitp 10 (fr-ps cpu))
    (setf (fr-mdl cpu) (wrap 32 (- (fr-mdl cpu))))))

;;; ---- Shifts ----

(definsn fr lsl "10110110 rj:4 ri:4"
  (:asm "lsl" rj ri)
  (:doc "Logical shift left Ri by Rj[4:0] updating N,Z,C.")
  (let* ((x (reg gpr ri))
         (sh (logand (reg gpr rj) #x1F))
         (r (wrap 32 (ash x sh)))
         (c-p (and (> sh 0) (logbitp (- 32 sh) x))))
    (set-reg gpr ri r)
    (fr-set-nzc-flags cpu r c-p)))

(definsn fr lsli "10110100 u4:4 ri:4"
  (:asm "lsl" (imm u4) ri)
  (:doc "Logical shift left Ri by u4 updating N,Z,C.")
  (let* ((x (reg gpr ri))
         (r (wrap 32 (ash x u4)))
         (c-p (and (> u4 0) (logbitp (- 32 u4) x))))
    (set-reg gpr ri r)
    (fr-set-nzc-flags cpu r c-p)))

(definsn fr lsl2 "10110101 u4:4 ri:4"
  (:asm "lsl2" (imm u4) ri)
  (:doc "Logical shift left Ri by u4 + 16 updating N,Z,C.")
  (let* ((x (reg gpr ri))
         (sh (+ u4 16))
         (r (wrap 32 (ash x sh)))
         (c-p (logbitp (- 32 sh) x)))
    (set-reg gpr ri r)
    (fr-set-nzc-flags cpu r c-p)))

(definsn fr lsr "10110010 rj:4 ri:4"
  (:asm "lsr" rj ri)
  (:doc "Logical shift right Ri by Rj[4:0] updating N,Z,C.")
  (let* ((x (reg gpr ri))
         (sh (logand (reg gpr rj) #x1F))
         (r (wrap 32 (ash x (- sh))))
         (c-p (and (> sh 0) (logbitp (- sh 1) x))))
    (set-reg gpr ri r)
    (fr-set-nzc-flags cpu r c-p)))

(definsn fr lsri "10110000 u4:4 ri:4"
  (:asm "lsr" (imm u4) ri)
  (:doc "Logical shift right Ri by u4 updating N,Z,C.")
  (let* ((x (reg gpr ri))
         (r (wrap 32 (ash x (- u4))))
         (c-p (and (> u4 0) (logbitp (- u4 1) x))))
    (set-reg gpr ri r)
    (fr-set-nzc-flags cpu r c-p)))

(definsn fr lsr2 "10110001 u4:4 ri:4"
  (:asm "lsr2" (imm u4) ri)
  (:doc "Logical shift right Ri by u4 + 16 updating N,Z,C.")
  (let* ((x (reg gpr ri))
         (sh (+ u4 16))
         (r (wrap 32 (ash x (- sh))))
         (c-p (logbitp (- sh 1) x)))
    (set-reg gpr ri r)
    (fr-set-nzc-flags cpu r c-p)))

(definsn fr asr "10111010 rj:4 ri:4"
  (:asm "asr" rj ri)
  (:doc "Arithmetic shift right Ri by Rj[4:0] updating N,Z,C.")
  (let* ((x (reg gpr ri))
         (sh (logand (reg gpr rj) #x1F))
         (r (wrap 32 (ash (sext 32 x) (- sh))))
         (c-p (and (> sh 0) (logbitp (- sh 1) x))))
    (set-reg gpr ri r)
    (fr-set-nzc-flags cpu r c-p)))

(definsn fr asri "10111000 u4:4 ri:4"
  (:asm "asr" (imm u4) ri)
  (:doc "Arithmetic shift right Ri by u4 updating N,Z,C.")
  (let* ((x (reg gpr ri))
         (r (wrap 32 (ash (sext 32 x) (- u4))))
         (c-p (and (> u4 0) (logbitp (- u4 1) x))))
    (set-reg gpr ri r)
    (fr-set-nzc-flags cpu r c-p)))

(definsn fr asr2 "10111001 u4:4 ri:4"
  (:asm "asr2" (imm u4) ri)
  (:doc "Arithmetic shift right Ri by u4 + 16 updating N,Z,C.")
  (let* ((x (reg gpr ri))
         (sh (+ u4 16))
         (r (wrap 32 (ash (sext 32 x) (- sh))))
         (c-p (logbitp (- sh 1) x)))
    (set-reg gpr ri r)
    (fr-set-nzc-flags cpu r c-p)))

;;; ---- Immediate Loads, Register Transfers, Control & Extensions ----

(definsn fr ldi8 "1100 ri:4 i8:8"
  (:asm "ldi:8" (imm i8) ri)
  (:doc "Ri <- extu(i8).")
  (set-reg gpr ri i8))

(definsn fr ldi20 "10011011 i4:4 ri:4"
  (:asm "ldi:20" ri)
  (:doc "Ri <- extu((i4 << 16) | next_u16).")
  (set-reg gpr ri (logior (ash i4 16) (fr-next-u16 cpu))))

(definsn fr ldi32 "10011111 1000 ri:4"
  (:asm "ldi:32" ri)
  (:doc "Ri <- next_u32.")
  (set-reg gpr ri (fr-next-u32 cpu)))

(definsn fr mov_rr "10001011 rj:4 ri:4"
  (:asm "mov" rj ri)
  (:doc "Ri <- Rj.")
  (set-reg gpr ri (reg gpr rj)))

(definsn fr mov_rs_ri "10110111 rs:4 ri:4"
  (:asm "mov" rs ri)
  (:doc "Ri <- Rs.")
  (set-reg gpr ri (fr-get-rs cpu rs)))

(definsn fr mov_ri_rs "10110011 rs:4 ri:4"
  (:asm "mov" ri rs)
  (:doc "Rs <- Ri.")
  (fr-set-rs cpu rs (reg gpr ri)))

(definsn fr mov_ps_ri "00010111 0001 ri:4"
  (:asm "mov ps," ri)
  (:doc "Ri <- PS.")
  (set-reg gpr ri (fr-ps cpu)))

(definsn fr mov_ri_ps "00000111 0001 ri:4"
  (:asm "mov" ri ",ps")
  (:doc "PS <- Ri (swapping R15 if S changes).")
  (fr-set-ps cpu (reg gpr ri)))

(definsn fr andccr "10000011 u8:8"
  (:asm "andccr" (imm u8))
  (:doc "CCR <- CCR & u8.")
  (fr-set-ccr cpu (logand (fr-ps-ccr cpu) u8)))

(definsn fr orccr "10010011 u8:8"
  (:asm "orccr" (imm u8))
  (:doc "CCR <- CCR | u8.")
  (fr-set-ccr cpu (logior (fr-ps-ccr cpu) u8)))

(definsn fr stilm "10000111 u8:8"
  (:asm "stilm" (imm u8))
  (:doc "ILM <- u8 (with FR60 >=16 protection rule).")
  (fr-set-ilm cpu u8))

(definsn fr addsp "10100011 s8:8"
  (:asm "addsp" (simm s8))
  (:doc "R15 <- R15 + sext(s8) * 4.")
  (set-reg gpr 15 (wrap 32 (+ (reg gpr 15) (* 4 (sext 8 s8))))))

(definsn fr extsb "10010111 1000 ri:4"
  (:asm "extsb" ri)
  (:doc "Ri <- sext(8, Ri[7:0]).")
  (set-reg gpr ri (wrap 32 (sext 8 (logand (reg gpr ri) #xFF)))))

(definsn fr extub "10010111 1001 ri:4"
  (:asm "extub" ri)
  (:doc "Ri <- extu(8, Ri[7:0]).")
  (set-reg gpr ri (logand (reg gpr ri) #xFF)))

(definsn fr extsh "10010111 1010 ri:4"
  (:asm "extsh" ri)
  (:doc "Ri <- sext(16, Ri[15:0]).")
  (set-reg gpr ri (wrap 32 (sext 16 (logand (reg gpr ri) #xFFFF)))))

(definsn fr extuh "10010111 1011 ri:4"
  (:asm "extuh" ri)
  (:doc "Ri <- extu(16, Ri[15:0]).")
  (set-reg gpr ri (logand (reg gpr ri) #xFFFF)))

(definsn fr xchb "10001010 rj:4 ri:4"
  (:asm "xchb" rj ri)
  (:doc "Byte semaphore exchange: TEMP=(Rj), (Rj)=Ri[7:0], Ri=extu(TEMP).")
  (let* ((ea (reg gpr rj))
         (tmp (mem 8 ea)))
    (set-mem 8 ea (logand (reg gpr ri) #xFF))
    (set-reg gpr ri tmp)))

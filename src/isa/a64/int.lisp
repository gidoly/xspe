;;;; int.lisp - A64 integer data processing: add, subtract, logical, variable shifts, written by hand from the stubs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each body is written from the Sail in gen/stubs.lisp (ScarletNX's
;;;; a64.sail: the decode and execute functions, sail-arm's translation of the
;;;; Arm ARM's pseudocode) in the normalized vocabulary (docs/norm.md). DEFA64W
;;;; writes the 32-bit and 64-bit encodings of one body, W its width. A
;;;; decode that throws Error_Undefined is (raise :illegal) with nothing else
;;;; written. The helpers with no core form are candidates in README.md.

(in-package :isa.a64)

;;; ---- the Sail's helpers, as macros over the core forms --------------------------

;; ShiftReg(m, type, amount): X[m] (31 the zero register) shifted (Arm ARM J1.1.3)
(defmacro shift-reg (w m type amount)
  (let ((v (gensym "V")) (k (gensym "K")))
    `(let ((,v (xreg ,m ,w)) (,k ,amount))
       (case ,type
         (0 (wrap ,w (ash ,v ,k)))
         (1 (ash ,v (- ,k)))
         (2 (wrap ,w (ash (sext ,w ,v) (- ,k))))
         (t (rotr ,w ,v ,k))))))

;; ExtendReg(m, option, shift): the low 8, 16, 32 or 64 bits of X[m] (option
;; 0-3 unsigned, 4-7 signed), at most W - shift of them, then shifted left.
;; When W - shift <= width (SXTX/UXTX, or W=32 SXTW/UXTW), bits >= W - shift
;; are shifted past W and discarded by (wrap W ...), so (ash v shift) is exact.
(defmacro extend-reg (w m option shift)
  (let ((v (gensym "V")) (o (gensym "O")) (s (gensym "S")) (rem (gensym "REM")))
    (flet ((ext (width)
             `(if (>= ,rem ,width)
                  (if (= (bit-at ,o 2) 1) (sext ,width ,v) (wrap ,width ,v))
                  ,v)))
      `(let* ((,v (xreg ,m ,w))
              (,o ,option)
              (,s ,shift)
              (,rem (- ,w ,s)))
         (wrap ,w
               (ash (case (wrap 2 ,o)
                      (0 ,(ext 8))
                      (1 ,(ext 16))
                      (2 ,(if (and (integerp w) (<= w 32)) v (ext 32)))
                      (t ,v))
                    ,s))))))

;; the bits of a field of WIDTH bits from the low one, repeated through W bits (a candidate)
(defmacro replicate (w x width)
  `(* ,x (floor (ones ,w) (ones ,width))))

;; DecodeBitMasks(N, imms, immr, immediate, W) (Arm ARM J1.1.3): the element
;; size is 2^len, len the highest set bit of N:NOT(imms); wmask is S + 1
;; ones rotated right by R in each element, tmask d + 1 ones, d = S - R
;; modulo the element size. The encodings it makes undefined are tested
;; before (LOGIC-IMM-UNDEFINED, the bitfields' own tests)
(defmacro bit-mask (w n imms immr which)
  (let ((len (gensym "LEN")) (levels (gensym "L")) (s (gensym "S")) (r (gensym "R")) (esize (gensym "E"))
        (elem (gensym "W")))
    `(let* ((,len (- (integer-length (logior (ash ,n 6) (logxor ,imms 63))) 1))
            (,levels (ones ,len))
            (,s (logand ,imms ,levels))
            (,r (logand ,immr ,levels))
            (,esize (ash 1 ,len))
            (,elem ,(if (eq which :w)
                        ;; ROR(Ones(S + 1), R) at esize bits: the bits from R up
                        ;; come down and the R low ones go to the top. Only
                        ;; those R bits are shifted left, so no value passes
                        ;; esize bits: all of Ones(64) shifted by 64 (S 63,
                        ;; R 0: LSL, LSR and ASR by 0) is past what lowered
                        ;; code computes in, and trapped there
                        `(let ((o (ones (+ ,s 1))))
                           (logior (ash o (- ,r)) (ash (logand o (ones ,r)) (- ,esize ,r))))
                        `(ones (+ (logand (- ,s ,r) (- ,esize 1)) 1)))))
       (replicate ,w ,elem ,esize))))
(defmacro logic-imm (w n imms immr) `(bit-mask ,w ,n ,imms ,immr :w))

;; the encodings DecodeBitMasks makes undefined: no element size (len < 1),
;; an element of all ones; and N = 1 in the 32-bit form
(defmacro logic-imm-undefined (w n imms)
  (let ((len (gensym "LEN")) (levels (gensym "L")))
    `(let* ((,len (- (integer-length (logior (ash ,n 6) (logxor ,imms 63))) 1))
            (,levels (if (< ,len 1) 0 (ones ,len))))
       (or (< ,len 1) (= (logand ,imms ,levels) ,levels) ,(if (= w 32) `(= ,n 1) nil)))))

;;; ---- ADD, SUB, ADDS, SUBS (immediate) ------------------------------------------
;; [a64.sail] execute_aarch64_instrs_integer_arithmetic_add_sub_immediate:
;; operand 1 is the SP for Rn 31; the sum is AddWithCarry(op1, imm or NOT
;; imm, 0 or 1); ADDS and SUBS set NZCV; Rd 31 is the SP unless S, else ZR
(defmacro addsub-imm (w sub setflags)
  `(let* ((a (xreg-sp rn ,w))
          (imm (ash imm12 (* 12 sh)))
          (b ,(if sub `(wrap ,w (lognot imm)) 'imm))
          (cin ,(if sub 1 0))
          (r (wrap ,w (+ a b cin))))
     ,@(when setflags `((set-nzcv-add ,w r a b cin)))
     ,(if setflags `(set-x rd ,w r) `(set-x-sp rd ,w r))))

(defa64w add-addsub-imm (w) (addsub-imm w nil nil))
(defa64w adds-addsub-imm (w) (addsub-imm w nil t))
(defa64w sub-addsub-imm (w) (addsub-imm w t nil))
(defa64w subs-addsub-imm (w) (addsub-imm w t t))

;;; ---- ADD, SUB, ADDS, SUBS (shifted register) -----------------------------------
;; decode: shift 3 (ROR) is undefined, and imm6 >= 32 in the 32-bit form;
;; operands X[n], ShiftReg(m), register 31 the zero register for all three
(defmacro addsub-shift (w sub setflags)
  `(if (or (= shift 3) ,(if (= w 32) `(= (bit-at imm6 5) 1) nil))
       (raise :illegal)
       (let* ((a (xreg rn ,w))
              (m (shift-reg ,w rm shift imm6))
              (b ,(if sub `(wrap ,w (lognot m)) 'm))
              (cin ,(if sub 1 0))
              (r (wrap ,w (+ a b cin))))
         ,@(when setflags `((set-nzcv-add ,w r a b cin)))
         (set-x rd ,w r))))

(defa64w add-addsub-shift (w) (addsub-shift w nil nil))
(defa64w adds-addsub-shift (w) (addsub-shift w nil t))
(defa64w sub-addsub-shift (w) (addsub-shift w t nil))
(defa64w subs-addsub-shift (w) (addsub-shift w t t))

;;; ---- ADD, SUB, ADDS, SUBS (extended register) ----------------------------------
;; decode: imm3 > 4 is undefined; operand 1 the SP for Rn 31, operand 2
;; ExtendReg(m, option, imm3); Rd 31 the SP unless S
(defmacro addsub-ext (w sub setflags)
  `(if (> imm3 4)
       (raise :illegal)
       (let* ((a (xreg-sp rn ,w))
              (m (extend-reg ,w rm option imm3))
              (b ,(if sub `(wrap ,w (lognot m)) 'm))
              (cin ,(if sub 1 0))
              (r (wrap ,w (+ a b cin))))
         ,@(when setflags `((set-nzcv-add ,w r a b cin)))
         ,(if setflags `(set-x rd ,w r) `(set-x-sp rd ,w r)))))

(defa64w add-addsub-ext (w) (addsub-ext w nil nil))
(defa64w adds-addsub-ext (w) (addsub-ext w nil t))
(defa64w sub-addsub-ext (w) (addsub-ext w t nil))
(defa64w subs-addsub-ext (w) (addsub-ext w t t))

;;; ---- AND, ORR, EOR, ANDS (immediate) -------------------------------------------
;; operand 1 X[n] (31 ZR); the immediate DecodeBitMasks' wmask; Rd 31 the SP
;; unless ANDS; ANDS sets N and Z and clears C and V
(defmacro logic-imm-body (w op setflags)
  `(if (logic-imm-undefined ,w n imms)
       (raise :illegal)
       (let ((r (,op (xreg rn ,w) (logic-imm ,w n imms immr))))
         ,@(when setflags `((set-nzcv-logic ,w r)))
         ,(if setflags `(set-x rd ,w r) `(set-x-sp rd ,w r)))))

(defa64w and-log-imm (w) (logic-imm-body w logand nil))
(defa64w ands-log-imm (w) (logic-imm-body w logand t))
(defa64w orr-log-imm (w) (logic-imm-body w logior nil))
(defa64w eor-log-imm (w) (logic-imm-body w logxor nil))

;;; ---- AND, ORR, EOR, ANDS, BIC, ORN (shifted register) ---------------------------
;; imm6 >= 32 is undefined in the 32-bit form; operand 2 ShiftReg(m) (ROR
;; allowed), inverted for BIC and ORN; Rd 31 the zero register
(defmacro logic-shift-body (w op invert setflags)
  `(if ,(if (= w 32) `(= (bit-at imm6 5) 1) nil)
       (raise :illegal)
       (let* ((m (shift-reg ,w rm shift imm6))
              (r (,op (xreg rn ,w) ,(if invert `(wrap ,w (lognot m)) 'm))))
         ,@(when setflags `((set-nzcv-logic ,w r)))
         (set-x rd ,w r))))

(defa64w and-log-shift (w) (logic-shift-body w logand nil nil))
(defa64w ands-log-shift (w) (logic-shift-body w logand nil t))
(defa64w orr-log-shift (w) (logic-shift-body w logior nil nil))
(defa64w eor-log-shift (w) (logic-shift-body w logxor nil nil))
(defa64w bic-log-shift (w) (logic-shift-body w logand t nil))
(defa64w orn-log-shift (w) (logic-shift-body w logior t nil))
(defa64w eon (w) (logic-shift-body w logxor t nil))
(defa64w bics (w) (logic-shift-body w logand t t))

;;; ---- LSLV, LSRV, ASRV, RORV ----------------------------------------------------
;; X[n] shifted by X[m] modulo W (both 31 the zero register)
(defa64w lslv (w) (set-x rd w (shift-reg w rn 0 (mod (xreg rm w) w))))
(defa64w lsrv (w) (set-x rd w (shift-reg w rn 1 (mod (xreg rm w) w))))
(defa64w asrv (w) (set-x rd w (shift-reg w rn 2 (mod (xreg rm w) w))))
(defa64w rorv (w) (set-x rd w (shift-reg w rn 3 (mod (xreg rm w) w))))
;;; ---- ADC, ADCS, SBC, SBCS (branch a64-simd) --------------------------------------
;; [a64.sail] execute_aarch64_instrs_integer_arithmetic_add_sub_carry:
;; AddWithCarry(X[n], X[m] or NOT X[m], PSTATE.C); 31 the zero register
(defmacro addsub-carry (w sub setflags)
  `(let* ((a (xreg rn ,w))
          (b ,(if sub `(wrap ,w (lognot (xreg rm ,w))) `(xreg rm ,w)))
          (cin (reg-field nzcv c))
          (r (wrap ,w (+ a b cin))))
     ,@(when setflags `((set-nzcv-add ,w r a b cin)))
     (set-x rd ,w r)))
(defa64w adc (w) (addsub-carry w nil nil))
(defa64w adcs (w) (addsub-carry w nil t))
(defa64w sbc (w) (addsub-carry w t nil))
(defa64w sbcs (w) (addsub-carry w t t))

;;; ---- CLS, CLZ, RBIT, REV, REV16, REV32 ---------------------------------------------
;; [a64.sail] execute_..._integer_arithmetic_cnt, _rbit, _rev: REV16 and
;; REV32 reverse the bytes of each halfword and word (BSWAP of each
;; container). REV's opc (bits 11-10) 10 is REV in the 32-bit form (11
;; there unallocated); in the 64-bit one 11, 10 being REV32 (rev32-int,
;; which fixes the bit)
(defa64w cls-int (w) (set-x rd w (cls w (xreg rn w))))
(defa64w clz-int (w) (set-x rd w (clz w (xreg rn w))))
(defa64w rbit-int (w) (set-x rd w (bitrev w (xreg rn w))))
(defmacro rev-containers (w c x)
  (let ((v (gensym "X")))
    `(let ((,v ,x))
       (logior ,@(loop for k below (floor w c) collect `(ash (bswap ,c (bit-field ,v ,(* k c) ,c)) ,(* k c)))))))
(defa64 rev-32 (:doc "rev (32-bit)") (if (= (bit-at insn 10) 1) (raise :illegal) (set-x rd 32 (bswap 32 (xreg rn 32)))))
(defa64 rev-64 (:doc "rev (64-bit)") (set-x rd 64 (bswap 64 (xreg rn 64))))
(defa64w rev16-int (w) (set-x rd w (rev-containers w 16 (xreg rn w))))
(defa64 rev32-int (:doc "rev32") (set-x rd 64 (rev-containers 64 32 (xreg rn 64))))

;;; ---- UDF ------------------------------------------------------------------------------
;; [a64.sail] execute_aarch64_instrs_udf: permanently undefined
(defa64 udf-perm-undef (:doc "udf") (raise :illegal))

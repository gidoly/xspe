;;;; alu.lisp - CEVA XpertTeak 40-bit ALU, logic, bit-field, shift, and normalization ops.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

(defmacro ceva-set-acc-flags-inline (val)
  "Emit pure core flag updates (fz, fm, fe, fn) on st0 from 40-bit expression VAL."
  `(let* ((v40 (wrap 40 ,val))
          (fz (if (= v40 0) 1 0))
          (fm (if (logbitp 39 v40) 1 0))
          (fe (if (/= (ldb (byte 9 31) v40) (if (logbitp 31 v40) #x1FF 0)) 1 0))
          (fn (if (or (= fz 1)
                      (and (= fe 0) (/= (if (logbitp 31 v40) 1 0) (if (logbitp 30 v40) 1 0))))
                  1 0)))
     (set-reg-field st0 fe fe)
     (set-reg-field st0 fn fn)
     (set-reg-field st0 fm fm)
     (set-reg-field st0 fz fz)))

(defmacro ceva-sat-set-a0-inline (val)
  `(let ((v40 (wrap 40 ,val)))
     (ceva-set-acc-flags-inline v40)
     (if (= (reg-field mod0 sata) 0)
         (if (/= (ldb (byte 9 31) v40) (if (logbitp 31 v40) #x1FF 0))
             (progn
               (set-reg-field st0 flm 1)
               (set-reg a0 (if (logbitp 39 v40) #xFF80000000 #x007FFFFFFF)))
             (set-reg a0 v40))
         (set-reg a0 v40))))

(defmacro ceva-sat-set-a1-inline (val)
  `(let ((v40 (wrap 40 ,val)))
     (ceva-set-acc-flags-inline v40)
     (if (= (reg-field mod0 sata) 0)
         (if (/= (ldb (byte 9 31) v40) (if (logbitp 31 v40) #x1FF 0))
             (progn
               (set-reg-field st0 flm 1)
               (set-reg a1 (if (logbitp 39 v40) #xFF80000000 #x007FFFFFFF)))
             (set-reg a1 v40))
         (set-reg a1 v40))))

(defun ceva-alm-extend (op u16val)
  (declare (type (unsigned-byte 8) op) (type (unsigned-byte 16) u16val))
  (case op
    ((3 6 7) (ceva-sext16-40 u16val))
    ((9 11)  (ceva-sext32-40 (ash u16val 16)))
    (t       u16val)))

(defun ceva-do-alm (cpu op val40 ax)
  "Execute Alm/Alu operation OP (0..15) with 40-bit operand VAL40 and Ax (0=a0, 1=a1)."
  (declare (type ceva cpu) (type (unsigned-byte 8) op ax) (type (unsigned-byte 64) val40))
  (let ((acc (ceva-get-ax cpu ax))
        (a (logand val40 #xFFFFFFFFFF)))
    (case (logand op #xF)
      (0  (let ((r (logior acc a))) (ceva-set-acc-flags cpu r) (ceva-set-ax cpu ax r)))
      (1  (let ((r (logand acc a))) (ceva-set-acc-flags cpu r) (ceva-set-ax cpu ax r)))
      (2  (let ((r (logxor acc a))) (ceva-set-acc-flags cpu r) (ceva-set-ax cpu ax r)))
      ((3 9 10)
       (let ((r (ceva-addsub40 cpu acc a 0)))
         (ceva-sat-and-set-ax cpu ax r)))
      (4  (ceva-set-st0-bit cpu 11 (if (= (logand acc a #xFFFF) 0) 1 0)))
      (5  (ceva-set-st0-bit cpu 11 (if (= (logand acc (lognot a) #xFFFF) 0) 1 0)))
      ((6 15)
       (let ((r (ceva-addsub40 cpu acc a 1)))
         (ceva-set-acc-flags cpu r)))
      ((7 11 12)
       (let ((r (ceva-addsub40 cpu acc a 1)))
         (ceva-sat-and-set-ax cpu ax r)))
      (8
       (let* ((prod (ceva-product-bus40 cpu 0))
              (r (ceva-addsub40 cpu acc prod 1)))
         (ceva-sat-and-set-ax cpu ax r)
         (setf (ceva-x0 cpu) (logand a #xFFFF))
         (ceva-do-mul cpu 0 1 1)))
      (13
       (setf (ceva-x0 cpu) (logand a #xFFFF)
             (ceva-y0 cpu) (logand a #xFFFF))
       (ceva-do-mul cpu 0 1 1))
      (14
       (let* ((prod (ceva-product-bus40 cpu 0))
              (r (ceva-addsub40 cpu acc prod 0)))
         (ceva-sat-and-set-ax cpu ax r)
         (setf (ceva-x0 cpu) (logand a #xFFFF)
               (ceva-y0 cpu) (logand a #xFFFF))
         (ceva-do-mul cpu 0 1 1)))
      (t 0))))

(defun ceva-do-alb (cpu op imm16 bv)
  "Execute Alb bit/word op OP (0..7) on 16-bit BV with IMM16 -> (values result modified-p)."
  (declare (type ceva cpu) (type (unsigned-byte 8) op) (type (unsigned-byte 16) imm16 bv))
  (let ((res 0) (modp t))
    (case (logand op 7)
      (0 (setq res (logior imm16 bv)) (ceva-set-st0-bit cpu 10 (logand (ash res -15) 1)))
      (1 (setq res (logand (lognot imm16) bv)) (ceva-set-st0-bit cpu 10 (logand (ash res -15) 1)))
      (2 (setq res (logxor imm16 bv)) (ceva-set-st0-bit cpu 10 (logand (ash res -15) 1)))
      (3 (let* ((sum (+ imm16 bv))
                (s16 (+ (if (logbitp 15 bv) (- bv #x10000) bv)
                        (if (logbitp 15 imm16) (- imm16 #x10000) imm16))))
           (ceva-set-st0-bit cpu 7 (if (>= sum #x10000) 1 0))
           (ceva-set-st0-bit cpu 10 (if (< s16 0) 1 0))
           (setq res (logand sum #xFFFF))))
      (4 (setq res (if (/= (logand imm16 bv) 0) 1 0) modp nil))
      (5 (setq res (if (/= (logand imm16 (lognot bv)) 0) 1 0) modp nil))
      (t (let* ((diff (logand (- bv imm16) #x1FFFF))
                (s16 (- (if (logbitp 15 bv) (- bv #x10000) bv)
                        (if (logbitp 15 imm16) (- imm16 #x10000) imm16))))
           (ceva-set-st0-bit cpu 7 (logand (ash diff -16) 1))
           (ceva-set-st0-bit cpu 10 (if (< s16 0) 1 0))
           (setq res (logand diff #xFFFF))
           (when (= (logand op 7) 6) (setq modp nil)))))
    (ceva-set-st0-bit cpu 11 (if (= res 0) 1 0))
    (values res modp)))

(defun ceva-do-moda (cpu op ab-idx cond)
  "Execute Moda4/Moda3 operation OP on Ab accumulator AB-IDX when COND passes."
  (declare (type ceva cpu) (type (unsigned-byte 8) op ab-idx cond))
  (when (ceva-cond-p cpu cond)
    (let ((v (ceva-get-ab cpu ab-idx)))
      (case (logand op #xF)
        (0  (let ((r (ceva-shift40 cpu v #xFFFF))) (ceva-sat-and-set-ab cpu ab-idx r)))
        (1  (let ((r (ceva-shift40 cpu v #xFFFC))) (ceva-sat-and-set-ab cpu ab-idx r)))
        (2  (let ((r (ceva-shift40 cpu v 1)))      (ceva-sat-and-set-ab cpu ab-idx r)))
        (3  (let ((r (ceva-shift40 cpu v 4)))      (ceva-sat-and-set-ab cpu ab-idx r)))
        (4  (let ((c (logand (ash (ceva-st0 cpu) -7) 1))
                  (nc (logand v 1)))
              (ceva-set-st0-bit cpu 7 nc)
              (let ((r (logior (ash v -1) (ash c 39))))
                (ceva-set-acc-flags cpu r) (ceva-set-ab cpu ab-idx r))))
        (5  (let ((c (logand (ash (ceva-st0 cpu) -7) 1))
                  (nc (logand (ash v -39) 1)))
              (ceva-set-st0-bit cpu 7 nc)
              (let ((r (logior (logand (ash v 1) #xFFFFFFFFFF) c)))
                (ceva-set-acc-flags cpu r) (ceva-set-ab cpu ab-idx r))))
        (6  (ceva-sat-and-set-ab cpu ab-idx 0))
        (8  (let ((r (logand (lognot v) #xFFFFFFFFFF)))
              (ceva-set-acc-flags cpu r) (ceva-set-ab cpu ab-idx r)))
        (9  (ceva-set-st0-bit cpu 7 (if (/= v 0) 1 0))
            (ceva-set-st0-bit cpu 8 (if (= v #x8000000000) 1 0))
            (ceva-sat-and-set-ab cpu ab-idx (logand (- #x10000000000 v) #xFFFFFFFFFF)))
        (10 (let ((r (ceva-addsub40 cpu v #x8000 0))) (ceva-sat-and-set-ab cpu ab-idx r)))
        (11 (let ((r (ceva-addsub40 cpu (ceva-product-bus40 cpu 0) #x8000 0)))
              (ceva-sat-and-set-ab cpu ab-idx r)))
        (12 (ceva-sat-and-set-ab cpu ab-idx #x8000))
        (13 (let ((r (ceva-addsub40 cpu v 1 0))) (ceva-sat-and-set-ab cpu ab-idx r)))
        (14 (let ((r (ceva-addsub40 cpu v 1 1))) (ceva-sat-and-set-ab cpu ab-idx r)))
        (15 (ceva-sat-and-set-ab cpu ab-idx v))
        (t  0)))))

(defun ceva-exp40 (v40)
  "Leading sign-bit count minus 8 (teakra Exp) -> 16-bit unsigned SV."
  (declare (type (unsigned-byte 64) v40))
  (let* ((v (logand v40 #xFFFFFFFFFF))
         (sign (logand (ash v -39) 1))
         (bit 38)
         (count 0))
    (declare (type (signed-byte 16) bit count))
    (loop while (and (>= bit 0) (= (logand (ash v (- bit)) 1) sign))
          do (setq count (+ count 1) bit (- bit 1)))
    (logand (- count 8) #xFFFF)))

;;; Pure core a0/a1 1-word ALU/MOV ops for automatic host tile extraction (src/isel/ceva.lisp)
(defceva or_imm8_a0 (:asm imm8)
  (let ((r (logior (reg a0) imm8)))
    (ceva-set-acc-flags-inline r)
    (set-reg a0 r)))

(defceva xor_imm8_a0 (:asm imm8)
  (let ((r (logxor (reg a0) imm8)))
    (ceva-set-acc-flags-inline r)
    (set-reg a0 r)))

(defceva and_imm8_a0 (:asm imm8)
  (let ((r-flag (logand (reg a0) imm8))
        (r-acc (logior (logand (reg a0) #xFF00) (logand (reg a0) imm8))))
    (ceva-set-acc-flags-inline r-flag)
    (set-reg a0 r-acc)))

(defceva add_imm8_a0 (:asm imm8)
  (let* ((ua (reg a0))
         (sum (+ ua imm8))
         (r (wrap 40 sum))
         (fc0 (if (logbitp 40 sum) 1 0))
         (fv (if (logbitp 39 (logand (lognot (logxor ua imm8)) (logxor ua r))) 1 0)))
    (set-reg-field st0 fc0 fc0)
    (set-reg-field st0 fv fv)
    (ceva-sat-set-a0-inline r)))

(defceva sub_imm8_a0 (:asm imm8)
  (let* ((ua (reg a0))
         (diff (- ua imm8))
         (r (wrap 40 diff))
         (fc0 (if (< ua imm8) 1 0))
         (nb (logxor imm8 #xFFFFFFFFFF))
         (fv (if (logbitp 39 (logand (lognot (logxor ua nb)) (logxor ua r))) 1 0)))
    (set-reg-field st0 fc0 fc0)
    (set-reg-field st0 fv fv)
    (ceva-sat-set-a0-inline r)))

(defceva cmp_imm8_a0 (:asm imm8)
  (let* ((ua (reg a0))
         (diff (- ua imm8))
         (r (wrap 40 diff))
         (fc0 (if (< ua imm8) 1 0))
         (nb (logxor imm8 #xFFFFFFFFFF))
         (fv (if (logbitp 39 (logand (lognot (logxor ua nb)) (logxor ua r))) 1 0)))
    (set-reg-field st0 fc0 fc0)
    (set-reg-field st0 fv fv)
    (ceva-set-acc-flags-inline r)))

(defceva mov_imm8_a0l (:asm imm8)
  (ceva-sat-set-a0-inline imm8))

(defceva clr_a0 (:asm)
  (ceva-sat-set-a0-inline 0))

(defceva not_a0 (:asm)
  (let ((r (wrap 40 (lognot (reg a0)))))
    (ceva-set-acc-flags-inline r)
    (set-reg a0 r)))

(defceva neg_a0 (:asm)
  (let* ((ua (reg a0))
         (r (wrap 40 (- 0 ua))))
    (set-reg-field st0 fc0 (if (/= ua 0) 1 0))
    (set-reg-field st0 fv (if (= ua #x8000000000) 1 0))
    (ceva-sat-set-a0-inline r)))

(defceva inc_a0 (:asm)
  (let* ((ua (reg a0))
         (sum (+ ua 1))
         (r (wrap 40 sum))
         (fv (if (= ua #x7FFFFFFFFF) 1 0)))
    (set-reg-field st0 fc0 (if (logbitp 40 sum) 1 0))
    (set-reg-field st0 fv fv)
    (ceva-sat-set-a0-inline r)))

(defceva dec_a0 (:asm)
  (let* ((ua (reg a0))
         (r (wrap 40 (- ua 1)))
         (fv (if (= ua #x8000000000) 1 0)))
    (set-reg-field st0 fc0 (if (= ua 0) 1 0))
    (set-reg-field st0 fv fv)
    (ceva-sat-set-a0-inline r)))

(defceva or_imm8_a1  (:asm imm8) (let ((r (logior (reg a1) imm8))) (ceva-set-acc-flags-inline r) (set-reg a1 r)))
(defceva xor_imm8_a1 (:asm imm8) (let ((r (logxor (reg a1) imm8))) (ceva-set-acc-flags-inline r) (set-reg a1 r)))
(defceva and_imm8_a1 (:asm imm8)
  (let ((rf (logand (reg a1) imm8)) (ra (logior (logand (reg a1) #xFF00) (logand (reg a1) imm8))))
    (ceva-set-acc-flags-inline rf) (set-reg a1 ra)))
(defceva add_imm8_a1 (:asm imm8) (ceva-sat-set-a1-inline (ceva-addsub40 cpu (reg a1) imm8 0)))
(defceva cmp_imm8_a1 (:asm imm8) (ceva-set-acc-flags cpu (ceva-addsub40 cpu (reg a1) imm8 1)))
(defceva sub_imm8_a1 (:asm imm8) (ceva-sat-set-a1-inline (ceva-addsub40 cpu (reg a1) imm8 1)))
(defceva mov_imm8_a1l (:asm imm8) (ceva-sat-set-a1-inline imm8))

(defun ceva-read-alm-reg5 (cpu op r5)
  (declare (type ceva cpu) (type (unsigned-byte 8) op r5))
  (let ((i (logand r5 #x1F))
        (logic-p (or (= op 0) (= op 1) (= op 2) (= op 4) (= op 5))))
    (cond
      ((and (= i 11) logic-p) (ceva-product-bus40 cpu 0))
      ((= i 11) (logand (ceva-product-bus40 cpu 0) #xFFFFFFFFFF))
      ((and (= i 24) logic-p) (ceva-a0 cpu))
      ((and (= i 25) logic-p) (ceva-a1 cpu))
      ((= i 24) (ceva-a0 cpu))
      ((= i 25) (ceva-a1 cpu))
      (t (ceva-alm-extend op (ceva-read-reg5 cpu r5))))))

(defun ceva-read-exp-reg5 (cpu r5)
  (declare (type ceva cpu) (type (unsigned-byte 8) r5))
  (let ((i (logand r5 #x1F)))
    (cond ((= i 24) (ceva-a0 cpu))
          ((= i 25) (ceva-a1 cpu))
          ((= i 11) (ceva-product-bus40 cpu 0))
          (t (ceva-sext32-40 (ash (ceva-read-reg5 cpu r5) 16))))))

(defun ceva-do-divs (cpu da ax)
  (declare (type ceva cpu) (type (unsigned-byte 16) da) (type (unsigned-byte 8) ax))
  (let* ((db (ceva-get-ax cpu ax))
         (sub40 (logand (- db (ash da 15)) #xFFFFFFFFFF)))
    (if (logbitp 39 sub40)
        (let ((r (logand (ash db 1) #xFFFFFFFFFF)))
          (ceva-set-acc-flags cpu r) (ceva-set-ax cpu ax r))
        (let ((r (logand (+ (ash sub40 1) 1) #xFFFFFFFFFF)))
          (ceva-set-acc-flags cpu r) (ceva-set-ax cpu ax r)))))

(defceva norm (:asm ax rn stepzids) 
  (let* ((v (ceva-get-ax cpu ax)) (sv (ceva-exp40 v))) (ceva-dmem-write cpu (ceva-rn-step cpu rn stepzids) sv) (ceva-sat-and-set-ax cpu ax (ceva-shift40 cpu v sv))))

(defceva alm (:asm alm memimm8 ax) 
  (ceva-do-alm cpu alm (ceva-alm-extend alm (ceva-read-memimm8 cpu memimm8)) ax))

(defceva alm_1 (:asm alm rn stepzids ax) 
  (ceva-do-alm cpu alm (ceva-alm-extend alm (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids))) ax))

(defceva alm_2 (:asm alm register ax) 
  (ceva-do-alm cpu alm (ceva-read-alm-reg5 cpu alm register) ax))

(defceva alm_r6 (:asm ax) 
  (ceva-do-alm cpu 0 (ceva-alm-extend 0 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_1 (:asm ax) 
  (ceva-do-alm cpu 1 (ceva-alm-extend 1 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_2 (:asm ax) 
  (ceva-do-alm cpu 2 (ceva-alm-extend 2 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_3 (:asm ax) 
  (ceva-do-alm cpu 3 (ceva-alm-extend 3 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_4 (:asm ax) 
  (ceva-do-alm cpu 4 (ceva-alm-extend 4 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_5 (:asm ax) 
  (ceva-do-alm cpu 5 (ceva-alm-extend 5 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_6 (:asm ax) 
  (ceva-do-alm cpu 6 (ceva-alm-extend 6 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_7 (:asm ax) 
  (ceva-do-alm cpu 7 (ceva-alm-extend 7 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_8 (:asm ax) 
  (ceva-do-alm cpu 8 (ceva-alm-extend 8 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_9 (:asm ax) 
  (ceva-do-alm cpu 9 (ceva-alm-extend 9 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_10 (:asm ax) 
  (ceva-do-alm cpu 10 (ceva-alm-extend 10 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_11 (:asm ax) 
  (ceva-do-alm cpu 11 (ceva-alm-extend 11 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_12 (:asm ax) 
  (ceva-do-alm cpu 12 (ceva-alm-extend 12 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_13 (:asm) 
  (ceva-do-alm cpu 13 (ceva-alm-extend 13 (aref (ceva-r cpu) 6)) 0))

(defceva alm_r6_14 (:asm ax) 
  (ceva-do-alm cpu 14 (ceva-alm-extend 14 (aref (ceva-r cpu) 6)) ax))

(defceva alm_r6_15 (:asm ax) 
  (ceva-do-alm cpu 15 (ceva-alm-extend 15 (aref (ceva-r cpu) 6)) ax))

(defceva alu (:asm alu word2 ax) 
  (ceva-do-alm cpu alu (ceva-alm-extend alu (ceva-dmem-read cpu word2)) ax))

(defceva alu_1 (:asm alu word2 ax) 
  (ceva-do-alm cpu (logior 6 alu) (ceva-alm-extend (logior 6 alu) (ceva-dmem-read cpu word2)) ax))

(defceva alu_2 (:asm alu word2 ax) 
  (ceva-do-alm cpu alu (ceva-alm-extend alu (ceva-read-memr7imm16 cpu word2)) ax))

(defceva alu_3 (:asm alu word2 ax) 
  (ceva-do-alm cpu (logior 6 alu) (ceva-alm-extend (logior 6 alu) (ceva-read-memr7imm16 cpu word2)) ax))

(defceva alu_4 (:asm alu word2 ax) 
  (ceva-do-alm cpu alu (ceva-alm-extend alu word2) ax))

(defceva alu_5 (:asm alu word2 ax) 
  (ceva-do-alm cpu (logior 6 alu) (ceva-alm-extend (logior 6 alu) word2) ax))

(defceva alu_6 (:asm alu memr7imm7s ax) 
  (ceva-do-alm cpu alu (ceva-alm-extend alu (ceva-read-memr7imm7s cpu memr7imm7s)) ax))

(defceva alu_7 (:asm alu memr7imm7s ax) 
  (ceva-do-alm cpu (logior 6 alu) (ceva-alm-extend (logior 6 alu) (ceva-read-memr7imm7s cpu memr7imm7s)) ax))

(defceva or (:asm ab ax ax1) 
  (let ((r (logior (ceva-get-ab cpu ab) (ceva-get-ax cpu ax)))) (ceva-set-acc-flags cpu r) (ceva-set-ax cpu ax1 r)))

(defceva or_1 (:asm ax bx ax1) 
  (let ((r (logior (ceva-get-ax cpu ax) (ceva-get-ab cpu bx)))) (ceva-set-acc-flags cpu r) (ceva-set-ax cpu ax1 r)))

(defceva or_2 (:asm bx bx1 ax) 
  (let ((r (logior (ceva-get-ab cpu bx) (ceva-get-ab cpu bx1)))) (ceva-set-acc-flags cpu r) (ceva-set-ax cpu ax r)))

(defceva alb (:asm alb word2 memimm8) 
  (multiple-value-bind (res modp) (ceva-do-alb cpu alb word2 (ceva-read-memimm8 cpu memimm8)) (when modp (ceva-write-memimm8 cpu memimm8 res))))

(defceva alb_1 (:asm alb word2 rn stepzids) 
  (let ((addr (ceva-rn-step cpu rn stepzids))) (multiple-value-bind (res modp) (ceva-do-alb cpu alb word2 (ceva-dmem-read cpu addr)) (when modp (ceva-dmem-write cpu addr res)))))

(defceva alb_2 (:asm alb word2 register) 
  (multiple-value-bind (res modp) (ceva-do-alb cpu alb word2 (ceva-read-reg5 cpu register)) (when modp (ceva-write-reg5 cpu register res))))

(defceva alb_r6 (:asm alb word2) 
  (multiple-value-bind (res modp) (ceva-do-alb cpu alb word2 (aref (ceva-r cpu) 6)) (when modp (setf (aref (ceva-r cpu) 6) res))))

(defceva alb_3 (:asm word2 sttmod) 
  (multiple-value-bind (res modp) (ceva-do-alb cpu 0 word2 (ceva-read-sttmod cpu sttmod)) (when modp (ceva-write-sttmod cpu sttmod res))))

(defceva alb_4 (:asm word2 sttmod) 
  (multiple-value-bind (res modp) (ceva-do-alb cpu 1 word2 (ceva-read-sttmod cpu sttmod)) (when modp (ceva-write-sttmod cpu sttmod res))))

(defceva alb_5 (:asm word2 sttmod) 
  (multiple-value-bind (res modp) (ceva-do-alb cpu 2 word2 (ceva-read-sttmod cpu sttmod)) (when modp (ceva-write-sttmod cpu sttmod res))))

(defceva alb_6 (:asm word2 sttmod) 
  (multiple-value-bind (res modp) (ceva-do-alb cpu 4 word2 (ceva-read-sttmod cpu sttmod)) (when modp (ceva-write-sttmod cpu sttmod res))))

(defceva alb_7 (:asm word2 sttmod) 
  (multiple-value-bind (res modp) (ceva-do-alb cpu 5 word2 (ceva-read-sttmod cpu sttmod)) (when modp (ceva-write-sttmod cpu sttmod res))))

(defceva add (:asm ab bx) 
  (ceva-sat-and-set-ab cpu bx (ceva-addsub40 cpu (ceva-get-ab cpu bx) (ceva-get-ab cpu ab) 0)))

(defceva add_1 (:asm bx ax) 
  (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-get-ax cpu ax) (ceva-get-ab cpu bx) 0)))

(defceva add_p1 (:asm ax) 
  (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-get-ax cpu ax) (ceva-product-bus40 cpu 1) 0)))

(defceva add_2 (:asm px bx) 
  (ceva-sat-and-set-ab cpu bx (ceva-addsub40 cpu (ceva-get-ab cpu bx) (ceva-product-bus40 cpu px) 0)))

(defceva sub (:asm ab bx) 
  (ceva-sat-and-set-ab cpu bx (ceva-addsub40 cpu (ceva-get-ab cpu bx) (ceva-get-ab cpu ab) 1)))

(defceva sub_1 (:asm bx ax) 
  (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-get-ax cpu ax) (ceva-get-ab cpu bx) 1)))

(defceva sub_p1 (:asm ax) 
  (ceva-sat-and-set-ax cpu ax (ceva-addsub40 cpu (ceva-get-ax cpu ax) (ceva-product-bus40 cpu 1) 1)))

(defceva sub_2 (:asm px bx) 
  (ceva-sat-and-set-ab cpu bx (ceva-addsub40 cpu (ceva-get-ab cpu bx) (ceva-product-bus40 cpu px) 1)))

(defceva moda4 (:asm moda4 cond) 
  (ceva-do-moda cpu moda4 (+ 2 0) cond))

(defceva moda4_1 (:asm moda4 cond) 
  (ceva-do-moda cpu (logior 4 moda4) (+ 2 0) cond))

(defceva moda4_2 (:asm) 
  (ceva-do-moda cpu 6 (+ 2 0) 1))

(defceva moda4_3 (:asm cond) 
  (ceva-do-moda cpu 6 (+ 2 0) (logior 2 cond)))

(defceva moda4_4 (:asm cond) 
  (ceva-do-moda cpu 6 (+ 2 0) (logior 4 cond)))

(defceva moda4_5 (:asm cond) 
  (ceva-do-moda cpu 6 (+ 2 0) (logior 8 cond)))

(defceva moda4_6 (:asm) 
  (ceva-do-moda cpu 8 (+ 2 0) 1))

(defceva moda4_7 (:asm cond) 
  (ceva-do-moda cpu 8 (+ 2 0) (logior 2 cond)))

(defceva moda4_8 (:asm cond) 
  (ceva-do-moda cpu 8 (+ 2 0) (logior 4 cond)))

(defceva moda4_9 (:asm cond) 
  (ceva-do-moda cpu 8 (+ 2 0) (logior 8 cond)))

(defceva moda4_10 (:asm) 
  (ceva-do-moda cpu 9 (+ 2 0) 1))

(defceva moda4_11 (:asm cond) 
  (ceva-do-moda cpu 9 (+ 2 0) (logior 2 cond)))

(defceva moda4_12 (:asm cond) 
  (ceva-do-moda cpu 9 (+ 2 0) (logior 4 cond)))

(defceva moda4_13 (:asm cond) 
  (ceva-do-moda cpu 9 (+ 2 0) (logior 8 cond)))

(defceva moda4_14 (:asm moda4 cond) 
  (ceva-do-moda cpu (logior 10 moda4) (+ 2 0) cond))

(defceva moda4_15 (:asm cond) 
  (ceva-do-moda cpu 12 (+ 2 0) cond))

(defceva moda4_16 (:asm) 
  (ceva-do-moda cpu 13 (+ 2 0) 1))

(defceva moda4_17 (:asm cond) 
  (ceva-do-moda cpu 13 (+ 2 0) (logior 2 cond)))

(defceva moda4_18 (:asm cond) 
  (ceva-do-moda cpu 13 (+ 2 0) (logior 4 cond)))

(defceva moda4_19 (:asm cond) 
  (ceva-do-moda cpu 13 (+ 2 0) (logior 8 cond)))

(defceva moda4_20 (:asm) 
  (ceva-do-moda cpu 14 (+ 2 0) 1))

(defceva moda4_21 (:asm cond) 
  (ceva-do-moda cpu 14 (+ 2 0) (logior 2 cond)))

(defceva moda4_22 (:asm cond) 
  (ceva-do-moda cpu 14 (+ 2 0) (logior 4 cond)))

(defceva moda4_23 (:asm cond) 
  (ceva-do-moda cpu 14 (+ 2 0) (logior 8 cond)))

(defceva moda4_24 (:asm cond) 
  (ceva-do-moda cpu 15 (+ 2 0) cond))

(defceva moda4_25 (:asm moda4 cond) 
  (ceva-do-moda cpu moda4 (+ 2 1) cond))

(defceva moda4_26 (:asm moda4 cond) 
  (ceva-do-moda cpu (logior 4 moda4) (+ 2 1) cond))

(defceva moda4_27 (:asm cond) 
  (ceva-do-moda cpu 6 (+ 2 1) cond))

(defceva moda4_28 (:asm moda4 cond) 
  (ceva-do-moda cpu (logior 8 moda4) (+ 2 1) cond))

(defceva moda3 (:asm moda3 bx cond) 
  (ceva-do-moda cpu moda3 bx cond))

(defceva clr (:asm ab ab1) 
  (progn (ceva-sat-and-set-ab cpu ab 0) (when (/= ab1 ab) (ceva-sat-and-set-ab cpu ab1 0))))

(defceva clrr (:asm ab ab1) 
  (progn (ceva-sat-and-set-ab cpu ab #x8000) (when (/= ab1 ab) (ceva-sat-and-set-ab cpu ab1 #x8000))))

(defceva bitrev (:asm rn) 
  (setf (aref (ceva-r cpu) rn) (ceva-bitrev16 (aref (ceva-r cpu) rn))))

(defceva shfc (:asm ab ab1 cond) 
  (when (ceva-cond-p cpu cond) (ceva-sat-and-set-ab cpu ab1 (ceva-shift40 cpu (ceva-get-ab cpu ab) (ceva-sv cpu)))))

(defceva shfi (:asm ab ab1 imm6s) 
  (ceva-sat-and-set-ab cpu ab1 (ceva-shift40 cpu (ceva-get-ab cpu ab) (ceva-sext6-16 imm6s))))

(defceva tstb (:asm memimm8 imm4) 
  (ceva-set-st0-bit cpu 11 (if (= (logand (ceva-read-memimm8 cpu memimm8) (ash 1 imm4)) 0) 1 0)))

(defceva tstb_1 (:asm rn stepzids imm4) 
  (ceva-set-st0-bit cpu 11 (if (= (logand (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids)) (ash 1 imm4)) 0) 1 0)))

(defceva tstb_2 (:asm register imm4) 
  (ceva-set-st0-bit cpu 11 (if (= (logand (ceva-read-reg5 cpu register) (ash 1 imm4)) 0) 1 0)))

(defceva tstb_3 (:asm register imm4) 
  (ceva-set-st0-bit cpu 11 (if (= (logand (ceva-read-reg5 cpu (logior 16 register)) (ash 1 imm4)) 0) 1 0)))

(defceva tstb_4 (:asm imm4) 
  (ceva-set-st0-bit cpu 11 (if (= (logand (ceva-read-reg5 cpu 25) (ash 1 imm4)) 0) 1 0)))

(defceva tstb_5 (:asm register imm4) 
  (ceva-set-st0-bit cpu 11 (if (= (logand (ceva-read-reg5 cpu (logior 26 register)) (ash 1 imm4)) 0) 1 0)))

(defceva tstb_6 (:asm register imm4) 
  (ceva-set-st0-bit cpu 11 (if (= (logand (ceva-read-reg5 cpu (logior 28 register)) (ash 1 imm4)) 0) 1 0)))

(defceva tstb_r6 (:asm imm4) 
  (ceva-set-st0-bit cpu 11 (if (= (logand (aref (ceva-r cpu) 6) (ash 1 imm4)) 0) 1 0)))

(defceva tstb_7 (:asm sttmod word2) 
  (ceva-set-st0-bit cpu 11 (if (= (logand (ceva-read-sttmod cpu sttmod) word2) 0) 1 0)))

(defceva exp (:asm bx) 
  (progn (setf (ceva-sv cpu) (ceva-exp40 (ceva-get-ab cpu bx))) (ceva-set-st0-bit cpu 8 0)))

(defceva exp_1 (:asm bx ax) 
  (let ((sv (ceva-exp40 (ceva-get-ab cpu bx)))) (setf (ceva-sv cpu) sv) (ceva-set-st0-bit cpu 8 0) (ceva-sat-and-set-ax cpu ax (ceva-sext16-40 sv))))

(defceva exp_2 (:asm rn stepzids) 
  (progn (setf (ceva-sv cpu) (ceva-exp40 (ceva-sext32-40 (ash (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids)) 16)))) (ceva-set-st0-bit cpu 8 0)))

(defceva exp_3 (:asm rn stepzids ax) 
  (let ((sv (ceva-exp40 (ceva-sext32-40 (ash (ceva-dmem-read cpu (ceva-rn-step cpu rn stepzids)) 16))))) (setf (ceva-sv cpu) sv) (ceva-set-st0-bit cpu 8 0) (ceva-sat-and-set-ax cpu ax (ceva-sext16-40 sv))))

(defceva exp_4 (:asm register) 
  (progn (setf (ceva-sv cpu) (ceva-exp40 (ceva-read-exp-reg5 cpu register))) (ceva-set-st0-bit cpu 8 0)))

(defceva exp_5 (:asm register ax) 
  (let ((sv (ceva-exp40 (ceva-read-exp-reg5 cpu register)))) (setf (ceva-sv cpu) sv) (ceva-set-st0-bit cpu 8 0) (ceva-sat-and-set-ax cpu ax (ceva-sext16-40 sv))))

(defceva exp_r6 (:asm) 
  (progn (setf (ceva-sv cpu) (ceva-exp40 (ceva-sext32-40 (ash (aref (ceva-r cpu) 6) 16)))) (ceva-set-st0-bit cpu 8 0)))

(defceva exp_r6_1 (:asm ax) 
  (let ((sv (ceva-exp40 (ceva-sext32-40 (ash (aref (ceva-r cpu) 6) 16))))) (setf (ceva-sv cpu) sv) (ceva-set-st0-bit cpu 8 0) (ceva-sat-and-set-ax cpu ax (ceva-sext16-40 sv))))

(defceva lim (:asm ax ax1) 
  (let ((v (ceva-sat40 cpu (ceva-get-ax cpu ax)))) (ceva-set-acc-flags cpu v) (ceva-set-ax cpu ax1 v)))

(defceva divs (:asm memimm8 ax) 
  (ceva-do-divs cpu (ceva-read-memimm8 cpu memimm8) ax))

(defceva cmp (:asm ax bx) 
  (ceva-set-acc-flags cpu (ceva-addsub40 cpu (ceva-get-ab cpu bx) (ceva-get-ax cpu ax) 1)))

(defceva cmp_b0_b1 (:asm) 
  (ceva-set-acc-flags cpu (ceva-addsub40 cpu (ceva-b1 cpu) (ceva-b0 cpu) 1)))

(defceva cmp_b1_b0 (:asm) 
  (ceva-set-acc-flags cpu (ceva-addsub40 cpu (ceva-b0 cpu) (ceva-b1 cpu) 1)))

(defceva cmp_1 (:asm bx ax) 
  (ceva-set-acc-flags cpu (ceva-addsub40 cpu (ceva-get-ax cpu ax) (ceva-get-ab cpu bx) 1)))

(defceva cmp_p1_to (:asm ax) 
  (ceva-set-acc-flags cpu (ceva-addsub40 cpu (ceva-get-ax cpu ax) (ceva-product-bus40 cpu 1) 1)))

;;;; sat.lisp - AArch32 saturation, parallel add and subtract, and the packing and selecting instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; As int.lisp. SignedSatQ and UnsignedSatQ (the Sail's, Arm ARM J1.1.3)
;;;; clamp an exact integer and say whether they clamped; a clamp sets Q,
;;;; which nothing clears but an MSR. The parallel instructions work on two
;;;; halfwords or four bytes, lane 0 the least significant: the plain ones
;;;; set the GE flags (one for each byte; a halfword lane sets two), the Q
;;;; and UQ ones saturate, the SH and UH ones halve. ASX adds the high lane
;;;; of Rn and the low lane of Rm and subtracts the low lane of Rn and the
;;;; high lane of Rm; SAX the other way.

(in-package :isa.a32)

;; SSAT and USAT saturate to a width the encoding gives, which the core's
;; SATS and SATU (constant widths) cannot: the bounds are formed here (a
;; candidate, README.md)
(defmacro sat-signed (w x)
  (let ((n (gensym "N")))
    `(let ((,n ,w)) (saturate (- (ash 1 (- ,n 1))) (- (ash 1 (- ,n 1)) 1) ,x))))
(defmacro sat-unsigned (w x)
  (let ((n (gensym "N")))
    `(let ((,n ,w)) (saturate 0 (- (ash 1 ,n) 1) ,x))))

;;; ---- the execute functions ---------------------------------------------------------

;; SSAT, USAT ([instrs32] SSAT_Op_A, USAT_Op_A): Rn shifted (LSL or ASR,
;; DecodeImmShift(sh:'0', imm5)), read signed, saturated to SAT bits
(defmacro ssat-op (d n sat shift-type shift-amount &key unsigned)
  (let ((x (gensym "X")) (v (gensym "V")))
    `(let* ((,x (sext 32 (shift-value (r ,n) ,shift-type ,shift-amount (reg-field cpsr c))))
            (,v ,(if unsigned `(sat-unsigned ,sat ,x) `(sat-signed ,sat ,x))))
       (set-r ,d (wrap 32 ,v))
       (when (/= ,v ,x) (set-reg-field cpsr q 1)))))

;; SSAT16, USAT16 ([instrs32] SSAT16_Op_A, USAT16_Op_A): each halfword
(defmacro ssat16-op (d n sat &key unsigned)
  (let ((lo (gensym "LO")) (hi (gensym "HI")) (slo (gensym "SLO")) (shi (gensym "SHI")))
    `(let* ((,lo (sext 16 (r ,n))) (,hi (sext 16 (ash (r ,n) -16)))
            (,slo ,(if unsigned `(sat-unsigned ,sat ,lo) `(sat-signed ,sat ,lo)))
            (,shi ,(if unsigned `(sat-unsigned ,sat ,hi) `(sat-signed ,sat ,hi))))
       (set-r ,d (logior (ash (wrap 16 ,shi) 16) (wrap 16 ,slo)))
       (when (or (/= ,slo ,lo) (/= ,shi ,hi)) (set-reg-field cpsr q 1)))))

;; QADD, QSUB, QDADD, QDSUB ([instrs32] QADD_Op_A ...): Rm plus or minus
;; Rn (doubled, saturated, for QDADD and QDSUB), saturated to 32 bits
(defmacro qadd-op (d m n &key sub double)
  (let ((b (gensym "B")) (v (gensym "V")) (x (gensym "X")))
    `(let* ((,b ,(if double `(sats 32 (* 2 (sext 32 (r ,n)))) `(sext 32 (r ,n))))
            (,x (,(if sub '- '+) (sext 32 (r ,m)) ,b))
            (,v (sats 32 ,x)))
       (set-r ,d (wrap 32 ,v))
       (when (or (/= ,v ,x) ,@(when double `((= (sats-p 32 (* 2 (sext 32 (r ,n)))) 1))))
         (set-reg-field cpsr q 1)))))

;; the parallel instructions ([instrs32] SADD16_Op_A ... UHSUB8_Op_A): lane
;; I of Rn and Rm (W bits), read signed or not; OPS the operation of each
;; lane (+ or -) and the lane of Rm it takes (ASX and SAX cross them); MODE
;; :ge the wrapped result and GE, :sat the saturated result, :halve the
;; result halved
(defmacro parallel-op (d n m w signed ops mode)
  (let* ((count (length ops))
         (rn (gensym "N")) (rm (gensym "M"))
         (vals (loop for i below count collect (gensym "L"))))
    (flet ((lane (x i) (if signed `(sext ,w (bit-field ,x ,(* i w) ,w)) `(bit-field ,x ,(* i w) ,w))))
      `(let* ((,rn (r ,n)) (,rm (r ,m))
              ,@(loop for (op from) in ops for i from 0 for v in vals
                      collect `(,v (,op ,(lane rn i) ,(lane rm from)))))
         (set-r ,d (logior ,@(loop for (op) in ops for v in vals for i from 0
                                   collect `(ash (wrap ,w ,(ecase mode
                                                             (:ge v)
                                                             ;; an unsigned sum is never below 0
                                                             (:sat (cond (signed `(sats ,w ,v))
                                                                         ((eq op '+) `(if (> ,v ,(ones w)) ,(ones w) ,v))
                                                                         (t `(satu ,w ,v))))
                                                             (:halve `(ash ,v -1))))
                                                 ,(* i w)))))
         ,@(when (eq mode :ge)
             `((set-reg-field cpsr ge
                 (logior ,@(loop for (op) in ops for v in vals for i from 0
                                 collect (let ((test (cond (signed `(>= ,v 0))
                                                           ((eq op '+) `(>= ,v ,(ash 1 w)))
                                                           (t `(>= ,v 0)))))
                                           (if (= w 16)
                                               `(if ,test ,(ash 3 (* 2 i)) 0)
                                               `(if ,test ,(ash 1 i) 0))))))))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *parallel-ops*
    '((add16 16 ((+ 0) (+ 1))) (asx 16 ((- 1) (+ 0))) (sax 16 ((+ 1) (- 0))) (sub16 16 ((- 0) (- 1)))
      (add8 8 ((+ 0) (+ 1) (+ 2) (+ 3))) (sub8 8 ((- 0) (- 1) (- 2) (- 3)))))
  (defparameter *parallel-kinds*
    '((s t :ge) (q t :sat) (sh t :halve) (u nil :ge) (uq nil :sat) (uh nil :halve))))

;; the 36 parallel instructions of one encoding suffix (A1 or T1)
(defmacro def-parallel (definer suffix)
  `(progn
     ,@(loop for (prefix signed mode) in *parallel-kinds*
             append (loop for (op w ops) in *parallel-ops*
                          collect `(,definer ,(intern (format nil "~A~A-~A" prefix op suffix) :isa.a32)
                                     (unless-pc (rd rn rm) (parallel-op rd rn rm ,w ,signed ,ops ,mode)))))))

;; SEL ([instrs32] SEL_Op_A): each byte of Rn where its GE flag is set, else of Rm
(defmacro sel-op (d n m)
  `(set-r ,d (logior ,@(loop for i below 4
                             collect `(if (= (bit-at (reg-field cpsr ge) ,i) 1)
                                          (logand (r ,n) ,(ash 255 (* 8 i)))
                                          (logand (r ,m) ,(ash 255 (* 8 i))))))))

;; USAD8, USADA8 ([instrs32] USAD8_Op_A, USADA8_Op_A): the sum of the bytes'
;; absolute differences, plus Ra
(defmacro usad8-op (d n m a)
  `(set-r ,d (wrap 32 (+ ,(if a `(r ,a) 0)
                         ,@(loop for i below 4
                                 collect `(absdiff 8 (bit-field (r ,n) ,(* 8 i) 8) (bit-field (r ,m) ,(* 8 i) 8)))))))

;; PKHBT, PKHTB ([instrs32] PKH_Op_A): Rm shifted (LSL for BT, ASR for TB);
;; BT keeps Rn's low half and the shifted value's high half, TB the other way
(defmacro pkh-op (d n m tbform amount)
  (let ((op2 (gensym "OP2")))
    `(let ((,op2 (shift-value (r ,m) (if (= ,tbform 1) 2 0) ,amount (reg-field cpsr c))))
       (set-r ,d (if (= ,tbform 1)
                     (logior (logand (r ,n) #xFFFF0000) (logand ,op2 #xFFFF))
                     (logior (logand ,op2 #xFFFF0000) (logand (r ,n) #xFFFF)))))))

;;; ---- A32 ------------------------------------------------------------------------------
;; sh 1 is ASR, its imm5 0 by 32
(defa32 ssat-a1 (unless-pc (rd rn)
                  (ssat-op rd rn (+ sat-imm 1) (if (= sh 1) 2 0) (imm-shift-amount (* 2 sh) imm5))))
(defa32 usat-a1 (unless-pc (rd rn)
                  (ssat-op rd rn sat-imm (if (= sh 1) 2 0) (imm-shift-amount (* 2 sh) imm5) :unsigned t)))
(defa32 ssat16-a1 (unless-pc (rd rn) (ssat16-op rd rn (+ sat-imm 1))))
(defa32 usat16-a1 (unless-pc (rd rn) (ssat16-op rd rn sat-imm :unsigned t)))
(defa32 qadd-a1 (unless-pc (rd rn rm) (qadd-op rd rm rn)))
(defa32 qsub-a1 (unless-pc (rd rn rm) (qadd-op rd rm rn :sub t)))
(defa32 qdadd-a1 (unless-pc (rd rn rm) (qadd-op rd rm rn :double t)))
(defa32 qdsub-a1 (unless-pc (rd rn rm) (qadd-op rd rm rn :sub t :double t)))
(def-parallel defa32 "A1")
(defa32 sel-a1 (unless-pc (rd rn rm) (sel-op rd rn rm)))
(defa32 usad8-a1 (unless-pc (rd rn rm) (usad8-op rd rn rm nil)))
;; Ra 1111 is USAD8's encoding, taken first
(defa32 usada8-a1 (unless-pc (rd rn rm) (usad8-op rd rn rm ra)))
;; tb 1 is ASR, its imm5 0 by 32
(defa32 pkh-a1 (unless-pc (rd rn rm) (pkh-op rd rn rm tb (imm-shift-amount (* 2 tb) imm5))))

;;;; exec.lisp - STM8 5-page definsn definitions, decoder, executor, effective-address evaluator, step, run, start, and reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.stm8)

;;; ---- Effective Address & Shared Execution Helpers ----------------------------------------------

(defun stm8-ea (cpu page hi)
  "Compute 24-bit effective address for PREFIX PAGE and high nibble HI (#x1, #xB..#xF)."
  (declare (type stm8-cpu cpu) (type u8 page hi))
  (cond
    ((= hi #x1) (logand (+ (the u32 (stm8-cpu-sp cpu)) (stm8-fetch8 cpu)) #xFFFFFF))
    ((= page 0)
     (case hi
       (#xB (stm8-fetch8 cpu))
       (#xC (stm8-fetch16 cpu))
       (#xD (logand (+ (the u32 (stm8-cpu-x cpu)) (stm8-fetch16 cpu)) #xFFFFFF))
       (#xE (logand (+ (the u32 (stm8-cpu-x cpu)) (stm8-fetch8 cpu)) #xFFFFFF))
       (t   (the u32 (stm8-cpu-x cpu)))))
    ((= page #x90)
     (case hi
       (#xB (stm8-fetch8 cpu))
       (#xC (stm8-fetch16 cpu))
       (#xD (logand (+ (the u32 (stm8-cpu-y cpu)) (stm8-fetch16 cpu)) #xFFFFFF))
       (#xE (logand (+ (the u32 (stm8-cpu-y cpu)) (stm8-fetch8 cpu)) #xFFFFFF))
       (t   (the u32 (stm8-cpu-y cpu)))))
    ((= page #x91)
     (let ((ptr (stm8-rd16 (stm8-fetch8 cpu))))
       (declare (type u16 ptr))
       (if (= hi #xD) (logand (+ (the u32 ptr) (the u32 (stm8-cpu-y cpu))) #xFFFFFF) ptr)))
    ((= page #x92)
     (let ((ptr (stm8-rd16 (stm8-fetch8 cpu))))
       (declare (type u16 ptr))
       (if (= hi #xD) (logand (+ (the u32 ptr) (the u32 (stm8-cpu-x cpu))) #xFFFFFF) ptr)))
    ((= page #x72)
     (let ((ptr (stm8-rd16 (stm8-fetch16 cpu))))
       (declare (type u16 ptr))
       (if (= hi #xD) (logand (+ (the u32 ptr) (the u32 (stm8-cpu-x cpu))) #xFFFFFF) ptr)))
    (t 0)))

(defun stm8-exec-alu-val (cpu op val)
  "Apply STM8 low-nibble ALU op OP (#x0..#xB) with 8-bit VAL onto A."
  (declare (type stm8-cpu cpu) (type u8 op val))
  (let ((a (stm8-cpu-a cpu)))
    (declare (type u8 a))
    (case op
      (#x0 (setf (stm8-cpu-a cpu) (stm8-sub8 cpu a val 0)))
      (#x1 (stm8-sub8 cpu a val 0))
      (#x2 (setf (stm8-cpu-a cpu) (stm8-sub8 cpu a val (if (/= (logand (stm8-cpu-cc cpu) +cc-c+) 0) 1 0))))
      (#x4 (let ((r (logand a val))) (declare (type u8 r)) (stm8-set-cc-nz cpu r 0) (setf (stm8-cpu-a cpu) r)))
      (#x5 (let ((r (logand a val))) (declare (type u8 r)) (stm8-set-cc-nz cpu r 0)))
      (#x6 (stm8-set-cc-nz cpu val 0) (setf (stm8-cpu-a cpu) val))
      (#x8 (let ((r (logxor a val))) (declare (type u8 r)) (stm8-set-cc-nz cpu r 0) (setf (stm8-cpu-a cpu) r)))
      (#x9 (setf (stm8-cpu-a cpu) (stm8-add8 cpu a val (if (/= (logand (stm8-cpu-cc cpu) +cc-c+) 0) 1 0) 1)))
      (#xA (let ((r (logior a val))) (declare (type u8 r)) (stm8-set-cc-nz cpu r 0) (setf (stm8-cpu-a cpu) r)))
      (#xB (setf (stm8-cpu-a cpu) (stm8-add8 cpu a val 0 1)))))
  0)

(defun stm8-call-ea (cpu ea)
  (declare (type stm8-cpu cpu) (type u32 ea))
  (stm8-push16 cpu (logand (stm8-cpu-pc cpu) #xFFFF))
  (setf (stm8-cpu-pc cpu) (logand (logior (logand (stm8-cpu-pc cpu) #xFF0000) ea) #xFFFFFF))
  0)

(defun stm8-exec-ea-matrix (cpu page hi lo)
  "Execute standard EA memory matrix op (hi in 1, B..F) for PAGE, HI, LO."
  (declare (type stm8-cpu cpu) (type u8 page hi lo))
  (let ((ea (stm8-ea cpu page hi)))
    (declare (type u32 ea))
    (case lo
      (#x7 (let ((v (stm8-cpu-a cpu))) (declare (type u8 v)) (stm8-set-cc-nz cpu v 0) (stm8-wr8 ea v)))
      (#xC (setf (stm8-cpu-pc cpu) (logand (logior (logand (stm8-cpu-pc cpu) #xFF0000) ea) #xFFFFFF)))
      (#xD (stm8-call-ea cpu ea))
      (#x3 (let* ((use-y (or (and (= page #x90) (< hi #xD))
                             (and (= page 0) (>= hi #xD))
                             (and (= page #x91) (= hi #xC))
                             (and (= page #x92) (= hi #xD))))
                  (regv (if use-y (stm8-cpu-y cpu) (stm8-cpu-x cpu))))
             (declare (type u16 regv))
             (stm8-subw cpu regv (if (and (= page #x92) (= hi #xD))
                                     (stm8-rd16 (stm8-rd16 (stm8-fetch16 cpu)))
                                     (stm8-rd16 ea)))))
      (#xE (let ((w (stm8-rd16 ea))
                 (dst-y (or (= page #x90) (= page #x91))))
             (declare (type u16 w))
             (stm8-set-cc-nz cpu w 1)
             (if dst-y (setf (stm8-cpu-y cpu) w) (setf (stm8-cpu-x cpu) w))))
      (#xF (let* ((src-y (or (and (= page #x92) (= hi #xD))
                             (and (= page 0) (>= hi #xD))
                             (and (= page #x90) (< hi #xD))
                             (and (= page #x72) (= hi #xD))))
                  (w (if src-y (stm8-cpu-y cpu) (stm8-cpu-x cpu))))
             (declare (type u16 w))
             (stm8-set-cc-nz cpu w 1)
             (stm8-wr16 ea w)))
      (t   (stm8-exec-alu-val cpu lo (stm8-rd8 ea)))))
  0)

(defun stm8-exec-mem-rmw (cpu ea lo)
  "Apply 8-bit RMW op LO to memory at 24-bit EA (writing back unless TNZ #xD)."
  (declare (type stm8-cpu cpu) (type u32 ea) (type u8 lo))
  (let ((nv (stm8-rmw8 cpu lo (stm8-rd8 ea))))
    (declare (type u8 nv))
    (when (/= lo #xD) (stm8-wr8 ea nv)))
  0)

;;; ---- Compile-Time Definsn Helpers --------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun stm8-bits16 (page op)
    (format nil "~8,'0B ~8,'0B" page op))

  (defun stm8-bits12-lo (page hi)
    (format nil "~8,'0B ~4,'0B lo:4" page hi)))

(defmacro defstm8 (page op name doc &body body)
  `(definsn stm8 ,name ,(stm8-bits16 page op)
     (:doc ,doc)
     ,@body
     0))

(defmacro defstm8-row (page hi name doc &body body)
  `(definsn stm8 ,name ,(stm8-bits12-lo page hi)
     (:doc ,doc)
     ,@body
     0))

;;; ---- Row 2: Conditional & Unconditional Relative Branches --------------------------------------

(definsn stm8 jr-base "00000000 0010 cc:4"
  (:asm "jr" cc)
  (:doc "Relative conditional branch (base page 20h..2Fh)")
  (let ((off (stm8-sign8 (stm8-fetch8 cpu))))
    (declare (type (signed-byte 64) off))
    (when (stm8-cond-p 0 (logior #x20 cc) (stm8-cpu-cc cpu))
      (setf (stm8-cpu-pc cpu) (logand (+ (the (signed-byte 64) (stm8-cpu-pc cpu)) off) #xFFFFFF))))
  0)

(definsn stm8 jr-90 "10010000 0010 cc:4"
  (:asm "jr90" cc)
  (:doc "Relative conditional branch (0x90 page: JRNH/JRH/JRNM/JRM/JRIL/JRIH)")
  (let ((off (stm8-sign8 (stm8-fetch8 cpu))))
    (declare (type (signed-byte 64) off))
    (when (stm8-cond-p #x90 (logior #x20 cc) (stm8-cpu-cc cpu))
      (setf (stm8-cpu-pc cpu) (logand (+ (the (signed-byte 64) (stm8-cpu-pc cpu)) off) #xFFFFFF))))
  0)

;;; ---- Prefixed Bit Operations (72 0x/1x, 90 1x) -------------------------------------------------

(definsn stm8 btjt "01110010 0000 b:3 0"
  (:asm "btjt" b)
  (:doc "Bit test longmem and jump if true")
  (let* ((ea (stm8-fetch16 cpu))
         (off (stm8-sign8 (stm8-fetch8 cpu)))
         (val (stm8-rd8 ea))
         (bset (/= (logand val (ash 1 b)) 0)))
    (declare (type u32 ea) (type (signed-byte 64) off) (type u8 val))
    (stm8-set-cc-flag cpu +cc-c+ (if bset 1 0))
    (when bset
      (setf (stm8-cpu-pc cpu) (logand (+ (the (signed-byte 64) (stm8-cpu-pc cpu)) off) #xFFFFFF))))
  0)

(definsn stm8 btjf "01110010 0000 b:3 1"
  (:asm "btjf" b)
  (:doc "Bit test longmem and jump if false")
  (let* ((ea (stm8-fetch16 cpu))
         (off (stm8-sign8 (stm8-fetch8 cpu)))
         (val (stm8-rd8 ea))
         (bset (/= (logand val (ash 1 b)) 0)))
    (declare (type u32 ea) (type (signed-byte 64) off) (type u8 val))
    (stm8-set-cc-flag cpu +cc-c+ (if bset 1 0))
    (when (not bset)
      (setf (stm8-cpu-pc cpu) (logand (+ (the (signed-byte 64) (stm8-cpu-pc cpu)) off) #xFFFFFF))))
  0)

(definsn stm8 bset "01110010 0001 b:3 0"
  (:asm "bset" b)
  (:doc "Set bit B of longmem")
  (let* ((ea (stm8-fetch16 cpu))
         (mask (ash 1 b))
         (val (stm8-rd8 ea)))
    (declare (type u32 ea) (type u8 mask val))
    (stm8-wr8 ea (logior val mask)))
  0)

(definsn stm8 bres "01110010 0001 b:3 1"
  (:asm "bres" b)
  (:doc "Reset bit B of longmem")
  (let* ((ea (stm8-fetch16 cpu))
         (mask (ash 1 b))
         (val (stm8-rd8 ea)))
    (declare (type u32 ea) (type u8 mask val))
    (stm8-wr8 ea (logand val (logxor #xFF mask))))
  0)

(definsn stm8 bcpl "10010000 0001 b:3 0"
  (:asm "bcpl" b)
  (:doc "Complement bit B of longmem")
  (let* ((ea (stm8-fetch16 cpu))
         (mask (ash 1 b))
         (val (stm8-rd8 ea)))
    (declare (type u32 ea) (type u8 mask val))
    (stm8-wr8 ea (logxor val mask)))
  0)

(definsn stm8 bccm "10010000 0001 b:3 1"
  (:asm "bccm" b)
  (:doc "Copy carry flag into bit B of longmem")
  (let* ((ea (stm8-fetch16 cpu))
         (mask (ash 1 b))
         (val (stm8-rd8 ea)))
    (declare (type u32 ea) (type u8 mask val))
    (if (/= (logand (stm8-cpu-cc cpu) +cc-c+) 0)
        (stm8-wr8 ea (logior val mask))
        (stm8-wr8 ea (logand val (logxor #xFF mask)))))
  0)

;;; ---- Special Non-RMW Instructions in Rows 0, 3..7 ----------------------------------------------

(defstm8 #x00 #x01 rrwa-x "RRWA X, A"
  (let* ((v (stm8-cpu-x cpu))
         (nv (logior (ash (the u16 (stm8-cpu-a cpu)) 8) (ash v -8)))
         (na (logand v #xFF)))
    (declare (type u16 v nv) (type u8 na))
    (setf (stm8-cpu-x cpu) nv (stm8-cpu-a cpu) na)
    (stm8-set-cc-nz cpu nv 1)))

(defstm8 #x90 #x01 rrwa-y "RRWA Y, A"
  (let* ((v (stm8-cpu-y cpu))
         (nv (logior (ash (the u16 (stm8-cpu-a cpu)) 8) (ash v -8)))
         (na (logand v #xFF)))
    (declare (type u16 v nv) (type u8 na))
    (setf (stm8-cpu-y cpu) nv (stm8-cpu-a cpu) na)
    (stm8-set-cc-nz cpu nv 1)))

(defstm8 #x00 #x02 rlwa-x "RLWA X, A"
  (let* ((v (stm8-cpu-x cpu))
         (nv (logior (ash (logand v #xFF) 8) (the u16 (stm8-cpu-a cpu))))
         (na (logand (ash v -8) #xFF)))
    (declare (type u16 v nv) (type u8 na))
    (setf (stm8-cpu-x cpu) nv (stm8-cpu-a cpu) na)
    (stm8-set-cc-nz cpu nv 1)))

(defstm8 #x90 #x02 rlwa-y "RLWA Y, A"
  (let* ((v (stm8-cpu-y cpu))
         (nv (logior (ash (logand v #xFF) 8) (the u16 (stm8-cpu-a cpu))))
         (na (logand (ash v -8) #xFF)))
    (declare (type u16 v nv) (type u8 na))
    (setf (stm8-cpu-y cpu) nv (stm8-cpu-a cpu) na)
    (stm8-set-cc-nz cpu nv 1)))

(defstm8 #x00 #x31 exg-a-mem "EXG A, longmem"
  (let* ((ea (stm8-fetch16 cpu)) (t8 (stm8-cpu-a cpu)))
    (declare (type u32 ea) (type u8 t8))
    (setf (stm8-cpu-a cpu) (stm8-rd8 ea))
    (stm8-wr8 ea t8)))

(defstm8 #x00 #x32 pop-mem "POP longmem"
  (let ((ea (stm8-fetch16 cpu)))
    (declare (type u32 ea))
    (stm8-wr8 ea (stm8-pop8 cpu))))

(defstm8 #x00 #x35 mov-mem-imm "MOV longmem, #imm8"
  (let* ((b (stm8-fetch8 cpu)) (ea (stm8-fetch16 cpu)))
    (declare (type u8 b) (type u32 ea))
    (stm8-wr8 ea b)))

(defstm8 #x00 #x3B push-mem "PUSH longmem"
  (stm8-push8 cpu (stm8-rd8 (stm8-fetch16 cpu))))

(defstm8 #x00 #x41 exg-a-xl "EXG A, XL"
  (let ((a (stm8-cpu-a cpu)) (xl (logand (stm8-cpu-x cpu) #xFF)))
    (declare (type u8 a xl))
    (setf (stm8-cpu-a cpu) xl
          (stm8-cpu-x cpu) (logior (logand (stm8-cpu-x cpu) #xFF00) a))))

(defstm8 #x00 #x42 mul-x "MUL X, A"
  (let ((p (* (logand (stm8-cpu-x cpu) #xFF) (the u16 (stm8-cpu-a cpu)))))
    (declare (type u16 p))
    (setf (stm8-cpu-x cpu) p)
    (stm8-set-cc-flag cpu +cc-h+ 0)
    (stm8-set-cc-flag cpu +cc-c+ 0)))

(defstm8 #x90 #x42 mul-y "MUL Y, A"
  (let ((p (* (logand (stm8-cpu-y cpu) #xFF) (the u16 (stm8-cpu-a cpu)))))
    (declare (type u16 p))
    (setf (stm8-cpu-y cpu) p)
    (stm8-set-cc-flag cpu +cc-h+ 0)
    (stm8-set-cc-flag cpu +cc-c+ 0)))

(defstm8 #x00 #x45 mov-sm-sm "MOV shortmem, shortmem"
  (let* ((s (stm8-fetch8 cpu)) (d (stm8-fetch8 cpu)))
    (declare (type u32 s d))
    (stm8-wr8 d (stm8-rd8 s))))

(defstm8 #x00 #x4B push-imm "PUSH #imm8"
  (stm8-push8 cpu (stm8-fetch8 cpu)))

(defstm8 #x00 #x51 exgw-xy "EXGW X, Y"
  (let ((x (stm8-cpu-x cpu)) (y (stm8-cpu-y cpu)))
    (declare (type u16 x y))
    (setf (stm8-cpu-x cpu) y (stm8-cpu-y cpu) x)))

(defstm8 #x00 #x52 subw-sp "SUBW SP, #imm8"
  (setf (stm8-cpu-sp cpu) (logand (- (the u32 (stm8-cpu-sp cpu)) (stm8-fetch8 cpu)) #xFFFF)))

(defstm8 #x00 #x55 mov-lm-lm "MOV longmem, longmem"
  (let* ((s (stm8-fetch16 cpu)) (d (stm8-fetch16 cpu)))
    (declare (type u32 s d))
    (stm8-wr8 d (stm8-rd8 s))))

(defstm8 #x00 #x5B addw-sp "ADDW SP, #imm8"
  (setf (stm8-cpu-sp cpu) (logand (+ (the u32 (stm8-cpu-sp cpu)) (stm8-fetch8 cpu)) #xFFFF)))

(defstm8 #x00 #x61 exg-a-yl "EXG A, YL"
  (let ((a (stm8-cpu-a cpu)) (yl (logand (stm8-cpu-y cpu) #xFF)))
    (declare (type u8 a yl))
    (setf (stm8-cpu-a cpu) yl
          (stm8-cpu-y cpu) (logior (logand (stm8-cpu-y cpu) #xFF00) a))))

(defstm8 #x00 #x62 div-x "DIV X, A"
  (let ((d (stm8-cpu-a cpu)) (n (stm8-cpu-x cpu)))
    (declare (type u8 d) (type u16 n))
    (if (= d 0)
        (progn (setf (stm8-cpu-x cpu) #xFFFF)
               (stm8-set-cc-flag cpu +cc-c+ 1)
               (stm8-set-cc-flag cpu +cc-v+ 0)
               (stm8-set-cc-flag cpu +cc-h+ 0))
        (let ((q (truncate n d)) (r (rem n d)))
          (declare (type u16 q) (type u8 r))
          (setf (stm8-cpu-x cpu) q (stm8-cpu-a cpu) r)
          (stm8-set-cc-nz cpu q 1)
          (stm8-set-cc-flag cpu +cc-c+ 0)
          (stm8-set-cc-flag cpu +cc-v+ 0)
          (stm8-set-cc-flag cpu +cc-h+ 0)))))

(defstm8 #x90 #x62 div-y "DIV Y, A"
  (let ((d (stm8-cpu-a cpu)) (n (stm8-cpu-y cpu)))
    (declare (type u8 d) (type u16 n))
    (if (= d 0)
        (progn (setf (stm8-cpu-y cpu) #xFFFF)
               (stm8-set-cc-flag cpu +cc-c+ 1)
               (stm8-set-cc-flag cpu +cc-v+ 0)
               (stm8-set-cc-flag cpu +cc-h+ 0))
        (let ((q (truncate n d)) (r (rem n d)))
          (declare (type u16 q) (type u8 r))
          (setf (stm8-cpu-y cpu) q (stm8-cpu-a cpu) r)
          (stm8-set-cc-nz cpu q 1)
          (stm8-set-cc-flag cpu +cc-c+ 0)
          (stm8-set-cc-flag cpu +cc-v+ 0)
          (stm8-set-cc-flag cpu +cc-h+ 0)))))

(defstm8 #x00 #x65 divw-xy "DIVW X, Y"
  (let ((x (stm8-cpu-x cpu)) (y (stm8-cpu-y cpu)))
    (declare (type u16 x y))
    (if (= y 0)
        (progn (setf (stm8-cpu-x cpu) #xFFFF) (stm8-set-cc-flag cpu +cc-c+ 1))
        (let ((q (truncate x y)) (r (rem x y)))
          (declare (type u16 q r))
          (setf (stm8-cpu-x cpu) q (stm8-cpu-y cpu) r)
          (stm8-set-cc-nz cpu q 1)
          (stm8-set-cc-flag cpu +cc-c+ 0)
          (stm8-set-cc-flag cpu +cc-v+ 0)
          (stm8-set-cc-flag cpu +cc-h+ 0)))))

(defstm8 #x00 #x6B ld-sp-a "LD (off8, SP), A"
  (let ((ea (stm8-ea cpu 0 1)) (v (stm8-cpu-a cpu)))
    (declare (type u32 ea) (type u8 v))
    (stm8-set-cc-nz cpu v 0)
    (stm8-wr8 ea v)))

(defstm8 #x00 #x7B ld-a-sp "LD A, (off8, SP)"
  (let ((v (stm8-rd8 (stm8-ea cpu 0 1))))
    (declare (type u8 v))
    (stm8-set-cc-nz cpu v 0)
    (setf (stm8-cpu-a cpu) v)))

;;; ---- RMW Rows (8-bit A, 16-bit X/Y, and Memory RMW) --------------------------------------------

(defstm8-row #x00 #x0 rmw-sp      "8-bit RMW (off8, SP)"       (stm8-exec-mem-rmw cpu (logand (+ (the u32 (stm8-cpu-sp cpu)) (stm8-fetch8 cpu)) #xFFFFFF) lo))
(defstm8-row #x00 #x3 rmw-sm      "8-bit RMW shortmem"         (stm8-exec-mem-rmw cpu (stm8-fetch8 cpu) lo))
(defstm8-row #x00 #x4 rmw-a       "8-bit RMW A"                (setf (stm8-cpu-a cpu) (stm8-rmw8 cpu lo (stm8-cpu-a cpu))))
(defstm8-row #x00 #x5 rmw-x       "16-bit RMW X"               (setf (stm8-cpu-x cpu) (stm8-rmw16 cpu lo (stm8-cpu-x cpu))))
(defstm8-row #x00 #x6 rmw-offx    "8-bit RMW (off8, X)"        (stm8-exec-mem-rmw cpu (logand (+ (the u32 (stm8-cpu-x cpu)) (stm8-fetch8 cpu)) #xFFFFFF) lo))
(defstm8-row #x00 #x7 rmw-ix      "8-bit RMW (X)"              (stm8-exec-mem-rmw cpu (stm8-cpu-x cpu) lo))

(defstm8-row #x90 #x4 rmw-longy   "8-bit RMW (off16, Y)"       (stm8-exec-mem-rmw cpu (logand (+ (the u32 (stm8-cpu-y cpu)) (stm8-fetch16 cpu)) #xFFFFFF) lo))
(defstm8-row #x90 #x5 rmw-y       "16-bit RMW Y"               (setf (stm8-cpu-y cpu) (stm8-rmw16 cpu lo (stm8-cpu-y cpu))))
(defstm8-row #x90 #x6 rmw-offy    "8-bit RMW (off8, Y)"        (stm8-exec-mem-rmw cpu (logand (+ (the u32 (stm8-cpu-y cpu)) (stm8-fetch8 cpu)) #xFFFFFF) lo))
(defstm8-row #x90 #x7 rmw-iy      "8-bit RMW (Y)"              (stm8-exec-mem-rmw cpu (stm8-cpu-y cpu) lo))

(defstm8-row #x91 #x6 rmw-ptry    "8-bit RMW ([shortptr], Y)"  (stm8-exec-mem-rmw cpu (logand (+ (the u32 (stm8-rd16 (stm8-fetch8 cpu))) (the u32 (stm8-cpu-y cpu))) #xFFFFFF) lo))
(defstm8-row #x91 #x7 rmw-ptry-7  "8-bit RMW ([shortptr], Y)"  (stm8-exec-mem-rmw cpu (logand (+ (the u32 (stm8-rd16 (stm8-fetch8 cpu))) (the u32 (stm8-cpu-y cpu))) #xFFFFFF) lo))

(defstm8-row #x92 #x3 rmw-ptr     "8-bit RMW [shortptr]"       (stm8-exec-mem-rmw cpu (stm8-rd16 (stm8-fetch8 cpu)) lo))
(defstm8-row #x92 #x6 rmw-ptrx    "8-bit RMW ([shortptr], X)"  (stm8-exec-mem-rmw cpu (logand (+ (the u32 (stm8-rd16 (stm8-fetch8 cpu))) (the u32 (stm8-cpu-x cpu))) #xFFFFFF) lo))

(defstm8-row #x72 #x3 rmw-lptr    "8-bit RMW [longptr]"        (stm8-exec-mem-rmw cpu (stm8-rd16 (stm8-fetch16 cpu)) lo))
(defstm8-row #x72 #x4 rmw-longx   "8-bit RMW (off16, X)"       (stm8-exec-mem-rmw cpu (logand (+ (the u32 (stm8-cpu-x cpu)) (stm8-fetch16 cpu)) #xFFFFFF) lo))
(defstm8-row #x72 #x5 rmw-lm      "8-bit RMW longmem"          (stm8-exec-mem-rmw cpu (stm8-fetch16 cpu) lo))
(defstm8-row #x72 #x6 rmw-lptrx   "8-bit RMW ([longptr], X)"   (stm8-exec-mem-rmw cpu (logand (+ (the u32 (stm8-rd16 (stm8-fetch16 cpu))) (the u32 (stm8-cpu-x cpu))) #xFFFFFF) lo))

;;; ---- Rows 8 & 9: Control, Stack & Register Transfers -------------------------------------------

(defstm8 #x00 #x80 iret    "IRET"
  (setf (stm8-cpu-cc cpu) (stm8-pop8 cpu)
        (stm8-cpu-a cpu)  (stm8-pop8 cpu)
        (stm8-cpu-x cpu)  (stm8-pop16 cpu)
        (stm8-cpu-y cpu)  (stm8-pop16 cpu)
        (stm8-cpu-pc cpu) (stm8-pop24 cpu)))
(defstm8 #x00 #x81 ret     "RET"      (setf (stm8-cpu-pc cpu) (logior (logand (stm8-cpu-pc cpu) #xFF0000) (stm8-pop16 cpu))))
(defstm8 #x00 #x82 int-ext "INT ext"  (setf (stm8-cpu-pc cpu) (stm8-fetch24 cpu)))
(defstm8 #x00 #x83 trap    "TRAP"     (setf (stm8-cpu-exc cpu) +exc-trap+))
(defstm8 #x00 #x84 pop-a   "POP A"    (setf (stm8-cpu-a cpu) (stm8-pop8 cpu)))
(defstm8 #x00 #x85 popw-x  "POPW X"   (setf (stm8-cpu-x cpu) (stm8-pop16 cpu)))
(defstm8 #x90 #x85 popw-y  "POPW Y"   (setf (stm8-cpu-y cpu) (stm8-pop16 cpu)))
(defstm8 #x00 #x86 pop-cc  "POP CC"   (setf (stm8-cpu-cc cpu) (stm8-pop8 cpu)))
(defstm8 #x00 #x87 retf    "RETF"     (setf (stm8-cpu-pc cpu) (stm8-pop24 cpu)))
(defstm8 #x00 #x88 push-a  "PUSH A"   (stm8-push8 cpu (stm8-cpu-a cpu)))
(defstm8 #x00 #x89 pushw-x "PUSHW X"  (stm8-push16 cpu (stm8-cpu-x cpu)))
(defstm8 #x90 #x89 pushw-y "PUSHW Y"  (stm8-push16 cpu (stm8-cpu-y cpu)))
(defstm8 #x00 #x8A push-cc "PUSH CC"  (stm8-push8 cpu (stm8-cpu-cc cpu)))
(defstm8 #x00 #x8B brk     "BREAK"    (setf (stm8-cpu-exc cpu) +exc-break+))
(defstm8 #x00 #x8C ccf     "CCF"      (stm8-set-cc-flag cpu +cc-c+ (if (= (logand (stm8-cpu-cc cpu) +cc-c+) 0) 1 0)))
(defstm8 #x00 #x8D callf   "CALLF ext"
  (let ((target (stm8-fetch24 cpu)))
    (declare (type u32 target))
    (stm8-push24 cpu (stm8-cpu-pc cpu))
    (setf (stm8-cpu-pc cpu) target)))
(defstm8 #x92 #x8D callf-ptr "CALLF [longptr.e]"
  (let ((target (stm8-rd24 (stm8-fetch16 cpu))))
    (declare (type u32 target))
    (stm8-push24 cpu (stm8-cpu-pc cpu))
    (setf (stm8-cpu-pc cpu) target)))
(defstm8 #x00 #x8E halt    "HALT"     (setf (stm8-cpu-exc cpu) +exc-halt+ (stm8-cpu-stop cpu) 1))
(defstm8 #x00 #x8F wfi     "WFI"      (setf (stm8-cpu-exc cpu) +exc-wfi+ (stm8-cpu-stop cpu) 1))

(defstm8 #x00 #x93 ldw-x-y  "LDW X, Y"  (setf (stm8-cpu-x cpu) (stm8-cpu-y cpu)))
(defstm8 #x90 #x93 ldw-y-x  "LDW Y, X"  (setf (stm8-cpu-y cpu) (stm8-cpu-x cpu)))
(defstm8 #x00 #x94 ldw-sp-x "LDW SP, X" (setf (stm8-cpu-sp cpu) (stm8-cpu-x cpu)))
(defstm8 #x90 #x94 ldw-sp-y "LDW SP, Y" (setf (stm8-cpu-sp cpu) (stm8-cpu-y cpu)))
(defstm8 #x00 #x95 ld-xh-a  "LD XH, A"  (setf (stm8-cpu-x cpu) (logior (ash (the u16 (stm8-cpu-a cpu)) 8) (logand (stm8-cpu-x cpu) #xFF))))
(defstm8 #x90 #x95 ld-yh-a  "LD YH, A"  (setf (stm8-cpu-y cpu) (logior (ash (the u16 (stm8-cpu-a cpu)) 8) (logand (stm8-cpu-y cpu) #xFF))))
(defstm8 #x00 #x96 ldw-x-sp "LDW X, SP" (setf (stm8-cpu-x cpu) (stm8-cpu-sp cpu)))
(defstm8 #x90 #x96 ldw-y-sp-r "LDW Y, SP" (setf (stm8-cpu-y cpu) (stm8-cpu-sp cpu)))
(defstm8 #x00 #x97 ld-xl-a  "LD XL, A"  (setf (stm8-cpu-x cpu) (logior (logand (stm8-cpu-x cpu) #xFF00) (the u16 (stm8-cpu-a cpu)))))
(defstm8 #x90 #x97 ld-yl-a  "LD YL, A"  (setf (stm8-cpu-y cpu) (logior (logand (stm8-cpu-y cpu) #xFF00) (the u16 (stm8-cpu-a cpu)))))
(defstm8 #x00 #x98 rcf      "RCF"       (stm8-set-cc-flag cpu +cc-c+ 0))
(defstm8 #x00 #x99 scf      "SCF"       (stm8-set-cc-flag cpu +cc-c+ 1))
(defstm8 #x00 #x9A rim      "RIM"       (stm8-set-cc-flag cpu +cc-i1+ 1) (stm8-set-cc-flag cpu +cc-i0+ 0))
(defstm8 #x00 #x9B sim      "SIM"       (stm8-set-cc-flag cpu +cc-i1+ 1) (stm8-set-cc-flag cpu +cc-i0+ 1))
(defstm8 #x00 #x9C rvf      "RVF"       (stm8-set-cc-flag cpu +cc-v+ 0))
(defstm8 #x00 #x9D nop      "NOP"       nil)
(defstm8 #x00 #x9E ld-a-xh  "LD A, XH"  (setf (stm8-cpu-a cpu) (logand (ash (stm8-cpu-x cpu) -8) #xFF)))
(defstm8 #x90 #x9E ld-a-yh  "LD A, YH"  (setf (stm8-cpu-a cpu) (logand (ash (stm8-cpu-y cpu) -8) #xFF)))
(defstm8 #x00 #x9F ld-a-xl  "LD A, XL"  (setf (stm8-cpu-a cpu) (logand (stm8-cpu-x cpu) #xFF)))
(defstm8 #x90 #x9F ld-a-yl  "LD A, YL"  (setf (stm8-cpu-a cpu) (logand (stm8-cpu-y cpu) #xFF)))

;;; ---- Special Matrix Overrides (0x72 ADDW/SUBW/CPW, 0x00 1x, 0xA, LDF) --------------------------

(defstm8 #x72 #xA2 subw-y-imm "SUBW Y, #imm16"      (setf (stm8-cpu-y cpu) (stm8-subw cpu (stm8-cpu-y cpu) (stm8-fetch16 cpu))))
(defstm8 #x72 #xA9 addw-y-imm "ADDW Y, #imm16"      (setf (stm8-cpu-y cpu) (stm8-addw cpu (stm8-cpu-y cpu) (stm8-fetch16 cpu))))
(defstm8 #x72 #xB0 subw-x-mem "SUBW X, longmem"     (setf (stm8-cpu-x cpu) (stm8-subw cpu (stm8-cpu-x cpu) (stm8-rd16 (stm8-fetch16 cpu)))))
(defstm8 #x72 #xB2 subw-y-mem "SUBW Y, longmem"     (setf (stm8-cpu-y cpu) (stm8-subw cpu (stm8-cpu-y cpu) (stm8-rd16 (stm8-fetch16 cpu)))))
(defstm8 #x72 #xB9 addw-y-mem "ADDW Y, longmem"     (setf (stm8-cpu-y cpu) (stm8-addw cpu (stm8-cpu-y cpu) (stm8-rd16 (stm8-fetch16 cpu)))))
(defstm8 #x72 #xBB addw-x-mem "ADDW X, longmem"     (setf (stm8-cpu-x cpu) (stm8-addw cpu (stm8-cpu-x cpu) (stm8-rd16 (stm8-fetch16 cpu)))))
(defstm8 #x72 #xF0 subw-x-sp  "SUBW X, (off8, SP)"  (setf (stm8-cpu-x cpu) (stm8-subw cpu (stm8-cpu-x cpu) (stm8-rd16 (logand (+ (stm8-cpu-sp cpu) (stm8-fetch8 cpu)) #xFFFFFF)))))
(defstm8 #x72 #xF2 subw-y-sp  "SUBW Y, (off8, SP)"  (setf (stm8-cpu-y cpu) (stm8-subw cpu (stm8-cpu-y cpu) (stm8-rd16 (logand (+ (stm8-cpu-sp cpu) (stm8-fetch8 cpu)) #xFFFFFF)))))
(defstm8 #x72 #xF9 addw-y-sp  "ADDW Y, (off8, SP)"  (setf (stm8-cpu-y cpu) (stm8-addw cpu (stm8-cpu-y cpu) (stm8-rd16 (logand (+ (stm8-cpu-sp cpu) (stm8-fetch8 cpu)) #xFFFFFF)))))
(defstm8 #x72 #xFB addw-x-sp  "ADDW X, (off8, SP)"  (setf (stm8-cpu-x cpu) (stm8-addw cpu (stm8-cpu-x cpu) (stm8-rd16 (logand (+ (stm8-cpu-sp cpu) (stm8-fetch8 cpu)) #xFFFFFF)))))
(defstm8 #x72 #xD3 cpw-y-ptrx "CPW Y, ([shortptr], X)"
  (let ((ea (logand (+ (the u32 (stm8-rd16 (stm8-fetch8 cpu))) (the u32 (stm8-cpu-x cpu))) #xFFFFFF)))
    (declare (type u32 ea))
    (stm8-subw cpu (stm8-cpu-y cpu) (stm8-rd16 ea))))

(defstm8 #x00 #x1C addw-x-imm "ADDW X, #imm16"      (setf (stm8-cpu-x cpu) (stm8-addw cpu (stm8-cpu-x cpu) (stm8-fetch16 cpu))))
(defstm8 #x00 #x1D subw-x-imm "SUBW X, #imm16"      (setf (stm8-cpu-x cpu) (stm8-subw cpu (stm8-cpu-x cpu) (stm8-fetch16 cpu))))
(defstm8 #x00 #x16 ldw-y-offsp "LDW Y, (off8, SP)"
  (let ((w (stm8-rd16 (stm8-ea cpu 0 1))))
    (declare (type u16 w))
    (stm8-set-cc-nz cpu w 1)
    (setf (stm8-cpu-y cpu) w)))
(defstm8 #x00 #x17 ldw-offsp-y "LDW (off8, SP), Y"
  (let ((ea (stm8-ea cpu 0 1)) (y (stm8-cpu-y cpu)))
    (declare (type u32 ea) (type u16 y))
    (stm8-set-cc-nz cpu y 1)
    (stm8-wr16 ea y)))

;; Immediate / special hi = #xA
(defstm8 #x00 #xA3 cpw-x-imm  "CPW X, #imm16"       (stm8-subw cpu (stm8-cpu-x cpu) (stm8-fetch16 cpu)))
(defstm8 #x90 #xA3 cpw-y-imm  "CPW Y, #imm16"       (stm8-subw cpu (stm8-cpu-y cpu) (stm8-fetch16 cpu)))
(defstm8 #x00 #xAE ldw-x-imm  "LDW X, #imm16"
  (let ((w (stm8-fetch16 cpu))) (declare (type u16 w)) (stm8-set-cc-nz cpu w 1) (setf (stm8-cpu-x cpu) w)))
(defstm8 #x90 #xAE ldw-y-imm  "LDW Y, #imm16"
  (let ((w (stm8-fetch16 cpu))) (declare (type u16 w)) (stm8-set-cc-nz cpu w 1) (setf (stm8-cpu-y cpu) w)))
(defstm8 #x00 #xAD callr      "CALLR rel8"
  (let ((off (stm8-sign8 (stm8-fetch8 cpu))))
    (declare (type (signed-byte 64) off))
    (stm8-push16 cpu (logand (stm8-cpu-pc cpu) #xFFFF))
    (setf (stm8-cpu-pc cpu) (logand (+ (the (signed-byte 64) (stm8-cpu-pc cpu)) off) #xFFFFFF))))
(defstm8 #x00 #xAC jpf-ext    "JPF ext24"           (setf (stm8-cpu-pc cpu) (stm8-fetch24 cpu)))
(defstm8 #x00 #xAF ldf-a-extx "LDF A, (ext24, X)"
  (let* ((ext (stm8-fetch24 cpu))
         (v (stm8-rd8 (logand (+ ext (the u32 (stm8-cpu-x cpu))) #xFFFFFF))))
    (declare (type u32 ext) (type u8 v))
    (stm8-set-cc-nz cpu v 0)
    (setf (stm8-cpu-a cpu) v)))
(defstm8 #x90 #xAF ldf-a-exty "LDF A, (ext24, Y)"
  (let* ((ext (stm8-fetch24 cpu))
         (v (stm8-rd8 (logand (+ ext (the u32 (stm8-cpu-y cpu))) #xFFFFFF))))
    (declare (type u32 ext) (type u8 v))
    (stm8-set-cc-nz cpu v 0)
    (setf (stm8-cpu-a cpu) v)))
(defstm8 #x00 #xA7 ldf-extx-a "LDF (ext24, X), A"
  (let* ((ext (stm8-fetch24 cpu)) (v (stm8-cpu-a cpu)))
    (declare (type u32 ext) (type u8 v))
    (stm8-set-cc-nz cpu v 0)
    (stm8-wr8 (logand (+ ext (the u32 (stm8-cpu-x cpu))) #xFFFFFF) v)))
(defstm8 #x90 #xA7 ldf-exty-a "LDF (ext24, Y), A"
  (let* ((ext (stm8-fetch24 cpu)) (v (stm8-cpu-a cpu)))
    (declare (type u32 ext) (type u8 v))
    (stm8-set-cc-nz cpu v 0)
    (stm8-wr8 (logand (+ ext (the u32 (stm8-cpu-y cpu))) #xFFFFFF) v)))
(defstm8-row #x00 #xA alu-imm "ALU A, #imm8"        (stm8-exec-alu-val cpu lo (stm8-fetch8 cpu)))

;; Special LDF longmem/extptr on hi = #xB
(defstm8 #x00 #xBC ldf-a-ext  "LDF A, ext24"
  (let ((v (stm8-rd8 (stm8-fetch24 cpu)))) (declare (type u8 v)) (stm8-set-cc-nz cpu v 0) (setf (stm8-cpu-a cpu) v)))
(defstm8 #x92 #xBC ldf-a-ptr  "LDF A, [longptr.e]"
  (let ((v (stm8-rd8 (stm8-rd24 (stm8-fetch16 cpu))))) (declare (type u8 v)) (stm8-set-cc-nz cpu v 0) (setf (stm8-cpu-a cpu) v)))
(defstm8 #x00 #xBD ldf-ext-a  "LDF ext24, A"
  (let ((addr (stm8-fetch24 cpu)) (v (stm8-cpu-a cpu))) (declare (type u32 addr) (type u8 v)) (stm8-set-cc-nz cpu v 0) (stm8-wr8 addr v)))
(defstm8 #x92 #xBD ldf-ptr-a  "LDF [longptr.e], A"
  (let ((addr (stm8-rd24 (stm8-fetch16 cpu))) (v (stm8-cpu-a cpu))) (declare (type u32 addr) (type u8 v)) (stm8-set-cc-nz cpu v 0) (stm8-wr8 addr v)))

;;; ---- Standard EA Matrix Rows (hi in 1, B..F across pages 00/90/91/92/72) -----------------------

(defstm8-row #x00 #x1 mat-00-1 "ALU/LDW (off8, SP)"          (stm8-exec-ea-matrix cpu #x00 #x1 lo))
(defstm8-row #x00 #xB mat-00-b "ALU/LD/CPW shortmem"         (stm8-exec-ea-matrix cpu #x00 #xB lo))
(defstm8-row #x00 #xC mat-00-c "ALU/LD/JP/CALL longmem"      (stm8-exec-ea-matrix cpu #x00 #xC lo))
(defstm8-row #x00 #xD mat-00-d "ALU/LD/JP/CALL (off16, X)"   (stm8-exec-ea-matrix cpu #x00 #xD lo))
(defstm8-row #x00 #xE mat-00-e "ALU/LD/JP/CALL (off8, X)"    (stm8-exec-ea-matrix cpu #x00 #xE lo))
(defstm8-row #x00 #xF mat-00-f "ALU/LD/JP/CALL (X)"          (stm8-exec-ea-matrix cpu #x00 #xF lo))

(defstm8-row #x90 #xB mat-90-b "Y-page ALU/LDW shortmem"     (stm8-exec-ea-matrix cpu #x90 #xB lo))
(defstm8-row #x90 #xC mat-90-c "Y-page ALU/LDW longmem"      (stm8-exec-ea-matrix cpu #x90 #xC lo))
(defstm8-row #x90 #xD mat-90-d "Y-page ALU/LD (off16, Y)"    (stm8-exec-ea-matrix cpu #x90 #xD lo))
(defstm8-row #x90 #xE mat-90-e "Y-page ALU/LD (off8, Y)"     (stm8-exec-ea-matrix cpu #x90 #xE lo))
(defstm8-row #x90 #xF mat-90-f "Y-page ALU/LD (Y)"           (stm8-exec-ea-matrix cpu #x90 #xF lo))

(defstm8-row #x91 #xC mat-91-c "Y-ptr [shortptr]"            (stm8-exec-ea-matrix cpu #x91 #xC lo))
(defstm8-row #x91 #xD mat-91-d "Y-ptr ([shortptr], Y)"       (stm8-exec-ea-matrix cpu #x91 #xD lo))

(defstm8-row #x92 #xC mat-92-c "X-ptr [shortptr]"            (stm8-exec-ea-matrix cpu #x92 #xC lo))
(defstm8-row #x92 #xD mat-92-d "X-ptr ([shortptr], X)"       (stm8-exec-ea-matrix cpu #x92 #xD lo))

(defstm8-row #x72 #xC mat-72-c "Longptr [longptr]"           (stm8-exec-ea-matrix cpu #x72 #xC lo))
(defstm8-row #x72 #xD mat-72-d "Longptr ([longptr], X)"      (stm8-exec-ea-matrix cpu #x72 #xD lo))

;;; ---- Decoder & Executor ------------------------------------------------------------------------

(defun stm8-illegal (cpu insn)
  (declare (type stm8-cpu cpu) (type (unsigned-byte 16) insn))
  (setf (stm8-cpu-exc cpu) +exc-illegal+
        (stm8-cpu-illegal-op cpu) insn)
  0)

(define-decoder stm8-decode stm8)
(define-executor stm8-execute stm8 :illegal stm8-illegal)

;;; ---- Step, Run, Start & Reset ------------------------------------------------------------------

(defun stm8-step (cpu)
  "Fetch, decode, and execute one STM8 instruction on CPU."
  (declare (type stm8-cpu cpu))
  (when (/= (stm8-cpu-stop cpu) 0)
    (return-from stm8-step 0))
  (let ((prefix 0)
        (op (stm8-fetch8 cpu)))
    (declare (type u8 prefix op))
    (when (or (= op #x72) (= op #x90) (= op #x91) (= op #x92))
      (setq prefix op)
      (setq op (stm8-fetch8 cpu)))
    (stm8-execute cpu (logior (ash (the u16 prefix) 8) (the u16 op)))
    (setf (stm8-cpu-npc cpu) (stm8-cpu-pc cpu)
          (stm8-cpu-cycles cpu) (+ (stm8-cpu-cycles cpu) 1)))
  0)

(defun stm8-run (cpu n)
  "Execute up to N STM8 instructions on CPU, returning steps executed."
  (declare (type stm8-cpu cpu) (type u32 n))
  (let ((k 0))
    (declare (type u32 k))
    (loop while (and (< k n) (= (stm8-cpu-stop cpu) 0) (= (stm8-cpu-exc cpu) 0))
          do (stm8-step cpu) (setq k (+ k 1)))
    k))

(defun stm8-start (cpu pc sp)
  "Clear STM8 CPU state and start at 24-bit PC with 16-bit SP."
  (declare (type stm8-cpu cpu) (type u32 pc) (type u16 sp))
  (setf (stm8-cpu-a cpu) 0
        (stm8-cpu-x cpu) 0
        (stm8-cpu-y cpu) 0
        (stm8-cpu-sp cpu) sp
        (stm8-cpu-cc cpu) #x28
        (stm8-cpu-pc cpu) (logand pc #xFFFFFF)
        (stm8-cpu-npc cpu) (logand pc #xFFFFFF)
        (stm8-cpu-cycles cpu) 0
        (stm8-cpu-exc cpu) 0
        (stm8-cpu-stop cpu) 0
        (stm8-cpu-illegal-op cpu) 0)
  0)

(defun stm8-reset (cpu)
  "Reset STM8 CPU state with PC = 0 and SP = #xFFFF."
  (declare (type stm8-cpu cpu))
  (stm8-start cpu 0 #xFFFF))

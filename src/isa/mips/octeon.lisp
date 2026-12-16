;;;; octeon.lisp - Cavium/Marvell Octeon MIPS64r2 + IOCT/IOCTP/IOCT2 instructions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Every DEFMIPS here is (:only :octeon). Standard MIPS I/II/III integer and
;;;; memory operations are shared from mips1.lisp and mips3.lisp. This file
;;;; provides the MIPS64r2 integer instructions, MIPS III/IV multiply/divide and
;;;; LL/SC/LWR instantiations omitted from vr4300's mips4k.lisp, and Cavium/
;;;; Marvell Octeon, Octeon+, and Octeon2 extensions [BINUTILS].

(in-package :isa.mips)

;;; ---- 64-bit Arithmetic, Bit-Count, and Multiply/Accumulate Helpers ----

(defun oct-mask64 (len)
  "Return a 64-bit mask of LEN 1 bits (0 <= LEN <= 64)."
  (declare (type (unsigned-byte 8) len))
  (cond ((= len 0) 0)
        ((>= len 64) #xFFFFFFFFFFFFFFFF)
        (t (1- (ash (the (unsigned-byte 64) 1) len)))))

(defun oct-clz64 (v)
  "Count leading zeros in 64-bit unsigned integer V."
  (declare (type (unsigned-byte 64) v))
  (let ((c 0) (pos 63))
    (declare (type (unsigned-byte 8) c) (type (signed-byte 16) pos))
    (loop while (and (>= pos 0) (= (logand (ash v (- pos)) 1) 0))
          do (setq c (1+ c) pos (1- pos)))
    c))

(defun oct-popcnt (v width)
  "Count 1 bits in low WIDTH (32 or 64) bits of V."
  (declare (type (unsigned-byte 64) v) (type (unsigned-byte 8) width))
  (let ((c 0) (x v))
    (declare (type (unsigned-byte 8) c) (type (unsigned-byte 64) x))
    (dotimes (i width)
      (when (/= (logand x 1) 0) (setq c (1+ c)))
      (setq x (ash x -1)))
    c))

(defun oct-rotr32 (v sa)
  "Rotate low 32 bits of V right by SA mod 32."
  (declare (type (unsigned-byte 64) v) (type (unsigned-byte 8) sa))
  (let* ((a (logand sa 31))
         (x (logand v #xFFFFFFFF)))
    (declare (type (unsigned-byte 8) a) (type (unsigned-byte 64) x))
    (if (= a 0)
        x
        (logand (logior (ash x (- a)) (ash x (- 32 a))) #xFFFFFFFF))))

(defun oct-rotr64 (v sa)
  "Rotate 64-bit V right by SA mod 64."
  (declare (type (unsigned-byte 64) v) (type (unsigned-byte 8) sa))
  (let ((a (logand sa 63)))
    (declare (type (unsigned-byte 8) a))
    (if (= a 0)
        v
        (logand (logior (ash v (- a)) (ash v (- 64 a))) #xFFFFFFFFFFFFFFFF))))

(defun oct-mul64-lo (a b)
  "Low 64 bits of unsigned 64x64 product A * B."
  (declare (type (unsigned-byte 64) a b))
  (wrap 64 (* a b)))

(defun oct-mul64-hi (a b)
  "High 64 bits of unsigned 64x64 product A * B computed in 32-bit limbs."
  (declare (type (unsigned-byte 64) a b))
  (let* ((a0 (logand a #xFFFFFFFF))
         (a1 (ash a -32))
         (b0 (logand b #xFFFFFFFF))
         (b1 (ash b -32))
         (p00 (* a0 b0))
         (p01 (* a0 b1))
         (p10 (* a1 b0))
         (p11 (* a1 b1))
         (mid (+ (ash p00 -32) (logand p01 #xFFFFFFFF) (logand p10 #xFFFFFFFF))))
    (declare (type (unsigned-byte 64) a0 a1 b0 b1 p00 p01 p10 p11 mid))
    (wrap 64 (+ p11 (ash p01 -32) (ash p10 -32) (ash mid -32)))))

(defun oct-mul64s-hi (a b)
  "High 64 bits of signed 64x64 product A * B."
  (declare (type (unsigned-byte 64) a b))
  (let ((h (oct-mul64-hi a b)))
    (declare (type (unsigned-byte 64) h))
    (when (/= (logand a #x8000000000000000) 0)
      (setq h (wrap 64 (- (the (signed-byte 64) h) (the (signed-byte 64) b)))))
    (when (/= (logand b #x8000000000000000) 0)
      (setq h (wrap 64 (- (the (signed-byte 64) h) (the (signed-byte 64) a)))))
    h))

(defun oct-add64-carry (a b cin)
  "Return carry (0 or 1) of unsigned 64-bit A + B + CIN."
  (declare (type (unsigned-byte 64) a b) (type (unsigned-byte 8) cin))
  (let* ((s1 (wrap 64 (+ a b)))
         (c1 (if (< s1 a) 1 0))
         (s2 (wrap 64 (+ s1 cin)))
         (c2 (if (< s2 s1) 1 0)))
    (declare (type (unsigned-byte 64) s1 s2) (type (unsigned-byte 8) c1 c2))
    (+ c1 c2)))

(defun oct-s64-hi32 (p)
  (declare (type (unsigned-byte 64) p))
  (let ((hi (logand (ash p -32) #xFFFFFFFF)))
    (declare (type (unsigned-byte 64) hi))
    (wrap 64 (sext 32 hi))))

(defun oct-wsbh (w)
  "Swap bytes inside each 16-bit halfword of 32-bit word W."
  (declare (type (unsigned-byte 64) w))
  (logior (ash (logand w #x00FF00FF) 8)
          (ash (logand w #xFF00FF00) -8)))

(defun oct-dsbh (d)
  "Swap bytes inside each 16-bit halfword across 64 bits."
  (declare (type (unsigned-byte 64) d))
  (logior (ash (logand d #x00FF00FF00FF00FF) 8)
          (ash (logand d #xFF00FF00FF00FF00) -8)))

(defun oct-dshd (d)
  "Swap halfwords within 64 bits (reverse four 16-bit halfwords)."
  (declare (type (unsigned-byte 64) d))
  (logior (ash (logand d #xFFFF) 48)
          (ash (logand (ash d -16) #xFFFF) 32)
          (ash (logand (ash d -32) #xFFFF) 16)
          (logand (ash d -48) #xFFFF)))

;;; ---- MIPS I/III/IV core instructions omitted from generic bodies for vr4300 ----

(defmips mult (:only :octeon) (:asm "mult" rs rt) (:doc "Multiply Word")
  (let ((p (wrap 64 (* (sext 32 (reg gpr rs)) (sext 32 (reg gpr rt))))))
    (set-reg lo (reg32 p))
    (set-reg hi (reg32 (ash p -32)))))

(defmips multu (:only :octeon) (:asm "multu" rs rt) (:doc "Multiply Unsigned Word")
  (let ((p (wrap 64 (* (wrap 32 (reg gpr rs)) (wrap 32 (reg gpr rt))))))
    (set-reg lo (reg32 p))
    (set-reg hi (reg32 (ash p -32)))))

(defmips div (:only :octeon) (:asm "div" rs rt) (:doc "Divide Word")
  (let ((n (sext 32 (reg gpr rs))) (d (sext 32 (reg gpr rt))))
    (when (/= d 0)
      (let ((q (truncate n d)))
        (set-reg lo (reg32 q))
        (set-reg hi (reg32 (- n (* q d))))))))

(defmips divu (:only :octeon) (:asm "divu" rs rt) (:doc "Divide Unsigned Word")
  (let ((n (wrap 32 (reg gpr rs))) (d (wrap 32 (reg gpr rt))))
    (when (/= d 0)
      (let ((q (truncate n d)))
        (set-reg lo (reg32 q))
        (set-reg hi (reg32 (- n (* q d))))))))

(defmips dmult (:only :octeon) (:asm "dmult" rs rt) (:doc "Doubleword Multiply")
  (op64
    (let ((a (reg gpr rs)) (b (reg gpr rt)))
      (set-reg lo (oct-mul64-lo a b))
      (set-reg hi (oct-mul64s-hi a b)))))

(defmips dmultu (:only :octeon) (:asm "dmultu" rs rt) (:doc "Doubleword Multiply Unsigned")
  (op64
    (let ((a (reg gpr rs)) (b (reg gpr rt)))
      (set-reg lo (oct-mul64-lo a b))
      (set-reg hi (oct-mul64-hi a b)))))

(defmips ddiv (:only :octeon) (:asm "ddiv" rs rt) (:doc "Doubleword Divide")
  (op64
    (let ((n (sext 64 (reg gpr rs))) (d (sext 64 (reg gpr rt))))
      (when (/= d 0)
        (let ((q (truncate n d)))
          (set-reg lo (wrap 64 q))
          (set-reg hi (wrap 64 (- n (* q d)))))))))

(defmips ddivu (:only :octeon) (:asm "ddivu" rs rt) (:doc "Doubleword Divide Unsigned")
  (op64
    (let ((n (reg gpr rs)) (d (reg gpr rt)))
      (when (/= d 0)
        (let ((q (truncate n d)))
          (set-reg lo q)
          (set-reg hi (- n (* q d))))))))

(defmips lwr (:only :octeon) (:asm "lwr" rt (simm imm) rs) (:doc "Load Word Right")
  (let* ((va (vaddr rs imm)) (b (byte-lane 2 va)))
    (with-vaddr (a (- va (wrap 2 va)) :load 4 :aligned t :fault va)
      (let* ((m (mem 32 a))
             (w (logior (ash m (- (* 8 b)))
                        (logand (reg gpr rt) (wrap 32 (ash #xFFFFFF00 (- 24 (* 8 b))))))))
        (if (= b 0)
            (set-reg gpr rt (wrap 64 (sext 32 w)))
            (set-reg gpr rt (logior (logand (reg gpr rt) #xFFFFFFFF00000000) (wrap 32 w))))))))

(defmips ll (:only :octeon) (:asm "ll" rt (simm imm) rs) (:doc "Load Linked Word")
  (with-vaddr (a (vaddr rs imm) :load 4)
    (set-reg gpr rt (reg32 (mem 32 a)))
    (setf (mips-llbit cpu) 1)))

(defmips lld (:only :octeon) (:asm "lld" rt (simm imm) rs) (:doc "Load Linked Doubleword")
  (op64
    (with-vaddr (a (vaddr rs imm) :load 8)
      (set-reg gpr rt (mem 64 a))
      (setf (mips-llbit cpu) 1))))

(defmips sc (:only :octeon) (:asm "sc" rt (simm imm) rs) (:doc "Store Conditional Word")
  (if (= (mips-llbit cpu) 1)
      (with-vaddr (a (vaddr rs imm) :store 4)
        (set-mem 32 a (reg gpr rt))
        (set-reg gpr rt 1)
        (setf (mips-llbit cpu) 0))
      (set-reg gpr rt 0)))

(defmips scd (:only :octeon) (:asm "scd" rt (simm imm) rs) (:doc "Store Conditional Doubleword")
  (op64
    (if (= (mips-llbit cpu) 1)
        (with-vaddr (a (vaddr rs imm) :store 8)
          (set-mem 64 a (reg gpr rt))
          (set-reg gpr rt 1)
          (setf (mips-llbit cpu) 0))
        (set-reg gpr rt 0))))

;;; ---- MIPS64 Release 2 Integer Extensions ----

(defmips mul (:only :octeon) (:asm "mul" rd rs rt) (:doc "Multiply Word to GPR")
  (let ((p (wrap 64 (* (sext 32 (reg gpr rs)) (sext 32 (reg gpr rt))))))
    (set-gpr32 rd p)))

(defmips madd (:only :octeon) (:asm "madd" rs rt) (:doc "Multiply and Add Word")
  (let* ((acc (logior (ash (sext 32 (mips-hi cpu)) 32) (logand (mips-lo cpu) #xFFFFFFFF)))
         (p (+ acc (* (sext 32 (reg gpr rs)) (sext 32 (reg gpr rt)))))
         (w (wrap 64 p)))
    (set-reg lo (reg32 w))
    (set-reg hi (reg32 (ash w -32)))))

(defmips maddu (:only :octeon) (:asm "maddu" rs rt) (:doc "Multiply and Add Unsigned Word")
  (let* ((acc (logior (ash (logand (mips-hi cpu) #xFFFFFFFF) 32) (logand (mips-lo cpu) #xFFFFFFFF)))
         (p (+ acc (* (wrap 32 (reg gpr rs)) (wrap 32 (reg gpr rt)))))
         (w (wrap 64 p)))
    (set-reg lo (reg32 w))
    (set-reg hi (reg32 (ash w -32)))))

(defmips msub (:only :octeon) (:asm "msub" rs rt) (:doc "Multiply and Subtract Word")
  (let* ((acc (logior (ash (sext 32 (mips-hi cpu)) 32) (logand (mips-lo cpu) #xFFFFFFFF)))
         (p (- acc (* (sext 32 (reg gpr rs)) (sext 32 (reg gpr rt)))))
         (w (wrap 64 p)))
    (set-reg lo (reg32 w))
    (set-reg hi (reg32 (ash w -32)))))

(defmips msubu (:only :octeon) (:asm "msubu" rs rt) (:doc "Multiply and Subtract Unsigned Word")
  (let* ((acc (logior (ash (logand (mips-hi cpu) #xFFFFFFFF) 32) (logand (mips-lo cpu) #xFFFFFFFF)))
         (p (- acc (* (wrap 32 (reg gpr rs)) (wrap 32 (reg gpr rt)))))
         (w (wrap 64 p)))
    (set-reg lo (reg32 w))
    (set-reg hi (reg32 (ash w -32)))))

(defmips clz (:only :octeon) (:asm "clz" rd rs) (:doc "Count Leading Zeros in Word")
  (set-gpr32 rd (clz 32 (wrap 32 (reg gpr rs)))))

(defmips clo (:only :octeon) (:asm "clo" rd rs) (:doc "Count Leading Ones in Word")
  (set-gpr32 rd (clz 32 (logxor (wrap 32 (reg gpr rs)) #xFFFFFFFF))))

(defmips dclz (:only :octeon) (:asm "dclz" rd rs) (:doc "Count Leading Zeros in Doubleword")
  (set-reg gpr rd (oct-clz64 (reg gpr rs))))

(defmips dclo (:only :octeon) (:asm "dclo" rd rs) (:doc "Count Leading Ones in Doubleword")
  (set-reg gpr rd (oct-clz64 (logxor (reg gpr rs) #xFFFFFFFFFFFFFFFF))))

(defmips rotr (:only :octeon) (:asm "rotr" rd rt sa) (:doc "Rotate Word Right")
  (set-gpr32 rd (oct-rotr32 (reg gpr rt) sa)))

(defmips rotrv (:only :octeon) (:asm "rotrv" rd rt rs) (:doc "Rotate Word Right Variable")
  (set-gpr32 rd (oct-rotr32 (reg gpr rt) (logand (reg gpr rs) 31))))

(defmips drotr (:only :octeon) (:asm "drotr" rd rt sa) (:doc "Doubleword Rotate Right")
  (set-reg gpr rd (oct-rotr64 (reg gpr rt) sa)))

(defmips drotr32 (:only :octeon) (:asm "drotr32" rd rt sa) (:doc "Doubleword Rotate Right Plus 32")
  (set-reg gpr rd (oct-rotr64 (reg gpr rt) (+ 32 sa))))

(defmips drotrv (:only :octeon) (:asm "drotrv" rd rt rs) (:doc "Doubleword Rotate Right Variable")
  (set-reg gpr rd (oct-rotr64 (reg gpr rt) (logand (reg gpr rs) 63))))

(defmips wsbh (:only :octeon) (:asm "wsbh" rd rt) (:doc "Word Swap Bytes Within Halfwords")
  (set-gpr32 rd (oct-wsbh (reg gpr rt))))

(defmips seb (:only :octeon) (:asm "seb" rd rt) (:doc "Sign-Extend Byte")
  (set-reg gpr rd (wrap 64 (sext 8 (logand (reg gpr rt) #xFF)))))

(defmips seh (:only :octeon) (:asm "seh" rd rt) (:doc "Sign-Extend Halfword")
  (set-reg gpr rd (wrap 64 (sext 16 (logand (reg gpr rt) #xFFFF)))))

(defmips dsbh (:only :octeon) (:asm "dsbh" rd rt) (:doc "Doubleword Swap Bytes Within Halfwords")
  (set-reg gpr rd (oct-dsbh (reg gpr rt))))

(defmips dshd (:only :octeon) (:asm "dshd" rd rt) (:doc "Doubleword Swap Halfwords Within Doubleword")
  (set-reg gpr rd (oct-dshd (reg gpr rt))))

(defmips ext (:only :octeon) (:asm "ext" rt rs lsb msbd) (:doc "Extract Bit Field (32-bit)")
  (let* ((size (1+ msbd))
         (mask (oct-mask64 size))
         (v (logand (ash (logand (reg gpr rs) #xFFFFFFFF) (- lsb)) mask)))
    (set-gpr32 rt v)))

(defmips dext (:only :octeon) (:asm "dext" rt rs lsb msbd) (:doc "Doubleword Extract Bit Field")
  (set-reg gpr rt (logand (ash (reg gpr rs) (- lsb)) (oct-mask64 (1+ msbd)))))

(defmips dextm (:only :octeon) (:asm "dextm" rt rs lsb msbd) (:doc "Doubleword Extract Bit Field Middle")
  (set-reg gpr rt (logand (ash (reg gpr rs) (- lsb)) (oct-mask64 (+ msbd 33)))))

(defmips dextu (:only :octeon) (:asm "dextu" rt rs lsb msbd) (:doc "Doubleword Extract Bit Field Upper")
  (set-reg gpr rt (logand (ash (reg gpr rs) (- (+ lsb 32))) (oct-mask64 (1+ msbd)))))

(defmips ins (:only :octeon) (:asm "ins" rt rs lsb msb) (:doc "Insert Bit Field (32-bit)")
  (let* ((size (if (>= msb lsb) (1+ (- msb lsb)) 0))
         (fmask (ash (oct-mask64 size) lsb))
         (src (ash (logand (reg gpr rs) (oct-mask64 size)) lsb))
         (res (logand (logior (logand (reg gpr rt) (logxor #xFFFFFFFF fmask)) src) #xFFFFFFFF)))
    (set-gpr32 rt res)))

(defmips dins (:only :octeon) (:asm "dins" rt rs lsb msb) (:doc "Doubleword Insert Bit Field")
  (let* ((size (if (>= msb lsb) (1+ (- msb lsb)) 0))
         (fmask (ash (oct-mask64 size) lsb))
         (src (ash (logand (reg gpr rs) (oct-mask64 size)) lsb)))
    (set-reg gpr rt (logior (logand (reg gpr rt) (logxor #xFFFFFFFFFFFFFFFF fmask)) src))))

(defmips dinsm (:only :octeon) (:asm "dinsm" rt rs lsb msb) (:doc "Doubleword Insert Bit Field Middle")
  (let* ((hi (+ msb 32))
         (size (if (>= hi lsb) (1+ (- hi lsb)) 0))
         (fmask (ash (oct-mask64 size) lsb))
         (src (ash (logand (reg gpr rs) (oct-mask64 size)) lsb)))
    (set-reg gpr rt (logior (logand (reg gpr rt) (logxor #xFFFFFFFFFFFFFFFF fmask)) src))))

(defmips dinsu (:only :octeon) (:asm "dinsu" rt rs lsb msb) (:doc "Doubleword Insert Bit Field Upper")
  (let* ((pos (+ lsb 32))
         (size (if (>= msb lsb) (1+ (- msb lsb)) 0))
         (fmask (ash (oct-mask64 size) pos))
         (src (ash (logand (reg gpr rs) (oct-mask64 size)) pos)))
    (set-reg gpr rt (logior (logand (reg gpr rt) (logxor #xFFFFFFFFFFFFFFFF fmask)) src))))

;;; ---- Cavium/Marvell Octeon (IOCT) ----

(defmips dmul (:only :octeon) (:asm "dmul" rd rs rt) (:doc "Multiply Doubleword to GPR")
  (let ((a (reg gpr rs)) (b (reg gpr rt)))
    (let ((lo64 (oct-mul64-lo a b))
          (hi64 (oct-mul64s-hi a b)))
      (set-reg lo lo64)
      (set-reg hi hi64)
      (set-reg gpr rd lo64))))

(defmips mtm0 (:only :octeon) (:asm "mtm0" rs rt) (:doc "Move to Multiplier 0")
  (setf (mips-mpl0 cpu) (reg gpr rs)
        (mips-p0 cpu) (if (/= rt 0) (reg gpr rt) 0)
        (mips-p1 cpu) 0
        (mips-p2 cpu) 0))

(defmips mtm1 (:only :octeon) (:asm "mtm1" rs rt) (:doc "Move to Multiplier 1")
  (setf (mips-mpl1 cpu) (reg gpr rs))
  (when (/= rt 0) (setf (mips-p1 cpu) (reg gpr rt))))

(defmips mtm2 (:only :octeon) (:asm "mtm2" rs rt) (:doc "Move to Multiplier 2")
  (setf (mips-mpl2 cpu) (reg gpr rs))
  (when (/= rt 0) (setf (mips-p2 cpu) (reg gpr rt))))

(defmips mtp0 (:only :octeon) (:asm "mtp0" rs rt) (:doc "Move to Product 0")
  (setf (mips-p0 cpu) (reg gpr rs)))

(defmips mtp1 (:only :octeon) (:asm "mtp1" rs rt) (:doc "Move to Product 1")
  (setf (mips-p1 cpu) (reg gpr rs)))

(defmips mtp2 (:only :octeon) (:asm "mtp2" rs rt) (:doc "Move to Product 2")
  (setf (mips-p2 cpu) (reg gpr rs)))

;; UNVERIFIED multi-limb pipeline carry detail on older CN38XX vs CN50XX/CN68XX stepping:
;; standard unsigned multiply + P0 accumulator update across 64-bit limbs.
(defmips vmulu (:only :octeon) (:asm "vmulu" rd rs rt) (:doc "64-bit Unsigned Vector Multiply and Add")
  (let* ((a (reg gpr rs))
         (b (reg gpr rt))
         (plo (oct-mul64-lo a b))
         (phi (oct-mul64-hi a b))
         (s0 (wrap 64 (+ plo (mips-p0 cpu))))
         (c0 (oct-add64-carry plo (mips-p0 cpu) 0))
         (sum (wrap 64 (+ s0 (mips-mpl0 cpu))))
         (c1 (+ c0 (oct-add64-carry s0 (mips-mpl0 cpu) 0)))
         (hi (wrap 64 (+ phi c1))))
    (setf (mips-p0 cpu) hi)
    (set-reg gpr rd sum)))

(defmips vmm0 (:only :octeon) (:asm "vmm0" rd rs rt) (:doc "64-bit Unsigned Multiply and Move")
  (let* ((a (reg gpr rs))
         (b (mips-mpl0 cpu))
         (plo (oct-mul64-lo a b))
         (phi (oct-mul64-hi a b))
         (add0 (reg gpr rt))
         (s0 (wrap 64 (+ plo (mips-p0 cpu))))
         (c0 (oct-add64-carry plo (mips-p0 cpu) 0))
         (sum (wrap 64 (+ s0 add0)))
         (c1 (+ c0 (oct-add64-carry s0 add0 0))))
    (setf (mips-p0 cpu) (wrap 64 (+ phi c1)))
    (set-reg gpr rd sum)))

(defmips v3mulu (:only :octeon) (:asm "v3mulu" rd rs rt) (:doc "192x64 Unsigned Multiply and Add")
  (let* ((m (reg gpr rt))
         (acc (reg gpr rs))
         ;; Limb 0: MPL0 * m + P0 + acc
         (l0 (oct-mul64-lo (mips-mpl0 cpu) m))
         (h0 (oct-mul64-hi (mips-mpl0 cpu) m))
         (t0 (wrap 64 (+ l0 (mips-p0 cpu))))
         (c0a (oct-add64-carry l0 (mips-p0 cpu) 0))
         (out0 (wrap 64 (+ t0 acc)))
         (c0b (+ c0a (oct-add64-carry t0 acc 0)))
         ;; Limb 1: MPL1 * m + P1 + h0 + c0b
         (l1 (oct-mul64-lo (mips-mpl1 cpu) m))
         (h1 (oct-mul64-hi (mips-mpl1 cpu) m))
         (p1a (wrap 64 (+ l1 (mips-p1 cpu))))
         (c1a (oct-add64-carry l1 (mips-p1 cpu) 0))
         (p1b (wrap 64 (+ p1a h0)))
         (c1b (+ c1a (oct-add64-carry p1a h0 0)))
         (out1 (wrap 64 (+ p1b c0b)))
         (c1c (+ c1b (oct-add64-carry p1b c0b 0)))
         ;; Limb 2: MPL2 * m + P2 + h1 + c1c
         (l2 (oct-mul64-lo (mips-mpl2 cpu) m))
         (h2 (oct-mul64-hi (mips-mpl2 cpu) m))
         (p2a (wrap 64 (+ l2 (mips-p2 cpu))))
         (c2a (oct-add64-carry l2 (mips-p2 cpu) 0))
         (p2b (wrap 64 (+ p2a h1)))
         (c2b (+ c2a (oct-add64-carry p2a h1 0)))
         (out2 (wrap 64 (+ p2b c1c)))
         (c2c (+ c2b (oct-add64-carry p2b c1c 0))))
    (set-reg gpr rd out0)
    (setf (mips-p0 cpu) out1
          (mips-p1 cpu) out2
          (mips-p2 cpu) (wrap 64 (+ h2 c2c)))))

(defmips baddu (:only :octeon) (:asm "baddu" rd rs rt) (:doc "Unsigned Byte Add")
  (set-reg gpr rd (logand (+ (reg gpr rs) (reg gpr rt)) #xFF)))

(defmips seq (:only :octeon) (:asm "seq" rd rs rt) (:doc "Set on Equal")
  (set-reg gpr rd (if (= (reg gpr rs) (reg gpr rt)) 1 0)))

(defmips sne (:only :octeon) (:asm "sne" rd rs rt) (:doc "Set on Not Equal")
  (set-reg gpr rd (if (/= (reg gpr rs) (reg gpr rt)) 1 0)))

(defmips seqi (:only :octeon) (:asm "seqi" rt rs (simm imm)) (:doc "Set on Equal Immediate")
  (set-reg gpr rt (if (= (reg gpr rs) (wrap 64 (sext 10 imm))) 1 0)))

(defmips snei (:only :octeon) (:asm "snei" rt rs (simm imm)) (:doc "Set on Not Equal Immediate")
  (set-reg gpr rt (if (/= (reg gpr rs) (wrap 64 (sext 10 imm))) 1 0)))

(defmips pop (:only :octeon) (:asm "pop" rd rs) (:doc "Population Count Word")
  (set-reg gpr rd (oct-popcnt (wrap 32 (reg gpr rs)) 32)))

(defmips dpop (:only :octeon) (:asm "dpop" rd rs) (:doc "Population Count Doubleword")
  (set-reg gpr rd (oct-popcnt (reg gpr rs) 64)))

(defmips cins (:only :octeon) (:asm "cins" rt rs sa rd) (:doc "Clear and Insert Bit Field")
  (let* ((pos sa)
         (size (if (> (+ pos rd 1) 64) (- 64 pos) (1+ rd)))
         (v (logand (reg gpr rs) (oct-mask64 size))))
    (set-reg gpr rt (wrap 64 (ash v pos)))))

(defmips cins32 (:only :octeon) (:asm "cins32" rt rs sa rd) (:doc "Clear and Insert Bit Field Upper 32")
  (let* ((pos (+ sa 32))
         (size (if (> (+ pos rd 1) 64) (- 64 pos) (1+ rd)))
         (v (logand (reg gpr rs) (oct-mask64 size))))
    (set-reg gpr rt (wrap 64 (ash v pos)))))

(defmips exts (:only :octeon) (:asm "exts" rt rs sa rd) (:doc "Extract Sign-Extended Bit Field")
  (let* ((size (1+ rd))
         (v (logand (ash (reg gpr rs) (- sa)) (oct-mask64 size)))
         (sign-bit (ash 1 rd)))
    (if (/= (logand v sign-bit) 0)
        (set-reg gpr rt (logior v (logxor #xFFFFFFFFFFFFFFFF (oct-mask64 size))))
        (set-reg gpr rt v))))

(defmips exts32 (:only :octeon) (:asm "exts32" rt rs sa rd) (:doc "Extract Sign-Extended Bit Field Upper 32")
  (let* ((pos (+ sa 32))
         (size (1+ rd))
         (v (logand (ash (reg gpr rs) (- pos)) (oct-mask64 size)))
         (sign-bit (ash 1 rd)))
    (if (/= (logand v sign-bit) 0)
        (set-reg gpr rt (logior v (logxor #xFFFFFFFFFFFFFFFF (oct-mask64 size))))
        (set-reg gpr rt v))))

(defmips bbit0 (:only :octeon) (:asm "bbit0" rs sa (b-rel offset)) (:doc "Branch on Bit Clear (0..31)")
  (when (= (logand (ash (reg gpr rs) (- sa)) 1) 0)
    (branch-to (pc-rel (ash (sext 16 offset) 2)))))

(defmips bbit032 (:only :octeon) (:asm "bbit032" rs sa (b-rel offset)) (:doc "Branch on Bit Clear (32..63)")
  (when (= (logand (ash (reg gpr rs) (- (+ sa 32))) 1) 0)
    (branch-to (pc-rel (ash (sext 16 offset) 2)))))

(defmips bbit1 (:only :octeon) (:asm "bbit1" rs sa (b-rel offset)) (:doc "Branch on Bit Set (0..31)")
  (when (/= (logand (ash (reg gpr rs) (- sa)) 1) 0)
    (branch-to (pc-rel (ash (sext 16 offset) 2)))))

(defmips bbit132 (:only :octeon) (:asm "bbit132" rs sa (b-rel offset)) (:doc "Branch on Bit Set (32..63)")
  (when (/= (logand (ash (reg gpr rs) (- (+ sa 32))) 1) 0)
    (branch-to (pc-rel (ash (sext 16 offset) 2)))))

(defmips synciobdma (:only :octeon) (:asm "synciobdma") (:doc "Synchronize IOBDMA") nil)
(defmips syncw      (:only :octeon) (:asm "syncw")      (:doc "Order Writes")       nil)
(defmips syncws     (:only :octeon) (:asm "syncws")     (:doc "Order Writes S")     nil)
(defmips syncs      (:only :octeon) (:asm "syncs")      (:doc "Order Loads/Stores") nil)

;;; ---- Octeon+ (IOCTP) Atomic Store-Add ----

(defmips saa (:only :octeon) (:asm "saa" rt rs) (:doc "Store Atomic Add Word")
  (with-vaddr (a (wrap 32 (reg gpr rs)) :store 4)
    (set-mem 32 a (wrap 32 (+ (mem 32 a) (reg gpr rt))))))

(defmips saad (:only :octeon) (:asm "saad" rt rs) (:doc "Store Atomic Add Doubleword")
  (with-vaddr (a (wrap 32 (reg gpr rs)) :store 8)
    (set-mem 64 a (wrap 64 (+ (mem 64 a) (reg gpr rt))))))

;;; ---- Octeon2 (IOCT2) Atomic Ops, Indexed Loads, Quad MAC, Cache Zero ----

(defmips lai (:only :octeon) (:asm "lai" rd rs) (:doc "Load Atomic Increment Word")
  (with-vaddr (a (wrap 32 (reg gpr rs)) :store 4)
    (let ((old (mem 32 a)))
      (set-mem 32 a (wrap 32 (1+ old)))
      (set-gpr32 rd old))))

(defmips laid (:only :octeon) (:asm "laid" rd rs) (:doc "Load Atomic Increment Doubleword")
  (with-vaddr (a (wrap 32 (reg gpr rs)) :store 8)
    (let ((old (mem 64 a)))
      (set-mem 64 a (wrap 64 (1+ old)))
      (set-reg gpr rd old))))

(defmips lad (:only :octeon) (:asm "lad" rd rs) (:doc "Load Atomic Decrement Word")
  (with-vaddr (a (wrap 32 (reg gpr rs)) :store 4)
    (let ((old (mem 32 a)))
      (set-mem 32 a (wrap 32 (1- old)))
      (set-gpr32 rd old))))

(defmips ladd (:only :octeon) (:asm "ladd" rd rs) (:doc "Load Atomic Decrement Doubleword")
  (with-vaddr (a (wrap 32 (reg gpr rs)) :store 8)
    (let ((old (mem 64 a)))
      (set-mem 64 a (wrap 64 (1- old)))
      (set-reg gpr rd old))))

(defmips las (:only :octeon) (:asm "las" rd rs) (:doc "Load Atomic Set Word")
  (with-vaddr (a (wrap 32 (reg gpr rs)) :store 4)
    (let ((old (mem 32 a)))
      (set-mem 32 a #xFFFFFFFF)
      (set-gpr32 rd old))))

(defmips lasd (:only :octeon) (:asm "lasd" rd rs) (:doc "Load Atomic Set Doubleword")
  (with-vaddr (a (wrap 32 (reg gpr rs)) :store 8)
    (let ((old (mem 64 a)))
      (set-mem 64 a #xFFFFFFFFFFFFFFFF)
      (set-reg gpr rd old))))

(defmips lac (:only :octeon) (:asm "lac" rd rs) (:doc "Load Atomic Clear Word")
  (with-vaddr (a (wrap 32 (reg gpr rs)) :store 4)
    (let ((old (mem 32 a)))
      (set-mem 32 a 0)
      (set-gpr32 rd old))))

(defmips lacd (:only :octeon) (:asm "lacd" rd rs) (:doc "Load Atomic Clear Doubleword")
  (with-vaddr (a (wrap 32 (reg gpr rs)) :store 8)
    (let ((old (mem 64 a)))
      (set-mem 64 a 0)
      (set-reg gpr rd old))))

(defmips laa (:only :octeon) (:asm "laa" rd rs rt) (:doc "Load Atomic Add Word")
  (with-vaddr (a (wrap 32 (reg gpr rs)) :store 4)
    (let ((old (mem 32 a)))
      (set-mem 32 a (wrap 32 (+ old (reg gpr rt))))
      (set-gpr32 rd old))))

(defmips laad (:only :octeon) (:asm "laad" rd rs rt) (:doc "Load Atomic Add Doubleword")
  (with-vaddr (a (wrap 32 (reg gpr rs)) :store 8)
    (let ((old (mem 64 a)))
      (set-mem 64 a (wrap 64 (+ old (reg gpr rt))))
      (set-reg gpr rd old))))

(defmips law (:only :octeon) (:asm "law" rd rs rt) (:doc "Load Atomic Swap Word")
  (with-vaddr (a (wrap 32 (reg gpr rs)) :store 4)
    (let ((old (mem 32 a)))
      (set-mem 32 a (wrap 32 (reg gpr rt)))
      (set-gpr32 rd old))))

(defmips lawd (:only :octeon) (:asm "lawd" rd rs rt) (:doc "Load Atomic Swap Doubleword")
  (with-vaddr (a (wrap 32 (reg gpr rs)) :store 8)
    (let ((old (mem 64 a)))
      (set-mem 64 a (reg gpr rt))
      (set-reg gpr rd old))))

(defmips zcb  (:only :octeon) (:asm "zcb" rs)  (:doc "Zero Cache Block Hint")   nil)
(defmips zcbt (:only :octeon) (:asm "zcbt" rs) (:doc "Zero Cache BlockHint T") nil)

(defmips lbx (:only :octeon) (:asm "lbx" rd rt rs) (:doc "Load Byte Indexed Signed")
  (with-vaddr (a (wrap 32 (+ (reg gpr rs) (sext 64 (reg gpr rt)))) :load 1)
    (set-reg gpr rd (wrap 64 (sext 8 (mem 8 a))))))

(defmips lbux (:only :octeon) (:asm "lbux" rd rt rs) (:doc "Load Byte Indexed Unsigned")
  (with-vaddr (a (wrap 32 (+ (reg gpr rs) (sext 64 (reg gpr rt)))) :load 1)
    (set-reg gpr rd (mem 8 a))))

(defmips lhx (:only :octeon) (:asm "lhx" rd rt rs) (:doc "Load Halfword Indexed Signed")
  (with-vaddr (a (wrap 32 (+ (reg gpr rs) (sext 64 (reg gpr rt)))) :load 2)
    (set-reg gpr rd (wrap 64 (sext 16 (mem 16 a))))))

(defmips lhux (:only :octeon) (:asm "lhux" rd rt rs) (:doc "Load Halfword Indexed Unsigned")
  (with-vaddr (a (wrap 32 (+ (reg gpr rs) (sext 64 (reg gpr rt)))) :load 2)
    (set-reg gpr rd (mem 16 a))))

(defmips lwx (:only :octeon) (:asm "lwx" rd rt rs) (:doc "Load Word Indexed Signed")
  (with-vaddr (a (wrap 32 (+ (reg gpr rs) (sext 64 (reg gpr rt)))) :load 4)
    (set-gpr32 rd (mem 32 a))))

(defmips lwux (:only :octeon) (:asm "lwux" rd rt rs) (:doc "Load Word Indexed Unsigned")
  (with-vaddr (a (wrap 32 (+ (reg gpr rs) (sext 64 (reg gpr rt)))) :load 4)
    (set-reg gpr rd (mem 32 a))))

(defmips ldx (:only :octeon) (:asm "ldx" rd rt rs) (:doc "Load Doubleword Indexed")
  (with-vaddr (a (wrap 32 (+ (reg gpr rs) (sext 64 (reg gpr rt)))) :load 8)
    (set-reg gpr rd (mem 64 a))))

;; UNVERIFIED QMAC exact saturation/rounding mode bits: 4x16-bit lane dot product into P0.
(defun oct-qmac (cpu rs-val rt-val)
  (declare (type mips cpu) (type (unsigned-byte 64) rs-val rt-val))
  (let ((acc 0))
    (declare (type (signed-byte 64) acc))
    (dotimes (i 4)
      (let* ((sh (* 16 i))
             (a (sext 16 (logand (ash rs-val (- sh)) #xFFFF)))
             (b (sext 16 (logand (ash rt-val (- sh)) #xFFFF))))
        (declare (type (unsigned-byte 8) sh) (type (signed-byte 64) a b))
        (setq acc (+ acc (* a b)))))
    (setf (mips-p0 cpu) (wrap 64 (+ (sext 64 (mips-p0 cpu)) acc))))
  0)

(defmips qmacs.00 (:only :octeon) (:asm "qmacs.00" rs rt) (:doc "Quad 16-bit MAC Signed 00 (UNVERIFIED)")
  (oct-qmac cpu (reg gpr rs) (reg gpr rt)))
(defmips qmacs.01 (:only :octeon) (:asm "qmacs.01" rs rt) (:doc "Quad 16-bit MAC Signed 01 (UNVERIFIED)")
  (oct-qmac cpu (reg gpr rs) (reg gpr rt)))
(defmips qmacs.02 (:only :octeon) (:asm "qmacs.02" rs rt) (:doc "Quad 16-bit MAC Signed 02 (UNVERIFIED)")
  (oct-qmac cpu (reg gpr rs) (reg gpr rt)))
(defmips qmacs.03 (:only :octeon) (:asm "qmacs.03" rs rt) (:doc "Quad 16-bit MAC Signed 03 (UNVERIFIED)")
  (oct-qmac cpu (reg gpr rs) (reg gpr rt)))
(defmips qmac.00  (:only :octeon) (:asm "qmac.00" rs rt)  (:doc "Quad 16-bit MAC 00 (UNVERIFIED)")
  (oct-qmac cpu (reg gpr rs) (reg gpr rt)))
(defmips qmac.01  (:only :octeon) (:asm "qmac.01" rs rt)  (:doc "Quad 16-bit MAC 01 (UNVERIFIED)")
  (oct-qmac cpu (reg gpr rs) (reg gpr rt)))
(defmips qmac.02  (:only :octeon) (:asm "qmac.02" rs rt)  (:doc "Quad 16-bit MAC 02 (UNVERIFIED)")
  (oct-qmac cpu (reg gpr rs) (reg gpr rt)))
(defmips qmac.03  (:only :octeon) (:asm "qmac.03" rs rt)  (:doc "Quad 16-bit MAC 03 (UNVERIFIED)")
  (oct-qmac cpu (reg gpr rs) (reg gpr rt)))

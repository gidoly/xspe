;;;; int.lisp - semantics of DXIL integer, bit, comparison, select and cast ops ([DXILSPEC], [LLVM37BC]).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Componentwise clauses (sem.lisp): A, B ... are one component of each
;;;; operand as (unsigned-byte w); W is the operand component width, RW the
;;;; result's. Every semantics body uses core's normalized vocabulary so that
;;;; isel and SAT (src/isel/prove.lisp) match and prove equivalences directly.

(in-package :isa.dxil)

;;; ---- LLVM 3.7 integer arithmetic ([LLVM37BC])

(defdxil add  (a b) (:int (w) (wrap w (+ a b))))
(defdxil sub  (a b) (:int (w) (wrap w (- a b))))
(defdxil mul  (a b) (:int (w) (wrap w (* a b))))

(defdxil udiv (a b)
  "Unsigned integer division. Undefined behavior if b = 0."
  (:int (w) (if (= b 0) (undefined-behavior) (floor a b))))

(defdxil sdiv (a b)
  "Signed integer division toward zero. Undefined behavior if b = 0 or INT_MIN / -1."
  (:int (w)
    (if (or (= b 0) (and (= a (ash 1 (1- w))) (= b (ones w))))
        (undefined-behavior)
        (wrap w (truncate (sext w a) (sext w b))))))

(defdxil urem (a b)
  "Unsigned integer remainder. Undefined behavior if b = 0."
  (:int (w) (if (= b 0) (undefined-behavior) (mod a b))))

(defdxil srem (a b)
  "Signed integer remainder (sign of dividend). Undefined behavior as sdiv."
  (:int (w)
    (if (or (= b 0) (and (= a (ash 1 (1- w))) (= b (ones w))))
        (undefined-behavior)
        (wrap w (rem (sext w a) (sext w b))))))

;;; ---- LLVM 3.7 bitwise and shifts ([LLVM37BC])

(defdxil and (a b)
  (:int (w) (logand a b))
  (:bool (w) (logand a b)))

(defdxil or (a b)
  (:int (w) (logior a b))
  (:bool (w) (logior a b)))

(defdxil xor (a b)
  (:int (w) (logxor a b))
  (:bool (w) (logxor a b)))

(defdxil shl (a b)
  "Shift left logical; poison (undefined) if shift >= W ([LLVM37BC])."
  (:int (w) (if (>= b w) (undefined w) (wrap w (ash a b)))))

(defdxil lshr (a b)
  "Logical shift right; poison (undefined) if shift >= W ([LLVM37BC])."
  (:int (w) (if (>= b w) (undefined w) (ash a (- b)))))

(defdxil ashr (a b)
  "Arithmetic shift right; poison (undefined) if shift >= W ([LLVM37BC])."
  (:int (w) (if (>= b w) (undefined w) (wrap w (ash (sext w a) (- b))))))

;;; ---- DXIL integer intrinsics ([DXILSPEC])

(defdxil imin (a b) (:int (w) (if (< (sext w b) (sext w a)) b a)))
(defdxil imax (a b) (:int (w) (if (< (sext w a) (sext w b)) b a)))
(defdxil umin (a b) (:int (w) (if (< b a) b a)))
(defdxil umax (a b) (:int (w) (if (< a b) b a)))

(defdxil imad (a b c) (:int (w) (wrap w (+ (wrap w (* a b)) c))))
(defdxil umad (a b c) (:int (w) (wrap w (+ (wrap w (* a b)) c))))

(defdxil bfrev (a)
  "Reverse bits of W-bit integer (dx.op.unary, opcode 30)."
  (:int (w) (bitrev w a)))

(defdxil countbits (a)
  "Population count (dx.op.unaryBits, opcode 31)."
  (:int (w rw) (popcnt w a)))

(defdxil firstbitlo (a)
  "Index of least-significant 1 bit from LSB; #xFFFFFFFF for 0 (dx.op.unaryBits, opcode 32)."
  (:int (w rw) :require (= w 32)
    (if (= a 0) (ones rw) (ctz w a))))

(defdxil firstbithi (a)
  "Index of most-significant 1 bit from MSB (clz); #xFFFFFFFF for 0 (dx.op.unaryBits, opcode 33)."
  (:int (w rw) :require (= w 32)
    (if (= a 0) (ones rw) (clz w a))))

(defdxil firstbitshi (a)
  "Index of most-significant non-sign bit from MSB (cls); #xFFFFFFFF for 0 and -1 (dx.op.unaryBits, opcode 34)."
  (:int (w rw) :require (= w 32)
    (let ((v (if (logbitp (1- w) a) (wrap w (lognot a)) a)))
      (if (= v 0) (ones rw) (clz w v)))))

;; DXIL bitfield extract/insert ([DXILSPEC]):
;; width = w5 & 31, offset = o5 & 31. If width = 0, ubfe/ibfe return 0 and
;; bfi returns base. If width + offset > w, width clamps to w - offset.
(defdxil ubfe (width offset a)
  "Unsigned bitfield extract (dx.op.tertiary, opcode 52)."
  (:int (w)
    (let ((bw (logand width 31))
          (bo (logand offset 31)))
      (if (= bw 0)
          0
          (let ((eff (if (> (+ bw bo) w) (- w bo) bw)))
            (bit-field a bo eff))))))

(defdxil ibfe (width offset a)
  "Signed bitfield extract (dx.op.tertiary, opcode 51)."
  (:int (w)
    (let ((bw (logand width 31))
          (bo (logand offset 31)))
      (if (= bw 0)
          0
          (let* ((eff (if (> (+ bw bo) w) (- w bo) bw))
                 (f (bit-field a bo eff)))
            (if (and (> eff 0) (logbitp (1- eff) f))
                (wrap w (- f (ash 1 eff)))
                f))))))

(defdxil bfi (width offset ins base)
  "Bitfield insert (dx.op.quaternary, opcode 53)."
  (:int (w)
    (let ((bw (logand width 31))
          (bo (logand offset 31)))
      (if (= bw 0)
          base
          (let ((eff (if (> (+ bw bo) w) (- w bo) bw)))
            (dpb ins (byte eff bo) base))))))

;;; ---- LLVM 3.7 integer comparisons ([LLVM37BC]): result is i1 (u1)

(defdxil icmp.eq  (a b) (:int (w) (b2i (= a b)))  (:bool (w) (b2i (= a b))))
(defdxil icmp.ne  (a b) (:int (w) (b2i (/= a b))) (:bool (w) (b2i (/= a b))))
(defdxil icmp.ugt (a b) (:int (w) (b2i (> a b))))
(defdxil icmp.uge (a b) (:int (w) (b2i (>= a b))))
(defdxil icmp.ult (a b) (:int (w) (b2i (< a b))))
(defdxil icmp.ule (a b) (:int (w) (b2i (<= a b))))
(defdxil icmp.sgt (a b) (:int (w) (b2i (> (sext w a) (sext w b)))))
(defdxil icmp.sge (a b) (:int (w) (b2i (>= (sext w a) (sext w b)))))
(defdxil icmp.slt (a b) (:int (w) (b2i (< (sext w a) (sext w b)))))
(defdxil icmp.sle (a b) (:int (w) (b2i (<= (sext w a) (sext w b)))))

;;; ---- selection and casts ([LLVM37BC])

(defdxil select (c a b)
  "Select a if i1 condition c is 1, else b."
  (:expand (rt ts lits)
    (declare (ignore lits))
    (multiple-value-bind (cc cw cn) (dxil-comp (first ts))
      (declare (ignore cw))
      (unless (eq cc :bool)
        (error "select: first operand must be i1, got ~S" (first ts)))
      (if (= cn 1)
          `(if (= c 1) a b)
          (let ((rw (nth-value 1 (dxil-comp rt))))
            `(dxil-vmap ,cn ,rw (1 ,rw ,rw) (lambda (c a b) (if (= c 1) a b)) c a b))))))

(defdxil trunc (a)
  (:int (w rw) :require (< rw w) (wrap rw a)))

(defdxil zext (a)
  (:int (w rw) :require (> rw w) (wrap rw a))
  (:bool (w rw) (wrap rw a)))

(defdxil sext (a)
  (:int (w rw) :require (> rw w) (wrap rw (sext w a)))
  (:bool (w rw) (if (= a 1) (ones rw) 0)))

(defdxil bitcast (a)
  (:expand (rt ts lits)
    (declare (ignore lits))
    (unless (= (dxil-type-bits rt) (dxil-type-bits (first ts)))
      (error "bitcast: ~S and ~S differ in bit width" rt (first ts)))
    'a))

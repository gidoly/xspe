;;;; range_bounds.lisp - exact signed*unsigned width, direct DOTIMES, and static AREF bounds elision
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Tests Slice 1 generalised lowering passes in tools/btil/src/lower.c:
;;   1. arith2 signed(A) * unsigned(B) exact A+B width (<= 64 bits, no u128/mul_s64x64).
;;   2. lw_dotimes_direct: trap-free counter increment, signed negative/zero counts,
;;      result form seeing var == max(count, 0) with has_hi cleared, early RETURN,
;;      mutated-var fallback, inner LET shadowing, and TAGBODY/GO inside body.
;;   3. aref_index_expr: unified static bounds-check elision for both reads and (setf aref)
;;      (pure const, narrow unsigned 2^bits <= n, non-power-of-two const DOTIMES via has_hi),
;;      side-effect preservation in index form, and retained kit_index on dynamic indices.
(in-package :core)

(defvar *rb-arr10* (make-array 10 :element-type '(unsigned-byte 32) :initial-element 0))
(declaim (type (simple-array (unsigned-byte 32) (10)) *rb-arr10*))
(defvar *rb-arr16* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(declaim (type (simple-array (unsigned-byte 32) (16)) *rb-arr16*))
(defvar *rb-arr256* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(declaim (type (simple-array (unsigned-byte 32) (256)) *rb-arr256*))
(defvar *rb-side* 0)
(declaim (type (unsigned-byte 32) *rb-side*))

;;; ---- 1. Exact signed(A) * unsigned(B) width (int32 * uint32 -> int64, no mul_s64x64) ----

(defun rb-mul-s32-u32 (a b)
  (declare (type (signed-byte 32) a) (type (unsigned-byte 32) b))
  (* a b))

(defun rb-mul-index-loop (out n)
  (declare (type (signed-byte 32) out) (type (unsigned-byte 32) n))
  (let ((acc 0))
    (declare (type (unsigned-byte 32) acc))
    (dotimes (j n acc)
      (let ((idx (+ (* out n) j)))
        (setq acc (wrap 32 (+ acc (aref *rb-arr256* idx))))))))

;;; ---- 2. Direct DOTIMES lowering & soundness guardrails -----------------------------------

(defun rb-dotimes-u4 (n)
  (declare (type (unsigned-byte 4) n))
  (let ((acc 0))
    (declare (type (unsigned-byte 32) acc))
    (dotimes (i n acc)
      (setq acc (wrap 32 (+ acc i 1))))))

(defun rb-dotimes-u34 (n)
  (declare (type (unsigned-byte 32) n))
  (let ((acc 0))
    (declare (type (unsigned-byte 32) acc))
    (dotimes (i (* n 2) acc)
      (setq acc (wrap 32 (+ acc (wrap 32 i)))))))

(defun rb-dotimes-signed-result (n)
  (declare (type (signed-byte 32) n))
  (dotimes (i n i)
    (setf (aref *rb-arr16* (logand i 15)) (wrap 32 (+ i 100)))))

(defun rb-dotimes-early-return (n target)
  (declare (type (unsigned-byte 32) n target))
  (dotimes (i n 999)
    (when (= i target)
      (return (wrap 32 (+ i 50))))))

(defun rb-dotimes-mutated (n)
  (declare (type (unsigned-byte 32) n))
  (let ((acc 0))
    (declare (type (unsigned-byte 32) acc))
    (dotimes (i n acc)
      (setq acc (wrap 32 (+ acc i)))
      (incf i))))

(defun rb-dotimes-shadowed (n)
  (declare (type (unsigned-byte 32) n))
  (let ((acc 0))
    (declare (type (unsigned-byte 32) acc))
    (dotimes (i n acc)
      (let ((i 7))
        (declare (type (unsigned-byte 32) i))
        (setq i (+ i 1))
        (setq acc (wrap 32 (+ acc i))))
      (setq acc (wrap 32 (+ acc i))))))

(defun rb-dotimes-go (n)
  (declare (type (unsigned-byte 32) n))
  (let ((acc 0))
    (declare (type (unsigned-byte 32) acc))
    (dotimes (i n acc)
      (when (= (logand i 1) 1)
        (go skip))
      (setq acc (wrap 32 (+ acc i)))
     skip)))

(defun rb-dotimes-count-return (flag)
  (declare (type (unsigned-byte 8) flag))
  (dotimes (i (if (/= flag 0) (return 42) 10) i)
    (setf (aref *rb-arr16* (logand i 15)) i)))

(defun rb-dotimes-u64 (n)
  (declare (type (unsigned-byte 64) n))
  (let ((acc 0))
    (declare (type (unsigned-byte 32) acc))
    (dotimes (i n acc)
      (setq acc (wrap 32 (+ acc (wrap 32 i)))))))

(defun rb-dotimes-decf (n)
  (declare (type (unsigned-byte 32) n))
  (let ((acc 0) (once 1))
    (declare (type (unsigned-byte 32) acc once))
    (dotimes (i n acc)
      (setq acc (wrap 32 (+ acc i)))
      (when (and (= i 2) (= once 1))
        (setq once 0)
        (decf i)))))

(defun rb-dotimes-mvsetq (n)
  (declare (type (unsigned-byte 32) n))
  (let ((acc 0) (dummy 0))
    (declare (type (unsigned-byte 32) acc dummy))
    (dotimes (i n acc)
      (setq acc (wrap 32 (+ acc i)))
      (multiple-value-setq (i dummy) (values (wrap 32 (+ i 1)) 0)))))

(defun rb-aref-bot-idx (flag)
  (declare (type (unsigned-byte 8) flag))
  (dotimes (i 4 0)
    (when (and (/= flag 0) (= i 2))
      (aref *rb-arr16* (return 77)))))

(defun rb-aref-signed-idx (k)
  (declare (type (signed-byte 4) k))
  (aref *rb-arr16* k))

;;; ---- 3. Unified static AREF bounds-check elision (reads & setf) --------------------------

(defun rb-aref-elide-const-and-narrow (k4 k8)
  (declare (type (unsigned-byte 4) k4) (type (unsigned-byte 8) k8))
  (setf (aref *rb-arr16* 7) 777)
  (setf (aref *rb-arr16* k4) 444)
  (setf (aref *rb-arr256* k8) 888)
  (wrap 32 (+ (aref *rb-arr16* 7) (aref *rb-arr16* k4) (aref *rb-arr256* k8))))

(defun rb-aref-const-dotimes-10 ()
  ;; 10 is not a power of 2 (4-bit i has 2^4 = 16 > 10), so elision relies on v->has_hi.
  (dotimes (i 10)
    (setf (aref *rb-arr10* i) (wrap 32 (* (+ i 1) 3))))
  (let ((acc 0))
    (declare (type (unsigned-byte 32) acc))
    (dotimes (i 10 acc)
      (setq acc (wrap 32 (+ acc (aref *rb-arr10* i)))))))

(defun rb-aref-result-sees-end ()
  ;; Result form sees i == 10 (has_hi cleared); dynamic read of *rb-arr16* at i stays checked.
  (dotimes (i 10 (aref *rb-arr16* i))
    (setf (aref *rb-arr10* i) i)))

(defun rb-aref-side-effect ()
  (setf (aref *rb-arr16* 3) 321)
  (aref *rb-arr16* (progn (incf *rb-side*) 3)))

(defun rb-say (what v)
  (declare (type (unsigned-byte 32) v))
  (host-write-string what) (host-write-udec v) (host-newline))

(define-entry main "main" ()
  ;; 1. signed * unsigned exact 64-bit product at extremes
  (let* ((pmin (rb-mul-s32-u32 (- #x80000000) #xFFFFFFFF))
         (pmax (rb-mul-s32-u32 #x7FFFFFFF #xFFFFFFFF))
         (pneg (rb-mul-s32-u32 -1 #xFFFFFFFF))
         (pzero (rb-mul-s32-u32 (- #x80000000) 0)))
    (rb-say "mul pmin lo=" (wrap 32 pmin))
    (rb-say "mul pmin hi=" (wrap 32 (ash pmin -32)))
    (rb-say "mul pmax lo=" (wrap 32 pmax))
    (rb-say "mul pmax hi=" (wrap 32 (ash pmax -32)))
    (rb-say "mul pneg=" (if (= pneg (- #xFFFFFFFF)) 1 0))
    (rb-say "mul pzero=" (if (= pzero 0) 1 0)))
  (dotimes (i 256) (setf (aref *rb-arr256* i) i))
  (rb-say "mul idx loop=" (rb-mul-index-loop 3 4))
  ;; 2. Direct DOTIMES lowering
  (rb-say "dotimes u4=" (rb-dotimes-u4 15))
  (rb-say "dotimes u34=" (rb-dotimes-u34 5))
  (rb-say "dotimes neg=" (rb-dotimes-signed-result -5))
  (rb-say "dotimes zero=" (rb-dotimes-signed-result 0))
  (rb-say "dotimes pos=" (rb-dotimes-signed-result 6))
  (rb-say "dotimes ret hit=" (rb-dotimes-early-return 10 4))
  (rb-say "dotimes ret miss=" (rb-dotimes-early-return 10 20))
  (rb-say "dotimes mutated=" (rb-dotimes-mutated 10))
  (rb-say "dotimes shadowed=" (rb-dotimes-shadowed 5))
  (rb-say "dotimes go=" (rb-dotimes-go 10))
  (setf (aref *rb-arr16* 0) 1)
  (rb-say "dotimes count ret1=" (rb-dotimes-count-return (wrap 8 (aref *rb-arr16* 0))))
  (setf (aref *rb-arr16* 0) 0)
  (rb-say "dotimes count ret0=" (rb-dotimes-count-return (wrap 8 (aref *rb-arr16* 0))))
  (rb-say "dotimes u64=" (rb-dotimes-u64 6))
  (rb-say "dotimes decf=" (rb-dotimes-decf 5))
  (rb-say "dotimes mvsetq=" (rb-dotimes-mvsetq 10))
  (setf (aref *rb-arr16* 0) 1)
  (rb-say "aref bot idx=" (rb-aref-bot-idx (wrap 8 (aref *rb-arr16* 0))))
  (setf (aref *rb-arr16* 3) 333)
  (rb-say "aref signed idx=" (rb-aref-signed-idx 3))
  ;; 3. Unified AREF static bounds elision
  (rb-say "aref elide=" (rb-aref-elide-const-and-narrow 5 200))
  (rb-say "aref dotimes10=" (rb-aref-const-dotimes-10))
  (setf (aref *rb-arr16* 10) 1010)
  (rb-say "aref result end=" (rb-aref-result-sees-end))
  (setq *rb-side* 0)
  (rb-say "aref side val=" (rb-aref-side-effect))
  (rb-say "aref side cnt=" *rb-side*)
  0)

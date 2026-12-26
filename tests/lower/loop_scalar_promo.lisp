;;;; loop_scalar_promo.lisp - loop-invariant array-element scalar promotion
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Tests loop_scalar_promo_rewrite in tools/btil/src/lower.c (Issue #5319):
;;;;   1. Normal read-only and read-write promotion across DOTIMES (global, local,
;;;;      single parameter array, macrolet/let index aliases, narrow u8/s32/f32).
;;;;   2. Zero-trip (n = 0) and untaken-branch trap safety with out-of-bounds index.
;;;;   3. Early RETURN and enclosing RETURN-FROM exit writeback (incl. multiple values
;;;;      and DOTIMES result form referencing the loop index).
;;;;   4. Aliasing bailout: distinct bases on written array (x = y), variant index
;;;;      alongside invariant index, and two aliased parameter arrays.
;;;;   5. Impure callee bailout: callee mutating/reading the array inside the loop.
(in-package :core)

(defvar *lsp-s32* (make-array 32 :element-type '(signed-byte 32) :initial-element 0))
(declaim (type (simple-array (signed-byte 32) (32)) *lsp-s32*))
(defvar *lsp-ro* (make-array 32 :element-type '(signed-byte 32) :initial-element 0))
(declaim (type (simple-array (signed-byte 32) (32)) *lsp-ro*))
(defvar *lsp-ro2* (make-array 32 :element-type '(signed-byte 32) :initial-element 0))
(declaim (type (simple-array (signed-byte 32) (32)) *lsp-ro2*))
(defvar *lsp-u8* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(declaim (type (simple-array (unsigned-byte 8) (16)) *lsp-u8*))
(defvar *lsp-f32* (make-array 16 :element-type 'single-float :initial-element 0.0))
(declaim (type (simple-array single-float (16)) *lsp-f32*))
(defvar *lsp-side* (make-array 16 :element-type '(signed-byte 32) :initial-element 0))
(declaim (type (simple-array (signed-byte 32) (16)) *lsp-side*))
(defvar *lsp-ring* (make-array 64 :element-type '(signed-byte 32) :initial-element 0))
(declaim (type (simple-array (signed-byte 32) (64)) *lsp-ring*))
(defvar *lsp-cond-w* (make-array 8 :element-type '(signed-byte 32) :initial-element 0))
(declaim (type (simple-array (signed-byte 32) (8)) *lsp-cond-w*))
(defvar *lsp-narrow* (make-array 8 :element-type '(signed-byte 32) :initial-element 0))
(declaim (type (simple-array (signed-byte 32) (8)) *lsp-narrow*))

(defun lsp-pure-mix (a b)
  (declare (type (signed-byte 32) a b))
  (wrap 32 (+ (* a 3) (ash b 1) 7)))

(defun lsp-impure-bump (idx)
  (declare (type (unsigned-byte 32) idx))
  (setf (aref *lsp-side* idx) (+ (aref *lsp-side* idx) 10))
  (aref *lsp-side* idx))

;;; ---- 1. Positive: normal read-write & read-only promotion with macrolet alias ----

(defun lsp-promo-basic (base n)
  "Promotes *lsp-s32*[base+0], *lsp-s32*[base+1], *lsp-ro*[base+0] through macrolet."
  (declare (type (unsigned-byte 32) base n))
  (macrolet ((step-slot (k delta)
               `(let ((llv ,k))
                  (let ((v (aref *lsp-s32* llv)))
                    (declare (type (signed-byte 32) v))
                    (setf (aref *lsp-s32* llv) (lsp-pure-mix v ,delta))))))
    (dotimes (i n (+ (aref *lsp-s32* base) (aref *lsp-s32* (+ base 1))))
      (let ((lim (aref *lsp-ro* base)))
        (declare (type (signed-byte 32) lim))
        (step-slot (+ base 0) (+ lim (the (signed-byte 32) i)))
        (step-slot (+ base 1) (- lim (the (signed-byte 32) i)))
        ;; Variant access on a distinct array *lsp-ring* must not block *lsp-s32*/*lsp-ro*
        (setf (aref *lsp-ring* (logand i 63)) (aref *lsp-s32* base))))))

(defun lsp-promo-narrow-u8 (idx n)
  "Narrow u8 truncation on promoted scalar must match array store truncation."
  (declare (type (unsigned-byte 32) idx n))
  (let ((acc 0))
    (declare (type (unsigned-byte 32) acc))
    (dotimes (i n acc)
      (setf (aref *lsp-u8* idx) (logand (+ (aref *lsp-u8* idx) 73) #xFF))
      (setq acc (+ acc (aref *lsp-u8* idx))))))

(defun lsp-promo-f32 (idx n)
  (declare (type (unsigned-byte 32) idx n))
  (dotimes (i n (aref *lsp-f32* idx))
    (setf (aref *lsp-f32* idx) (+ (aref *lsp-f32* idx) 0.25))))

;;; ---- 2. Positive: early RETURN & enclosing RETURN-FROM writeback -----------------

(defun lsp-promo-early-return (base n stop)
  "Early RETURN from DOTIMES must write back promoted scalars before returning."
  (declare (type (unsigned-byte 32) base n stop))
  (dotimes (i n (+ i (aref *lsp-s32* base)))
    (setf (aref *lsp-s32* base) (+ (aref *lsp-s32* base) 5))
    (setf (aref *lsp-s32* (+ base 1)) (+ (aref *lsp-s32* (+ base 1)) 11))
    (when (= i stop)
      (return (+ (aref *lsp-s32* base) 1000)))))

(defun lsp-promo-return-from (base n stop)
  "Enclosing RETURN-FROM inside DOTIMES must write back promoted scalars."
  (declare (type (unsigned-byte 32) base n stop))
  (dotimes (i n)
    (setf (aref *lsp-s32* base) (+ (aref *lsp-s32* base) 3))
    (when (= i stop)
      (return-from lsp-promo-return-from (values (aref *lsp-s32* base) i))))
  (values (aref *lsp-s32* base) n))

;;; ---- 3. Negative: aliasing bailouts ----------------------------------------------

(defun lsp-alias-two-bases (x y n)
  "Two distinct base vars on the same written array may alias (x = y): must bail."
  (declare (type (unsigned-byte 32) x y n))
  (dotimes (i n (+ (aref *lsp-s32* x) (aref *lsp-s32* y)))
    (setf (aref *lsp-s32* x) (+ (aref *lsp-s32* x) 1))
    (setf (aref *lsp-s32* y) (+ (aref *lsp-s32* y) 2))))

(defun lsp-alias-variant-idx (idx n)
  "Variant index i alongside invariant idx on same written array: must bail."
  (declare (type (unsigned-byte 32) idx n))
  (dotimes (i n (aref *lsp-s32* idx))
    (setf (aref *lsp-s32* idx) (+ (aref *lsp-s32* idx) 1))
    (setf (aref *lsp-s32* (logand i 7)) (+ (aref *lsp-s32* (logand i 7)) 10))))

(defun lsp-alias-param-arrs (a b idx n)
  "Two parameter arrays may alias when caller passes the same array: must bail."
  (declare (type (simple-array (signed-byte 32) (16)) a b)
           (type (unsigned-byte 32) idx n))
  (dotimes (i n (+ (aref a idx) (aref b idx)))
    (setf (aref a idx) (+ (aref a idx) 1))
    (setf (aref b idx) (+ (aref b idx) 4))))

;;; ---- 4. Negative: impure call bailout --------------------------------------------

(defun lsp-impure-call (idx n)
  "Callee mutates *lsp-side*: must bail so loop and callee stay coherent."
  (declare (type (unsigned-byte 32) idx n))
  (let ((acc 0))
    (declare (type (signed-byte 32) acc))
    (dotimes (i n acc)
      (setf (aref *lsp-side* idx) (+ (aref *lsp-side* idx) 1))
      (setq acc (+ acc (lsp-impure-bump idx))))))

;;; ---- 5. Trap safety: zero-trip and untaken branch with OOB index -----------------

(defun lsp-zero-trip-oob (idx n)
  (declare (type (unsigned-byte 32) idx n))
  (dotimes (i n 77)
    (setf (aref *lsp-s32* idx) (+ (aref *lsp-s32* idx) 1))))

(defun lsp-untaken-branch-oob (idx n flag)
  (declare (type (unsigned-byte 32) idx n flag))
  (let ((acc 0))
    (declare (type (signed-byte 32) acc))
    (dotimes (i n acc)
      (when (= flag 1)
        (setf (aref *lsp-s32* idx) (+ (aref *lsp-s32* idx) 1)))
      (setq acc (+ acc 1)))))

;;; ---- 6. Audit regressions: guard-before-access, local alias, shadowing, non-sym arr, MV return ----

(defun lsp-when-return-oob (idx n)
  "Early RETURN inside WHEN guards OOB access: must not hoist load before guard."
  (declare (type (unsigned-byte 32) idx n))
  (dotimes (i n 11)
    (when (>= idx 32)
      (return 99))
    (setf (aref *lsp-s32* idx) (+ (aref *lsp-s32* idx) 1))))

(defun lsp-alias-local-arr (idx n)
  "Two local bindings to the same array (b = a): must bail."
  (declare (type (unsigned-byte 32) idx n))
  (let ((a (make-array 16 :element-type '(signed-byte 32) :initial-element 0)))
    (declare (type (simple-array (signed-byte 32) (16)) a))
    (setf (aref a idx) 5)
    (let ((b a))
      (declare (type (simple-array (signed-byte 32) (16)) b))
      (dotimes (i n (+ (aref a idx) (aref b idx)))
        (setf (aref a idx) (+ (aref a idx) 2))
        (setf (aref b idx) (+ (aref b idx) 3))))))

(defun lsp-let-shadow-idx (base n)
  "Parallel LET shadowing: x binds outer loop var i while inner i shadows it with base."
  (declare (type (unsigned-byte 32) base n))
  (dotimes (i n (+ (aref *lsp-s32* 0) (aref *lsp-s32* 1) (aref *lsp-s32* 2) (aref *lsp-s32* 3)))
    (let ((x i)
          (i base))
      (declare (type (unsigned-byte 32) x i))
      (setf (aref *lsp-s32* x) (+ (aref *lsp-s32* x) i 1)))))

(defun lsp-nonsym-arr (idx n)
  "Non-symbol array expression in AREF containing a promoted read must be walked & rewritten."
  (declare (type (unsigned-byte 32) idx n))
  (let ((acc 0))
    (declare (type (signed-byte 32) acc))
    (dotimes (i n acc)
      (setf (aref *lsp-s32* idx) (+ (aref *lsp-s32* idx) 1))
      (setq acc (+ acc (aref (if (= (logand (aref *lsp-s32* idx) 1) 1) *lsp-ro* *lsp-ro2*) 0))))))

(defun lsp-pure-divmod (a b)
  (declare (type (signed-byte 32) a b))
  (values (floor a b) (mod a b)))

(defun lsp-mv-return-from (base n stop)
  "Early RETURN-FROM returning a multi-value call or IF must preserve all values."
  (declare (type (unsigned-byte 32) base n stop))
  (dotimes (i n)
    (setf (aref *lsp-s32* base) (+ (aref *lsp-s32* base) 7))
    (when (= i stop)
      (return-from lsp-mv-return-from
        (if (= (logand (aref *lsp-s32* base) 1) 1)
            (lsp-pure-divmod (aref *lsp-s32* base) 5)
            (values 0 0)))))
  (values (aref *lsp-s32* base) 0))

;;; ---- 7. Soundness regressions: narrowing casts, impure &optional default, cond write ----

(defun lsp-narrow-let-idx (base n)
  "Narrowing (declare (type (unsigned-byte 8) k)) on index alias must NOT alias k."
  (declare (type (unsigned-byte 8) base)
           (type (unsigned-byte 32) n))
  (dotimes (i n (aref *lsp-narrow* 1))
    (let ((k (+ base 1)))
      (declare (type (unsigned-byte 8) k))
      (setf (aref *lsp-narrow* k) (+ (aref *lsp-narrow* k) 3)))))

(defun lsp-narrow-the-idx (base n)
  "Narrowing (the (unsigned-byte 8) (+ base 1)) wraps 255+1 -> 0."
  (declare (type (unsigned-byte 8) base)
           (type (unsigned-byte 32) n))
  (dotimes (i n (aref *lsp-s32* 0))
    (setf (aref *lsp-s32* (the (unsigned-byte 8) (+ base 1)))
          (+ (aref *lsp-s32* 0) 5))))

(defun lsp-opt-impure (x &optional (y (lsp-impure-bump 0)))
  (declare (type (signed-byte 32) x y))
  (+ x y))

(defun lsp-impure-opt-default (n)
  "Callee with impure &optional default initform must block promotion."
  (declare (type (unsigned-byte 32) n))
  (let ((acc 0))
    (declare (type (signed-byte 32) acc))
    (dotimes (i n acc)
      (setf (aref *lsp-side* 0) (+ (aref *lsp-side* 0) 1))
      (setq acc (+ acc (lsp-opt-impure (the (signed-byte 32) i)))))))

(defun lsp-cond-write-inbounds (n flag)
  "Conditional write to statically in-bounds slot must NOT be promoted (no speculative writeback)."
  (declare (type (unsigned-byte 32) n flag))
  (dotimes (i n (aref *lsp-cond-w* 0))
    (when (= flag 1)
      (setf (aref *lsp-cond-w* 0) 42))))

(defun lsp-poly-inc (arr idx n)
  "Polymorphic function specialised on both u8 and s32 arrays (per-spec MEMO_LSP_RES)."
  (declare (type (unsigned-byte 32) idx n))
  (dotimes (i n (aref arr idx))
    (setf (aref arr idx) (+ (aref arr idx) 1))))

(defun lsp-poly-copy (src dst idx n)
  "Polymorphic read+write specialised on both u8 and single-float arrays."
  (declare (type (unsigned-byte 32) idx n))
  (dotimes (i n (aref dst idx))
    (setf (aref dst idx) (aref src idx))))

(define-entry main "main" ()
  (let ((ok t))
    ;; 1. Basic promotion + macrolet alias
    (setf (aref *lsp-s32* 4) 10 (aref *lsp-s32* 5) 20 (aref *lsp-ro* 4) 3)
    (let ((r (lsp-promo-basic 4 8)))
      (format t "basic=~D s4=~D s5=~D r7=~D~%" r (aref *lsp-s32* 4) (aref *lsp-s32* 5) (aref *lsp-ring* 7)))
    ;; 2. Narrow u8 truncation
    (setf (aref *lsp-u8* 2) 200)
    (let ((r (lsp-promo-narrow-u8 2 10)))
      (format t "u8=~D end=~D~%" r (aref *lsp-u8* 2)))
    ;; 3. Single-float
    (setf (aref *lsp-f32* 1) 1.5)
    (let ((r (lsp-promo-f32 1 12)))
      (format t "f32=~D~%" (truncate (* r 100.0))))
    ;; 4. Early RETURN writeback (both early hit and normal exit)
    (setf (aref *lsp-s32* 6) 1 (aref *lsp-s32* 7) 2)
    (let ((r1 (lsp-promo-early-return 6 10 3)))
      (format t "eret=~D s6=~D s7=~D~%" r1 (aref *lsp-s32* 6) (aref *lsp-s32* 7)))
    (setf (aref *lsp-s32* 6) 1 (aref *lsp-s32* 7) 2)
    (let ((r2 (lsp-promo-early-return 6 5 99)))
      (format t "nret=~D s6=~D s7=~D~%" r2 (aref *lsp-s32* 6) (aref *lsp-s32* 7)))
    ;; 5. Enclosing RETURN-FROM writeback (multiple values)
    (setf (aref *lsp-s32* 8) 10)
    (multiple-value-bind (v k) (lsp-promo-return-from 8 10 4)
      (format t "rf=~D,~D s8=~D~%" v k (aref *lsp-s32* 8)))
    ;; 6. Aliasing bailouts
    (setf (aref *lsp-s32* 9) 5)
    (let ((ra (lsp-alias-two-bases 9 9 6)))
      (format t "alias2=~D s9=~D~%" ra (aref *lsp-s32* 9)))
    (dotimes (k 8) (setf (aref *lsp-s32* k) 0))
    (let ((rv (lsp-alias-variant-idx 3 8)))
      (format t "aliasv=~D s3=~D~%" rv (aref *lsp-s32* 3)))
    (let ((la (make-array 16 :element-type '(signed-byte 32) :initial-element 0)))
      (declare (type (simple-array (signed-byte 32) (16)) la))
      (setf (aref la 2) 7)
      (let ((rp (lsp-alias-param-arrs la la 2 5)))
        (format t "aliasp=~D la2=~D~%" rp (aref la 2))))
    ;; 7. Impure call bailout
    (setf (aref *lsp-side* 3) 0)
    (let ((ri (lsp-impure-call 3 5)))
      (format t "impure=~D side3=~D~%" ri (aref *lsp-side* 3)))
    ;; 8. Trap safety (n = 0 and untaken branch with OOB idx = 999)
    (let ((rz (lsp-zero-trip-oob 999 0))
          (ru (lsp-untaken-branch-oob 999 5 0)))
      (format t "trap=~D,~D~%" rz ru))
    ;; 9. Audit #1: WHEN+RETURN bounds guard before array access
    (setf (aref *lsp-s32* 10) 3)
    (let ((rw1 (lsp-when-return-oob 999 5))
          (rw2 (lsp-when-return-oob 10 5)))
      (format t "wret=~D,~D s10=~D~%" rw1 rw2 (aref *lsp-s32* 10)))
    ;; 10. Audit #2: local array aliasing (let ((b a)) ...)
    (format t "aliasl=~D~%" (lsp-alias-local-arr 2 4))
    ;; 11. Audit #3: parallel LET shadowing (let ((x i) (i base)) ...)
    (dotimes (k 4) (setf (aref *lsp-s32* k) 0))
    (setf (aref *lsp-s32* 10) 0)
    (let ((rs (lsp-let-shadow-idx 10 4)))
      (format t "shadow=~D s0=~D s10=~D~%" rs (aref *lsp-s32* 0) (aref *lsp-s32* 10)))
    ;; 12. Audit #4: non-symbol arr in AREF
    (setf (aref *lsp-s32* 12) 0 (aref *lsp-ro* 0) 10 (aref *lsp-ro2* 0) 100)
    (let ((rn (lsp-nonsym-arr 12 4)))
      (format t "nsarr=~D s12=~D~%" rn (aref *lsp-s32* 12)))
    ;; 13. Audit #5: early RETURN-FROM preserving multiple values from FLOOR
    (setf (aref *lsp-s32* 13) 3)
    (multiple-value-bind (q rem) (lsp-mv-return-from 13 10 3)
      (format t "mvrf=~D,~D s13=~D~%" q rem (aref *lsp-s32* 13)))
    ;; 14. Soundness #1: narrowing integer casts on index aliases (let declare & the)
    (setf (aref *lsp-narrow* 1) 10)
    (let ((r1 (lsp-narrow-let-idx 0 4)))
      (format t "nlet=~D n1=~D~%" r1 (aref *lsp-narrow* 1)))
    (setf (aref *lsp-s32* 0) 10)
    (let ((r2 (lsp-narrow-the-idx 255 4)))
      (format t "nthe=~D s0=~D~%" r2 (aref *lsp-s32* 0)))
    ;; 15. Soundness #2: impure &optional default-value expression blocks promotion
    (setf (aref *lsp-side* 0) 0)
    (let ((ro (lsp-impure-opt-default 4)))
      (format t "optimp=~D side0=~D~%" ro (aref *lsp-side* 0)))
    ;; 16. Soundness #3: conditional write to in-bounds slot must not promote/speculate
    (setf (aref *lsp-cond-w* 0) 7)
    (let ((rc0 (lsp-cond-write-inbounds 5 0))
          (rc1 (lsp-cond-write-inbounds 5 1)))
      (format t "condw=~D,~D cw0=~D~%" rc0 rc1 (aref *lsp-cond-w* 0)))
    ;; 17. Soundness #4: cross-specialisation MEMO_LSP_RES isolation (u8 vs s32 & f32)
    (setf (aref *lsp-u8* 3) 10 (aref *lsp-s32* 14) 1000 (aref *lsp-f32* 2) 2.5)
    (let ((pu (lsp-poly-inc *lsp-u8* 3 5))
          (ps (lsp-poly-inc *lsp-s32* 14 5))
          (cu (lsp-poly-copy *lsp-u8* *lsp-u8* 3 4))
          (cf (lsp-poly-copy *lsp-f32* *lsp-f32* 2 4)))
      (format t "poly=~D,~D,~D,~D~%" pu ps cu (truncate (* cf 10.0)))))
  0)

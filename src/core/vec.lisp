;;;; vec.lisp - 128-bit vector values and their lanes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A vector register value is a v128, an (unsigned-byte 128); a v256 (a ymm)
;;;; and a v512 (a zmm, ctil's <prefix>_u512) are the wider classes, integers
;;;; as wide: their bit operations are also the GF(2) maps a solver reads
;;;; (LOGXOR is addition, LOGAND with a constant a projection). Lanes are
;;;; numbered big-endian, as both Cell manuals do: lane 0 of width w is the
;;;; most significant w bits. Lane-wise operations are written with VMAP or
;;;; VLANES: those are the canonical forms that ctil matches against host
;;;; vector operations (x86 SSE/AVX, SPIR-V vector ops), so write a lane-wise
;;;; operation with them rather than with hand-made shifts.

(in-package :core)

(deftype v128 () '(unsigned-byte 128))
(deftype v256 () '(unsigned-byte 256))
(deftype v512 () '(unsigned-byte 512))

;; lane i (0 = most significant) of width w of the v128 v
(defmacro lane (w v i)
  `(ldb (byte ,w (* ,w (- ,(1- (floor 128 w)) ,i))) ,v))

;; v with lane i of width w replaced by x (truncated to w bits)
(defmacro set-lane (w v i x)
  `(dpb ,x (byte ,w (* ,w (- ,(1- (floor 128 w)) ,i))) ,v))

;; (vlanes w (i) expr): the v128 whose lane i (width w) is (wrap w expr)
(defmacro vlanes (w (i) expr)
  `(logior ,@(loop for k below (floor 128 w)
                   collect `(ash (ldb (byte ,w 0) (let ((,i ,k)) (declare (ignorable ,i)) ,expr))
                                 ,(* w (- (floor 128 w) 1 k))))))

;; (vmap w (lambda (a b ...) expr) va vb ...): apply expr lane-wise; each
;; argument is bound to the lane value as (unsigned-byte w)
(defmacro vmap (w fn &rest vectors)
  (unless (and (consp fn) (eq (car fn) 'lambda))
    (error "VMAP wants a literal (lambda ...), got ~S" fn))
  (let ((vars (loop for v in vectors collect (gensym "V")))
        (i (gensym "I")))
    `(let ,(mapcar #'list vars vectors)
       (vlanes ,w (,i)
         (let ,(mapcar (lambda (p v) `(,p (lane ,w ,v ,i))) (cadr fn) vars)
           (declare (type (unsigned-byte ,w) ,@(cadr fn)))
           ,@(cddr fn))))))

;; splat: x in every lane of width w
(defmacro vsplat (w x)
  (let ((v (gensym "V")) (i (gensym "I")))
    `(let ((,v ,x)) (vlanes ,w (,i) ,v))))

;;; ---- the lane numbering (docs/norm.md, topic 5) ----------------------------------
;;;
;;; The canonical numbering is LSB-0: lane 0 is the least significant W
;;; bits, as the core numbers bits, whatever the vector's total width (128,
;;; 256, a 64-bit half). Big-endian element numbering (PowerPC VMX, the SPU,
;;; the kit's SPIR-V composites) is a view of it with the total width given.
;;; LANE, SET-LANE and VLANES above number big-endian: deprecated spellings
;;; of the -BE forms, until every ISA spells its lanes with -LE or -BE; then
;;; they become the canonical names.

;; lane i (LSB-0) of width w of v
(defmacro lane-le (w v i) `(ldb (byte ,w (* ,w ,i)) ,v))

;; v with lane i (LSB-0) of width w replaced by x (truncated to w bits)
(defmacro set-lane-le (w v i x) `(dpb ,x (byte ,w (* ,w ,i)) ,v))

;; (vlanes-le w n (i) expr): the n-lane vector whose lane i (LSB-0) is (wrap w expr)
(defmacro vlanes-le (w n (i) expr)
  `(logior ,@(loop for k below n
                   collect `(ash (ldb (byte ,w 0) (let ((,i ,k)) (declare (ignorable ,i)) ,expr))
                                 ,(* w k)))))

;; element i of width w, numbered from the most significant, of a TOTAL-bit v
(defmacro lane-be (w v i &optional (total 128))
  `(lane-le ,w ,v (- ,(1- (floor total w)) ,i)))

(defmacro set-lane-be (w v i x &optional (total 128))
  `(set-lane-le ,w ,v (- ,(1- (floor total w)) ,i) ,x))

;; (vlanes-be w (i) expr &optional total): element i (from the most significant) is (wrap w expr)
(defmacro vlanes-be (w (i) expr &optional (total 128))
  (let ((n (floor total w)) (k (gensym "K")))
    `(vlanes-le ,w ,n (,k) (let ((,i (- ,(1- n) ,k))) (declare (ignorable ,i)) ,expr))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun vext-form (kind v w x h)
    "Expression widening the 128/W lanes of width V from slice H of X to width W (KIND :z or :s)."
    (let* ((n (floor 128 w))
           (s (if (eql h 0) x `(ash ,x ,(- (* h n v)))))
           (acc 0))
      (dotimes (k n)
        (let* ((elt (if (= k 0) (if (eq kind :s) s `(wrap ,v ,s)) `(bit-field ,s ,(* k v) ,v)))
               (ext (if (eq kind :s) `(sext ,v ,elt) elt)))
          (setq acc `(dpb ,ext (byte ,w ,(* k w)) ,acc))))
      `(wrap 128 (dpb ,acc (byte 128 0) 0))))

  (defun lane-sub-kind (v w js)
    "Classify narrower sub-lane index list JS (V -> W): (:packed . off), (:half . h), or nil."
    (let ((n (floor 128 w)))
      (when (and (< v w) (zerop (mod w v)) (= (length js) n) (every #'integerp js))
        (let ((off (mod (* (first js) v) w))
              (h (and (zerop (mod (first js) n)) (floor (first js) n))))
          (cond ((loop for j in js for k from 0
                       always (and (= (floor (* j v) w) k) (= (mod (* j v) w) off)))
                 (cons :packed off))
                ((and h (<= 0 h) (<= (* (1+ h) n v) 128)
                      (loop for j in js for k from 0 always (= j (+ k (* h n)))))
                 (cons :half h))))))))

;; (vext kind v w x h): widen the 128/W lanes of width V from slice H of X to width W (:z or :s)
(defmacro vext (kind v w x h) (vext-form kind v w x h))

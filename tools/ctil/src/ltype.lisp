;;;; ltype.lisp - runtime type lattice of ctil's Lisp lowerer
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Flat-array representation of the static-subset runtime types (matching the lattice
;;;; of bottom/int/bool/nil/float/struct/array/str/kw/mv/none): every type is a u32 ID
;;;; in *LTS*, with interned integer widths, lattice join, C99 storage-width clamping,
;;;; and Lisp type-specifier parsing from the heap (heap.lisp).

(in-package :ctil)

;;; ---- type kinds ---------------------------------------------------------------------------------

(defconstant +lt-bot+ 0 "unknown yet (fixpoint bottom)")
(defconstant +lt-int+ 1 "exact integer of SGN (0 unsigned, 1 signed) and BITS (1..256)")
(defconstant +lt-bool+ 2 "generalized boolean known to be T or NIL")
(defconstant +lt-nil+ 3 "the constant NIL")
(defconstant +lt-f32+ 4 "single-float")
(defconstant +lt-f64+ 5 "double-float")
(defconstant +lt-struct+ 6 "pointer to struct SNAME")
(defconstant +lt-array+ 7 "pointer to ELEM[ALEN]")
(defconstant +lt-str+ 8 "string literal")
(defconstant +lt-kw+ 9 "keyword symbol")
(defconstant +lt-mv+ 10 "multiple values")
(defconstant +lt-none+ 11 "no usable value (void or incompatible join)")

;;; ---- singleton type IDs -------------------------------------------------------------------------

(defconstant +lt-id-bot+ 0)
(defconstant +lt-id-nil+ 1)
(defconstant +lt-id-bool+ 2)
(defconstant +lt-id-f32+ 3)
(defconstant +lt-id-f64+ 4)
(defconstant +lt-id-str+ 5)
(defconstant +lt-id-kw+ 6)
(defconstant +lt-id-none+ 7)
(defconstant +lt-id-first+ 8)

(defconstant +lt-cap+ 4096 "maximum interned types in one lowering run")

;;; ---- the store ----------------------------------------------------------------------------------

(defstore lts *lts*
  (nt)
  (full)
  (kind +lt-cap+ (unsigned-byte 8))
  (sgn +lt-cap+ (unsigned-byte 8))
  (bits +lt-cap+ (unsigned-byte 16))
  (sname +lt-cap+)
  (elem +lt-cap+)
  (alen +lt-cap+))

(defmacro lts (slot &optional (index nil index-p))
  (let ((reader (intern (format nil "LTS-~A" slot) :ctil)))
    (if index-p `(aref (,reader *lts*) ,index) `(,reader *lts*))))

(defun lt-reset ()
  "initialize *LTS* with the singleton types"
  (setf (lts nt) +lt-id-first+ (lts full) 0)
  (setf (lts kind +lt-id-bot+) +lt-bot+ (lts sgn +lt-id-bot+) 0 (lts bits +lt-id-bot+) 0)
  (setf (lts kind +lt-id-nil+) +lt-nil+ (lts sgn +lt-id-nil+) 0 (lts bits +lt-id-nil+) 0)
  (setf (lts kind +lt-id-bool+) +lt-bool+ (lts sgn +lt-id-bool+) 0 (lts bits +lt-id-bool+) 0)
  (setf (lts kind +lt-id-f32+) +lt-f32+ (lts sgn +lt-id-f32+) 0 (lts bits +lt-id-f32+) 0)
  (setf (lts kind +lt-id-f64+) +lt-f64+ (lts sgn +lt-id-f64+) 0 (lts bits +lt-id-f64+) 0)
  (setf (lts kind +lt-id-str+) +lt-str+ (lts sgn +lt-id-str+) 0 (lts bits +lt-id-str+) 0)
  (setf (lts kind +lt-id-kw+) +lt-kw+ (lts sgn +lt-id-kw+) 0 (lts bits +lt-id-kw+) 0)
  (setf (lts kind +lt-id-none+) +lt-none+ (lts sgn +lt-id-none+) 0 (lts bits +lt-id-none+) 0)
  0)

(defun lt-int (sgn bits)
  "interned integer type of sign SGN (0/1) and width BITS (1..256)"
  (declare (type u32 sgn bits))
  (let ((b (if (< bits 1) 1 (if (> bits 256) 256 bits)))
        (s (if (/= sgn 0) 1 0))
        (n (lts nt))
        (found 0)
        (r +lt-id-none+))
    (declare (type u32 b s n found r))
    (let ((i +lt-id-first+))
      (declare (type u32 i))
      (loop while (and (< i n) (= found 0))
            do (when (and (= (lts kind i) +lt-int+)
                          (= (lts sgn i) s)
                          (= (lts bits i) b))
                 (setq r i found 1))
               (setq i (+ i 1))))
    (when (= found 0)
      (cond ((>= n +lt-cap+) (setf (lts full) 1) (setq r +lt-id-none+))
            (t (setf (lts kind n) +lt-int+ (lts sgn n) s (lts bits n) b
                     (lts sname n) 0 (lts elem n) 0 (lts alen n) 0
                     (lts nt) (+ n 1))
               (setq r n))))
    r))

(defun lt-struct (sname)
  "interned struct pointer type for struct symbol SNAME"
  (declare (type u32 sname))
  (let ((n (lts nt)) (found 0) (r +lt-id-none+))
    (declare (type u32 n found r))
    (let ((i +lt-id-first+))
      (declare (type u32 i))
      (loop while (and (< i n) (= found 0))
            do (when (and (= (lts kind i) +lt-struct+)
                          (= (lts sname i) sname))
                 (setq r i found 1))
               (setq i (+ i 1))))
    (when (= found 0)
      (cond ((>= n +lt-cap+) (setf (lts full) 1) (setq r +lt-id-none+))
            (t (setf (lts kind n) +lt-struct+ (lts sgn n) 0 (lts bits n) 0
                     (lts sname n) sname (lts elem n) 0 (lts alen n) 0
                     (lts nt) (+ n 1))
               (setq r n))))
    r))

(defun lt-array (elem alen)
  "interned static array type ELEM[ALEN]"
  (declare (type u32 elem alen))
  (let ((et (lt-clamp elem)) (n (lts nt)) (found 0) (r +lt-id-none+))
    (declare (type u32 et n found r))
    (let ((i +lt-id-first+))
      (declare (type u32 i))
      (loop while (and (< i n) (= found 0))
            do (when (and (= (lts kind i) +lt-array+)
                          (= (lt-same (lts elem i) et) 1)
                          (= (lts alen i) alen))
                 (setq r i found 1))
               (setq i (+ i 1))))
    (when (= found 0)
      (cond ((>= n +lt-cap+) (setf (lts full) 1) (setq r +lt-id-none+))
            (t (setf (lts kind n) +lt-array+ (lts sgn n) 0 (lts bits n) 0
                     (lts sname n) 0 (lts elem n) et (lts alen n) alen
                     (lts nt) (+ n 1))
               (setq r n))))
    r))

(defun lt-clamp-bits (bits)
  "storage width in bits for integer width BITS"
  (declare (type u32 bits))
  (cond ((<= bits 8) 8)
        ((<= bits 16) 16)
        ((<= bits 32) 32)
        ((<= bits 64) 64)
        (t 128)))

(defun lt-clamp (tid)
  "widen integer type TID to its C99 storage width"
  (declare (type u32 tid))
  (if (= (lts kind tid) +lt-int+)
      (lt-int (lts sgn tid) (lt-clamp-bits (lts bits tid)))
      tid))

(defun lt-same (a b)
  "1 when type IDs A and B denote the same type"
  (declare (type u32 a b))
  (cond ((= a b) 1)
        ((/= (lts kind a) (lts kind b)) 0)
        ((= (lts kind a) +lt-int+)
         (if (and (= (lts sgn a) (lts sgn b)) (= (lts bits a) (lts bits b))) 1 0))
        ((= (lts kind a) +lt-struct+)
         (if (= (lts sname a) (lts sname b)) 1 0))
        ((= (lts kind a) +lt-array+)
         (if (and (= (lt-same (lts elem a) (lts elem b)) 1) (= (lts alen a) (lts alen b))) 1 0))
        (t 1)))

(defun lt-join (a b)
  "least upper bound of types A and B in the runtime type lattice"
  (declare (type u32 a b))
  (let ((ka (lts kind a)) (kb (lts kind b)))
    (declare (type u32 ka kb))
    (cond ((= ka +lt-bot+) b)
          ((= kb +lt-bot+) a)
          ((or (= ka +lt-none+) (= kb +lt-none+)) +lt-id-none+)
          ((= (lt-same a b) 1) a)
          ((and (or (= ka +lt-nil+) (= ka +lt-bool+))
                (or (= kb +lt-nil+) (= kb +lt-bool+)))
           +lt-id-bool+)
          ((and (= ka +lt-int+) (= kb +lt-int+))
           (let ((sa (lts sgn a)) (sb (lts sgn b))
                 (ba (lts bits a)) (bb (lts bits b)))
             (declare (type u32 sa sb ba bb))
             (cond ((= sa sb) (lt-int sa (if (> ba bb) ba bb)))
                   (t (let* ((sbw (if (= sa 1) ba bb))
                             (ubw (if (= sa 0) ba bb))
                             (need (+ ubw 1))
                             (w (if (> sbw need) sbw need)))
                        (declare (type u32 sbw ubw need w))
                        (lt-int 1 (if (> w 64) 64 w)))))))
          (t +lt-id-none+))))

(defun lt-is-int (tid)
  (declare (type u32 tid))
  (if (= (lts kind tid) +lt-int+) 1 0))

;;; ---- Lisp type-specifier parsing ----------------------------------------------------------------

(defun lt-name-eq (nm lit)
  (declare (type u32 nm lit))
  (if (= nm lit) 1 0))

(defun lt-parse (spec)
  "parse Lisp type specifier SPEC (a heap handle) into a type ID, or +LT-ID-NONE+ if unknown"
  (declare (type u32 spec))
  (cond
    ((h-symbolp spec)
     (let ((nm (sym-name spec)))
       (declare (type u32 nm))
       (cond ((= nm (nm-literal "U8")) (lt-int 0 8))
             ((= nm (nm-literal "U16")) (lt-int 0 16))
             ((= nm (nm-literal "U32")) (lt-int 0 32))
             ((= nm (nm-literal "U64")) (lt-int 0 64))
             ((= nm (nm-literal "S8")) (lt-int 1 8))
             ((= nm (nm-literal "S16")) (lt-int 1 16))
             ((= nm (nm-literal "S32")) (lt-int 1 32))
             ((= nm (nm-literal "S64")) (lt-int 1 64))
             ((= nm (nm-literal "BIT")) (lt-int 0 1))
             ((= nm (nm-literal "FIXNUM")) (lt-int 1 64))
             ((= nm (nm-literal "BOOLEAN")) +lt-id-bool+)
             ((= nm (nm-literal "UWORD")) (lt-int 0 64))
             ((= nm (nm-literal "SWORD")) (lt-int 1 64))
             ((= nm (nm-literal "SINGLE-FLOAT")) +lt-id-f32+)
             ((= nm (nm-literal "DOUBLE-FLOAT")) +lt-id-f64+)
             ((/= (ev-plist-get spec (hp-cl-symbol "%STRUCT-CONC")) +nil+)
              (lt-struct spec))
             (t +lt-id-none+))))
    ((h-consp spec)
     (let ((hd (hp-car spec)) (a1 (hp-car (hp-cdr spec))))
       (declare (type u32 hd a1))
       (cond
         ((and (h-symbolp hd) (= (sym-name hd) (nm-literal "UNSIGNED-BYTE")) (h-imm-p a1))
          (lt-int 0 (h-index a1)))
         ((and (h-symbolp hd) (= (sym-name hd) (nm-literal "SIGNED-BYTE")) (h-imm-p a1))
          (lt-int 1 (h-index a1)))
         ((and (h-symbolp hd)
               (or (= (sym-name hd) (nm-literal "SIMPLE-ARRAY"))
                   (= (sym-name hd) (nm-literal "ARRAY"))))
          (let* ((et (lt-parse a1))
                 (dims (hp-car (hp-cdr (hp-cdr spec))))
                 (dim0 (if (and (h-consp dims) (= (hp-cdr dims) +nil+)) (hp-car dims) +nil+)))
            (declare (type u32 et dims dim0))
            (if (and (/= et +lt-id-none+) (h-imm-p dim0))
                (lt-array et (h-index dim0))
                +lt-id-none+)))
         (t +lt-id-none+))))
    (t +lt-id-none+)))

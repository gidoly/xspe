;;;; ctype.lisp - xcc's C types (parse.c's types, ct_*)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; One store of types for every unit of a run, as parse.c's CT: made by the first unit's target, each derived
;;;; type (a pointer, an array, a qualified type) one of each, found by a hash. ct-str writes a type as a
;;;; declaration, as parse.c's ct_str. A scalar's kind and width are cc.h's ty_t: (kind << 8) | width.

(in-package :xcc)

;; cc.h's CT_ kinds
(defconstant +ct-none+ 0) (defconstant +ct-void+ 1) (defconstant +ct-bool+ 2) (defconstant +ct-char+ 3)
(defconstant +ct-schar+ 4) (defconstant +ct-uchar+ 5) (defconstant +ct-short+ 6) (defconstant +ct-ushort+ 7)
(defconstant +ct-int+ 8) (defconstant +ct-uint+ 9) (defconstant +ct-long+ 10) (defconstant +ct-ulong+ 11)
(defconstant +ct-llong+ 12) (defconstant +ct-ullong+ 13) (defconstant +ct-float+ 14) (defconstant +ct-double+ 15)
(defconstant +ct-ldouble+ 16) (defconstant +ct-ptr+ 17) (defconstant +ct-array+ 18) (defconstant +ct-func+ 19)
(defconstant +ct-struct+ 20) (defconstant +ct-union+ 21) (defconstant +ct-enum+ 22) (defconstant +ct-sbitint+ 23)
(defconstant +ct-ubitint+ 24) (defconstant +ct-vec+ 25) (defconstant +ct-complex+ 26)
(defconstant +cq-const+ 1) (defconstant +cq-volatile+ 2) (defconstant +cq-restrict+ 4)

;; cc.h's ty_t kinds
(defconstant +k-bool+ 2) (defconstant +k-uint+ 3) (defconstant +k-sint+ 4) (defconstant +k-float+ 7)
(defmacro ty-of (k w) `(logior (ash ,k 8) ,w))
(defconstant +ty-bool+ (ty-of 2 1))
(defconstant +ty-f32+ (ty-of 7 32))
(defconstant +ty-f64+ (ty-of 7 64))

(defconstant +types-cap+ (cap "types" 1048576) "the types of every unit")
(defconstant +fields-cap+ (cap "fields" 1048576) "the fields and parameters of every type")
(defconstant +dt-cap+ (pow2-above +types-cap+) "the derived types' hash")
(defconstant +cs-level+ 16384 "bytes of ct-str's text at one level of parameter lists")
(defconstant +cs-depth+ 32 "parameter lists inside parameter lists, for ct-str")
(defconstant +cs-cap+ (* +cs-level+ +cs-depth+))

(defstore ct *ct*
  ;; cc.h's struct cf_types, and parse.c's ct_uq (UQ) and cc_target (TG)
  (n) (tg)
  (kind +types-cap+ (unsigned-byte 8)) (qual +types-cap+ (unsigned-byte 8)) (base +types-cap+)
  (count +types-cap+ (signed-byte 64)) (size +types-cap+) (align +types-cap+) (fst +types-cap+) (nf +types-cap+)
  (tag +types-cap+) (variadic +types-cap+ (unsigned-byte 8)) (abi +types-cap+ (unsigned-byte 8)) (complete +types-cap+ (unsigned-byte 8))
  (uq +types-cap+)
  (nfl) (fname +fields-cap+) (fty +fields-cap+) (foff +fields-cap+)
  (fbits +fields-cap+ (unsigned-byte 8)) (fbit +fields-cap+ (unsigned-byte 8))
  ;; parse.c's DT: the type + 1 (0 a free slot) and what made it
  (ndt) (dt-at +dt-cap+) (dt-tag +dt-cap+ (unsigned-byte 8))
  ;; ct-str's text: one level of +cs-level+ bytes for each list of parameters, from its middle out; the
  ;; result's place
  (cs +cs-cap+ (unsigned-byte 8)) (cs-p) (cs-e))
(defaccess ct *ct*)

(defun ct-new (kind)
  (declare (type (unsigned-byte 32) kind))
  (if (>= (ct n) +types-cap+)
      (progn (xcc-full-sub +full-types+ 1) 0)
      (let ((i (ct n)))
        (declare (type (unsigned-byte 32) i))
        (setf (ct n) (+ i 1)
              (ct kind i) kind (ct qual i) 0 (ct variadic i) 0 (ct abi i) 0 (ct complete i) 1 (ct base i) 0 (ct count i) 0
              (ct size i) 0 (ct align i) 1 (ct fst i) 0 (ct nf i) 0 (ct tag i) 0 (ct uq i) i)
        i)))

(defun ct-field (name ty off)
  (declare (type (unsigned-byte 32) name ty off))
  (if (>= (ct nfl) +fields-cap+)
      (progn (xcc-full-sub +full-types+ 2) 0)
      (let ((i (ct nfl)))
        (declare (type (unsigned-byte 32) i))
        (setf (ct fname i) name (ct fty i) ty (ct foff i) off (ct fbits i) 0 (ct fbit i) 0 (ct nfl) (+ i 1))
        i)))

(defun ct-init ()
  "the basic types, by the target of (CT TG), once in a run (parse.c's ct_init)"
  (when (= (ct n) 0)
    (let ((tg (ct tg)))
      (declare (type (unsigned-byte 32) tg))
      (dotimes (k (+ +ct-ldouble+ 1))
        (let ((t1 (ct-new k))
              (sz (case k
                    (0 0) ((1 2 3 4 5) 1) ((6 7) (tg-size-short tg)) ((8 9) (tg-size-int tg))
                    ((10 11) (tg-size-long tg)) ((12 13) (tg-size-llong tg)) (14 4) (15 8)
                    (t (tg-size-ldouble tg)))))
          (declare (type (unsigned-byte 32) t1 sz))
          (setf (ct size t1) sz
                (ct align t1) (cond ((> sz (tg-max-align tg)) (tg-max-align tg)) ((/= sz 0) sz) (t 1)))
          (when (or (= k +ct-none+) (= k +ct-void+)) (setf (ct complete t1) 0))))
      ;; field 0: no field
      (ct-field 0 0 0))))

(defun ct-basic (kind) (declare (type (unsigned-byte 32) kind)) (ct-init) kind)
(defun ct-unqual (t1) (declare (type (unsigned-byte 32) t1)) (ct uq t1))

;;; ---- the derived types, one of each ----------------------------------------------------------------

(defconstant +dt-ptr+ 1)
(defconstant +dt-array+ 2)
(defconstant +dt-qual+ 3)

(defun dt-hash (tag a b)
  (declare (type (unsigned-byte 32) tag a) (type (unsigned-byte 64) b))
  (let ((h (logxor (ldb (byte 64 0) (* tag #x9E3779B97F4A7C15)) (ldb (byte 64 0) (* a #xC2B2AE3D27D4EB4F))
                   (ldb (byte 64 0) (* b #x165667B19E3779F9)))))
    (declare (type (unsigned-byte 64) h))
    (ldb (byte 32 0) (logxor h (ash h -29)))))

(defun dt-key-a (tag t1)
  (declare (type (unsigned-byte 32) tag t1))
  (if (= tag +dt-qual+) (ct uq t1) (ct base t1)))

(defun dt-key-b (tag t1)
  (declare (type (unsigned-byte 32) tag t1))
  (cond ((= tag +dt-qual+) (ct qual t1)) ((= tag +dt-array+) (ldb (byte 64 0) (ct count t1))) (t 0)))

(defun dt-find (tag a b)
  "the type made as TAG from A and B, or #xFFFFFFFF for none"
  (declare (type (unsigned-byte 32) tag a) (type (unsigned-byte 64) b))
  (let ((j (logand (dt-hash tag a b) (- +dt-cap+ 1))) (r #xFFFFFFFF))
    (declare (type (unsigned-byte 32) j r))
    (loop while (and (= r #xFFFFFFFF) (/= (ct dt-at j) 0))
          do (let ((t1 (- (ct dt-at j) 1)))
               (declare (type (unsigned-byte 32) t1))
               (when (and (= (ct dt-tag j) tag) (= (dt-key-a tag t1) a) (= (dt-key-b tag t1) b)) (setq r t1)))
             (setq j (logand (+ j 1) (- +dt-cap+ 1))))
    r))

(defun dt-add (tag t1)
  (declare (type (unsigned-byte 32) tag t1))
  (let ((j (logand (dt-hash tag (dt-key-a tag t1) (dt-key-b tag t1)) (- +dt-cap+ 1))))
    (declare (type (unsigned-byte 32) j))
    (loop while (/= (ct dt-at j) 0) do (setq j (logand (+ j 1) (- +dt-cap+ 1))))
    (setf (ct dt-at j) (+ t1 1) (ct dt-tag j) tag (ct ndt) (+ (ct ndt) 1))))

(defun ct-qualified (t1 q)
  (declare (type (unsigned-byte 32) t1 q))
  (let ((u (ct uq t1)) (qq (logior q (ct qual t1))))
    (declare (type (unsigned-byte 32) u qq))
    (if (= qq 0)
        u
        (let ((f (dt-find +dt-qual+ u qq)))
          (declare (type (unsigned-byte 32) f))
          (if (/= f #xFFFFFFFF)
              f
              (let ((i (ct-new (ct kind u))))
                (declare (type (unsigned-byte 32) i))
                (setf (ct qual i) qq (ct base i) (ct base u) (ct count i) (ct count u) (ct size i) (ct size u)
                      (ct align i) (ct align u) (ct fst i) (ct fst u) (ct nf i) (ct nf u) (ct tag i) (ct tag u)
                      (ct complete i) (ct complete u) (ct variadic i) (ct variadic u) (ct abi i) (ct abi u) (ct uq i) u)
                (dt-add +dt-qual+ i)
                i))))))

(defun ct-ptr (base)
  (declare (type (unsigned-byte 32) base))
  (let ((f (dt-find +dt-ptr+ base 0)))
    (declare (type (unsigned-byte 32) f))
    (if (/= f #xFFFFFFFF)
        f
        (let ((i (ct-new +ct-ptr+)))
          (declare (type (unsigned-byte 32) i))
          (setf (ct base i) base (ct size i) (tg-size-ptr (ct tg)) (ct align i) (tg-size-ptr (ct tg)))
          (dt-add +dt-ptr+ i)
          i))))

(defun ct-vla-p (ty)
  "whether TY is an array of a bound that is no constant (count -2), or an array of such arrays"
  (declare (type (unsigned-byte 32) ty))
  (loop while (= (ct kind ty) +ct-array+)
        do (when (= (ct count ty) -2) (return-from ct-vla-p t))
           (setq ty (ct base ty)))
  nil)

(defun ct-array (base n)
  (declare (type (unsigned-byte 32) base) (type (signed-byte 64) n))
  (let ((f (dt-find +dt-array+ base (ldb (byte 64 0) n))))
    (declare (type (unsigned-byte 32) f))
    (if (/= f #xFFFFFFFF)
        f
        (let ((i (ct-new +ct-array+)))
          (declare (type (unsigned-byte 32) i))
          (setf (ct base i) base (ct count i) n)
          (dt-add +dt-array+ i)
          (setf (ct size i) (if (>= n 0) (ldb (byte 32 0) (* n (ct size base))) 0)
                (ct align i) (ct align base) (ct complete i) (if (and (>= n 0) (not (ct-vla-p base))) 1 0))
          i))))

(defun ct-bitint (n uns)
  "C23's _BitInt(N): in the smallest of 1, 2, 4 and 8 bytes that holds it (parse.c's ct_bitint)"
  (declare (type (unsigned-byte 32) n uns))
  (let ((kind (if (= uns 1) +ct-ubitint+ +ct-sbitint+)) (r #xFFFFFFFF))
    (declare (type (unsigned-byte 32) kind r))
    (dotimes (i (ct n))
      (when (and (= r #xFFFFFFFF) (= (ct kind i) kind) (= (ct count i) n) (= (ct qual i) 0)) (setq r i)))
    (when (= r #xFFFFFFFF)
      (setq r (ct-new kind))
      (setf (ct count r) n
            (ct size r) (cond ((<= n 8) 1) ((<= n 16) 2) ((<= n 32) 4) ((<= n 64) 8) (t 16))
            (ct align r) (ct size r)))
    r))

(defun ct-complex (base0)
  (declare (type (unsigned-byte 32) base0))
  (let ((base (ct uq base0)) (r #xFFFFFFFF))
    (declare (type (unsigned-byte 32) base r))
    (dotimes (i (ct n))
      (when (and (= r #xFFFFFFFF) (= (ct kind i) +ct-complex+) (= (ct base i) base) (= (ct qual i) 0)) (setq r i)))
    (when (= r #xFFFFFFFF)
      (setq r (ct-new +ct-complex+))
      (setf (ct base r) base (ct size r) (* (ct size base) 2) (ct align r) (ct align base)))
    r))

;;; ---- what a type is ------------------------------------------------------------------------------------

(defun ct-is-bitint (t1)
  (declare (type (unsigned-byte 32) t1))
  (or (= (ct kind t1) +ct-sbitint+) (= (ct kind t1) +ct-ubitint+)))

(defun ct-is-int (t1)
  (declare (type (unsigned-byte 32) t1))
  (let ((k (ct kind t1)))
    (declare (type (unsigned-byte 32) k))
    (or (and (>= k +ct-bool+) (<= k +ct-ullong+)) (= k +ct-enum+) (= k +ct-sbitint+) (= k +ct-ubitint+))))

(defun ct-is-arith (t1)
  (declare (type (unsigned-byte 32) t1))
  (or (ct-is-int t1) (and (>= (ct kind t1) +ct-float+) (<= (ct kind t1) +ct-ldouble+))
      (= (ct kind t1) +ct-complex+)))

(defun ct-is-scalar (t1)
  (declare (type (unsigned-byte 32) t1))
  (or (ct-is-arith t1) (= (ct kind t1) +ct-ptr+)))

(defun ct-signed01 (t1)
  "1 for a signed type, else 0"
  (declare (type (unsigned-byte 32) t1))
  (case (ct kind t1)
    (3 (if (= (tg-plain-char-signed (ct tg)) 1) 1 0))
    ((4 6 8 10 12 14 15 16 23) 1)
    (22 (let ((u (ct uq t1)))
          (declare (type (unsigned-byte 32) u))
          (cond
            ((/= (ct base u) 0) (ct-signed01 (ct base u)))
            ((< (ct count u) 0) 1)
            (t 0))))
    (t 0)))

(defun ct-is-signed (t1) (declare (type (unsigned-byte 32) t1)) (= (ct-signed01 t1) 1))

(defun ct-width (t0)
  "the width in bits of an integer type's values"
  (declare (type (unsigned-byte 32) t0))
  (let ((t1 (ct uq t0)))
    (declare (type (unsigned-byte 32) t1))
    (case (ct kind t1)
      ((23 24) (ldb (byte 32 0) (ct count t1)))
      (22 (if (/= (ct base t1) 0) (ct-width (ct base t1)) (* 8 (tg-size-int (ct tg)))))
      (2 1)
      (t (* 8 (ct size t1))))))

(defun ct-rank (t0)
  "the conversion rank, for comparison only: by width, a standard type above a bit-precise one of the same
   width (C23 6.3.1.1), long long above long"
  (declare (type (unsigned-byte 32) t0))
  (let ((t1 (ct uq t0)))
    (declare (type (unsigned-byte 32) t1))
    (cond ((ct-is-bitint t1) (* 2 (ct-width t1)))
          ((= (ct kind t1) +ct-bool+) 0)
          ((or (= (ct kind t1) +ct-llong+) (= (ct kind t1) +ct-ullong+)) (+ (* 2 64) 2))
          ((and (= (ct kind t1) +ct-enum+) (/= (ct base t1) 0)) (ct-rank (ct base t1)))
          (t (+ (* 2 (ct-width t1)) 1)))))

(defun ct-promote (t0)
  (declare (type (unsigned-byte 32) t0))
  (let ((t1 (ct uq t0)))
    (declare (type (unsigned-byte 32) t1))
    (cond ((not (ct-is-int t1)) t1)
          (t (when (and (= (ct kind t1) +ct-enum+) (/= (ct base t1) 0)) (setq t1 (ct uq (ct base t1))))
             (cond ((ct-is-bitint t1) t1)
                   ((and (/= (ct kind t1) +ct-enum+) (< (ct-width t1) 32)) (ct-basic +ct-int+))
                   ((= (ct kind t1) +ct-enum+) (ct-basic (if (ct-is-signed t1) +ct-int+ +ct-uint+)))
                   (t t1))))))

(defun ct-usual (a0 b0)
  "the usual arithmetic conversions (parse.c's ct_usual)"
  (declare (type (unsigned-byte 32) a0 b0))
  (let* ((a (ct uq a0)) (b (ct uq b0)) (ka (ct kind a)) (kb (ct kind b)))
    (declare (type (unsigned-byte 32) a b ka kb))
    (cond
      ((or (= ka +ct-complex+) (= kb +ct-complex+))
       (let* ((ba (if (= ka +ct-complex+) (ct base a) a)) (bb (if (= kb +ct-complex+) (ct base b) b))
              (kba (ct kind ba)) (kbb (ct kind bb)))
         (declare (type (unsigned-byte 32) ba bb kba kbb))
         (cond ((or (= kba +ct-ldouble+) (= kbb +ct-ldouble+)) (ct-complex (ct-basic +ct-ldouble+)))
               ((or (= kba +ct-double+) (= kbb +ct-double+) (and (/= kba +ct-float+) (/= kbb +ct-float+)))
                (ct-complex (ct-basic +ct-double+)))
               (t (ct-complex (ct-basic +ct-float+))))))
      ((or (= ka +ct-ldouble+) (= kb +ct-ldouble+)) (ct-basic +ct-ldouble+))
      ((or (= ka +ct-double+) (= kb +ct-double+)) (ct-basic +ct-double+))
      ((or (= ka +ct-float+) (= kb +ct-float+)) (ct-basic +ct-float+))
      (t
       (setq a (ct-promote a) b (ct-promote b))
       (if (= a b)
           a
           (let ((ra (ct-rank a)) (rb (ct-rank b)) (sa (ct-is-signed a)) (sb (ct-is-signed b)))
             (declare (type (unsigned-byte 32) ra rb))
             (cond ((eq sa sb) (if (>= ra rb) a b))
                   ((and (not sa) (>= ra rb)) a)
                   ((and (not sb) (>= rb ra)) b)
                   ;; the signed type is wider: it holds every value of the other
                   ((and sa (> (ct-width a) (ct-width b))) a)
                   ((and sb (> (ct-width b) (ct-width a))) b)
                   ;; long and unsigned long long ...: the unsigned of the signed one
                   ((ct-is-bitint (if sa a b)) (ct-bitint (ct-width (if sa a b)) 1))
                   (sa (ct-basic (if (= (ct kind a) +ct-long+) +ct-ulong+ +ct-ullong+)))
                   (t (ct-basic (if (= (ct kind b) +ct-long+) +ct-ulong+ +ct-ullong+))))))))))

(defun ct-scalar (t0)
  "an integer C type's kind and width, float and double f32 and f64; 0 for none (parse.c's ct_scalar)"
  (declare (type (unsigned-byte 32) t0))
  (let ((t1 (ct uq t0)))
    (declare (type (unsigned-byte 32) t1))
    (case (ct kind t1)
      (2 +ty-bool+)
      ((3 4 5 6 7 8 9 10 11 12 13) (ty-of (if (ct-is-signed t1) +k-sint+ +k-uint+) (* 8 (ct size t1))))
      (22 (if (/= (ct base t1) 0)
              (ct-scalar (ct base t1))
              (ty-of (if (ct-is-signed t1) +k-sint+ +k-uint+) (* 8 (tg-size-int (ct tg))))))
      ;; GNU's __int128 (128 bits) is parsed, never lowered
      (23 (if (> (ct count t1) 64) 0 (ty-of +k-sint+ (ct count t1))))
      (24 (if (> (ct count t1) 64) 0 (ty-of +k-uint+ (ct count t1))))
      (14 +ty-f32+)
      (15 +ty-f64+)
      (t 0))))

(defun ct-is-lowered (t1)
  (declare (type (unsigned-byte 32) t1))
  (or (and (ct-is-int t1) (/= (ct-scalar t1) 0)) (= (ct kind t1) +ct-float+) (= (ct kind t1) +ct-double+)))

(defun int-norm (ty v)
  "V as a value of the integer type TY: wrapped, sign-extended (util.c's int_norm)"
  (declare (type (unsigned-byte 32) ty) (type (signed-byte 64) v))
  (let ((w (logand ty 255)) (k (ash ty -8)))
    (declare (type (unsigned-byte 32) w k))
    (cond ((= k +k-bool+) (if (/= v 0) 1 0))
          ((and (= k +k-uint+) (< w 64)) (ldb (byte w 0) v))
          ((and (= k +k-sint+) (< w 64))
           (let ((x (ldb (byte w 0) v)))
             (declare (type (unsigned-byte 64) x))
             (if (logbitp (- w 1) x) (- x (ash 1 w)) x)))
          (t v))))

;;; ---- a type as a declaration (parse.c's ct_str) ----------------------------------------------------------

;; At level L, the text grows from the middle of its +cs-level+ bytes, before P and after E.
(defmacro cs-pre (c) `(progn (setq p (- p 1)) (setf (ct cs p) ,c)))
(defmacro cs-app (c) `(progn (setf (ct cs e) ,c) (setq e (+ e 1))))
(defmacro cs-pre-lit (text) `(progn ,@(loop for c across (reverse text) collect `(cs-pre ,(char-code c)))))
(defmacro cs-app-lit (text) `(progn ,@(loop for c across text collect `(cs-app ,(char-code c)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *basic-names*
    '("(none)" "void" "_Bool" "char" "signed char" "unsigned char" "short" "unsigned short" "int" "unsigned int"
      "long" "unsigned long" "long long" "unsigned long long" "float" "double" "long double")))

(defmacro cs-pre-basic (k)
  `(case ,k ,@(loop for name in *basic-names* for i from 0 collect `((,i) (cs-pre-lit ,name)))))

(defun ct-str-at (t0 level)
  "type T0 as a declaration with no name, in level LEVEL of the text -> its place in (CT CS-P) to (CT CS-E)"
  (declare (type (unsigned-byte 32) t0 level))
  (let* ((lo (* level +cs-level+)) (hi (+ lo +cs-level+)) (p (+ lo (floor +cs-level+ 2))) (e p) (t1 t0))
    (declare (type (unsigned-byte 32) lo hi p e t1))
    (macrolet ((room (n) `(when (or (< p (+ lo ,n)) (> (+ e ,n) hi)) (xcc-full +full-types+) (return-from ct-str-at nil))))
      (when (>= (+ level 1) +cs-depth+) (xcc-full +full-types+) (setf (ct cs-p) p (ct cs-e) e) (return-from ct-str-at nil))
      (loop
        (let ((kind (ct kind t1)))
          (declare (type (unsigned-byte 32) kind))
          (room 64)
          (cond
            ((= kind +ct-ptr+)
             (let ((q (ct qual t1)))
               (declare (type (unsigned-byte 32) q))
               (when (/= (logand q +cq-restrict+) 0) (cs-pre-lit "restrict "))
               (when (/= (logand q +cq-volatile+) 0) (cs-pre-lit "volatile "))
               (when (/= (logand q +cq-const+) 0) (cs-pre-lit "const ")))
             (cs-pre 42)
             (setq t1 (ct base t1))
             (when (or (= (ct kind t1) +ct-array+) (= (ct kind t1) +ct-func+)) (cs-pre 40) (cs-app 41)))
            ((= kind +ct-array+)
             (cs-app 91)
             (when (>= (ct count t1) 0)
               (let ((s (tx nscr)))
                 (declare (type (unsigned-byte 32) s))
                 (scr-dec (ct count t1))
                 (loop for k from s below (tx nscr) do (cs-app (tx scr k)))
                 (setf (tx nscr) s)))
             (cs-app 93)
             (setq t1 (ct base t1)))
            ((= kind +ct-func+)
             (cs-app 40)
             (dotimes (k (ct nf t1))
               (when (> k 0) (cs-app-lit ", "))
               (ct-str-at (ct fty (+ (ct fst t1) k)) (+ level 1))
               (let ((n (- (ct cs-e) (ct cs-p))))
                 (declare (type (unsigned-byte 32) n))
                 (room n)
                 (loop for j from (ct cs-p) below (ct cs-e) do (cs-app (ct cs j)))))
             (cond ((or (= (ct variadic t1) 1) (and (= (ct variadic t1) 2) (= (ct nf t1) 0)))
                    (if (> (ct nf t1) 0) (cs-app-lit ", ...") (cs-app-lit "...")))
                   ((= (ct nf t1) 0) (cs-app-lit "void")))
             (cs-app 41)
             (setq t1 (ct base t1)))
            (t (return)))))
      ;; the base type before it, then its qualifiers (restrict not)
      (when (> e p) (cs-pre 32))
      (let ((k (ct kind t1)))
        (declare (type (unsigned-byte 32) k))
        (cond ((and (ct-is-bitint t1) (= (ct count t1) 128))
               (if (= k +ct-ubitint+) (cs-pre-lit "unsigned __int128") (cs-pre-lit "__int128")))
              ((ct-is-bitint t1)
               (cs-pre 41)
               (let ((s (tx nscr)))
                 (declare (type (unsigned-byte 32) s))
                 (scr-dec (ct count t1))
                 (loop for j from (- (tx nscr) 1) downto s do (cs-pre (tx scr j)))
                 (setf (tx nscr) s))
               (cs-pre-lit "_BitInt(")
               (when (= k +ct-ubitint+) (cs-pre-lit "unsigned ")))
              ((= k +ct-complex+)
               (cs-pre-lit " _Complex")
               (if (and (/= (ct base t1) 0) (<= (ct kind (ct base t1)) +ct-ldouble+))
                   (cs-pre-basic (ct kind (ct base t1)))
                   (cs-pre-lit "double")))
              ((<= k +ct-ldouble+) (cs-pre-basic k))
              ((or (= k +ct-struct+) (= k +ct-union+) (= k +ct-enum+) (= k +ct-vec+))
               (if (/= (ct tag t1) 0)
                   (let ((id (ct tag t1)))
                     (declare (type (unsigned-byte 32) id))
                     (room (name-len id))
                     (loop for j from (- (name-len id) 1) downto 0 do (cs-pre (name-byte id j))))
                   (cs-pre-lit "<anonymous>"))
               (cond ((= k +ct-union+) (cs-pre-lit "union ")) ((= k +ct-enum+) (cs-pre-lit "enum "))
                     (t (cs-pre-lit "struct "))))))
      (let ((q (ct qual t1)))
        (declare (type (unsigned-byte 32) q))
        (when (/= (logand q +cq-volatile+) 0) (cs-pre-lit "volatile "))
        (when (/= (logand q +cq-const+) 0) (cs-pre-lit "const ")))
      (setf (ct cs-p) p (ct cs-e) e))))

(defun out-ct (t1)
  "type T1 as a declaration with no name, to the output"
  (declare (type (unsigned-byte 32) t1))
  (ct-str-at t1 0)
  (loop for j from (ct cs-p) below (ct cs-e) do (out-byte (ct cs j))))

(defun msg-ct (t1)
  "type T1 as a declaration with no name, to the message"
  (declare (type (unsigned-byte 32) t1))
  (ct-str-at t1 0)
  (loop for j from (ct cs-p) below (ct cs-e) do (msg-byte (ct cs j))))

;;;; libcm.lisp - the computing words of the C library's declarations (src/lib/libc/mathform.lisp), for xcc.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; libc.lisp's table and trees, extended: binary64 and binary32 values with C's operations on them, 64-bit
;;;; integers, the addresses of variables, and the bits of a value. A value's bits are taken and given back by
;;;; functions that no file defines (__xcc_dbits, __xcc_dbl, __xcc_sbits, __xcc_sng) and __xcc_sqrt, which the
;;;; lowering knows (lexpr.lisp, LIBC-BUILTIN-CALL).

(in-package :xcc)

;;; ---- the table ------------------------------------------------------------------------------------------------

;; the nodes' codes, past libc.lisp's
(defconstant +lcm-num64+ 64) (defconstant +lcm-fnum+ 65) (defconstant +lcm-bin+ 66) (defconstant +lcm-builtin+ 67)
(defconstant +lcm-conv+ 68) (defconstant +lcm-addr+ 69) (defconstant +lcm-limit+ 70) (defconstant +lcm-errno+ 71)

;; the builtins, in the order of LCM-SYMBOLS
(defconstant +lcm-sqrt+ 0) (defconstant +lcm-dbits+ 1) (defconstant +lcm-dbl+ 2) (defconstant +lcm-sbits+ 3)
(defconstant +lcm-sng+ 4)

;; the types: libc.lisp's *LC-TYPES*, by their places
(defconstant +lct-double+ 7) (defconstant +lct-float+ 8) (defconstant +lct-u64+ 9) (defconstant +lct-i64+ 10)
(defconstant +lct-long+ 11) (defconstant +lct-llong+ 12) (defconstant +lct-ldouble+ 17)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun lcm-words (op &rest parts)
    (cons op (apply #'append parts)))

  (defun lcm-num (v)
    (if (and (>= v -2147483648) (<= v 2147483647))
        (lc-num v)
        (lcm-words +lcm-num64+ (list (ldb (byte 32 0) v) (ldb (byte 32 32) v)))))

  (defun lcm-bin (type op a b compare)
    (lcm-words +lcm-bin+
               (list type (char-code (char op 0)) (if (> (length op) 1) (char-code (char op 1)) 0) compare)
               (lc-expr a) (lc-expr b)))

  (defun lcm-builtin (k a)
    (lcm-words +lcm-builtin+ (list k) (lc-expr a)))

  (defun lcm-conv (type a)
    (lcm-words +lcm-conv+ (list type) (lc-expr a)))

  (defun lcm-expr (h a)
    "the node of the word H of the arguments A, or NIL"
    (let* ((n (symbol-name h))
           (len (length n))
           (lead (if (> len 1) (char n 0) #\Space))
           (op (if (> len 1) (subseq n 1) "")))
      (when (and (member lead '(#\D #\S #\U #\I))
                 (member op '("+" "-" "*" "/" "%" "&" "!" "^" "<<" ">>" "<" "<=" ">" ">=" "=" "/=")
                         :test #'string=))
        (return-from lcm-expr
          (lcm-bin (case lead (#\D +lct-double+) (#\S +lct-float+) (#\U +lct-u64+) (t +lct-i64+))
                   (cond ((string= op "!") "|")
                         ((string= op "=") "==")
                         ((string= op "/=") "!=")
                         (t op))
                   (first a) (second a)
                   (cond ((member op '("<" "<=" ">" ">=" "=" "/=") :test #'string=) 1)
                         ((member op '("<<" ">>") :test #'string=) 2)
                         (t 0)))))
      (cond
        ((string= n "DSQRT") (lcm-builtin +lcm-sqrt+ (first a)))
        ((string= n "DBITS") (lcm-builtin +lcm-dbits+ (first a)))
        ((string= n "SBITS") (lcm-builtin +lcm-sbits+ (first a)))
        ((string= n "DBL")
         (if (integerp (first a))
             (lcm-words +lcm-fnum+ (list (ldb (byte 32 0) (first a)) (ldb (byte 32 32) (first a))))
             (lcm-builtin +lcm-dbl+ (first a))))
        ((string= n "SNG") (lcm-builtin +lcm-sng+ (first a)))
        ((string= n "D-OF") (lcm-conv +lct-double+ (first a)))
        ((string= n "S-OF") (lcm-conv +lct-float+ (first a)))
        ((string= n "I-D") (lcm-conv +lct-double+ (first a)))
        ((string= n "U-D") (lcm-words +lcm-conv+ (list +lct-double+) (lcm-conv +lct-u64+ (first a))))
        ((string= n "D-I") (lcm-conv +lct-i64+ (first a)))
        ((string= n "D-U") (lcm-conv +lct-u64+ (first a)))
        ((string= n "ADDR")
         (let ((c (assoc (first a) *lc-env*)))
           (unless c (error "libc: no variable ~A" (first a)))
           (lcm-words +lcm-addr+ (list (cdr c)))))
        ((string= n "INT-MIN") (lcm-words +lcm-limit+ (list 0)))
        ((string= n "INT-MAX") (lcm-words +lcm-limit+ (list 1)))
        ((string= n "LONG-BITS") (lcm-words +lcm-limit+ (list 2)))
        ((string= n "LLONG-BITS") (lcm-words +lcm-limit+ (list 3)))
        ((string= n "UCHAR-BITS") (lcm-words +lcm-limit+ (list 4)))
        ((string= n "USHORT-BITS") (lcm-words +lcm-limit+ (list 5)))
        ((string= n "UINT-BITS") (lcm-words +lcm-limit+ (list 6)))
        ((string= n "ULONG-BITS") (lcm-words +lcm-limit+ (list 7)))
        ((string= n "ULLONG-BITS") (lcm-words +lcm-limit+ (list 8)))
        (t nil)))))

;;; ---- in a run -------------------------------------------------------------------------------------------------

(declaim (type (simple-array (unsigned-byte 32) (8)) *lcm-sym*))
(defvar *lcm-sym* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)
  "the builtins' symbols, then errno's (5): a variable, or with --native its function (6)")

(defun lcm-ctype (code)
  "the C type of the library's type CODE, past libc.lisp's"
  (declare (type (unsigned-byte 32) code))
  (case code
    (7 (ct-basic +ct-double+))
    (8 (ct-basic +ct-float+))
    (9 (ct-basic +ct-ullong+))
    (10 (ct-basic +ct-llong+))
    (11 (ct-basic +ct-long+))
    (12 (ct-basic +ct-llong+))
    (13 (ct-ptr (ct-basic +ct-double+)))
    (14 (ct-ptr (ct-basic +ct-float+)))
    (15 (ct-ptr (ct-basic +ct-int+)))
    (16 (ct-ptr (ct-basic +ct-llong+)))
    (17 (ct-basic +ct-ldouble+))
    (18 (ct-basic +ct-ushort+))
    (19 (ct-basic +ct-ulong+))
    (20 (ct-basic +ct-ullong+))
    (t (ct-basic +ct-uchar+))))

(defun lcm-name (k)
  "the interned name of builtin K, 5 errno, 6 __xcc_errno"
  (declare (type (unsigned-byte 32) k))
  (let ((s (tx nscr)) (id 0))
    (declare (type (unsigned-byte 32) s id))
    (case k
      (0 (progn (scr-lit "__xcc_sqrt") (setq id (sym-intern-scr s 10))))
      (1 (progn (scr-lit "__xcc_dbits") (setq id (sym-intern-scr s 11))))
      (2 (progn (scr-lit "__xcc_dbl") (setq id (sym-intern-scr s 9))))
      (3 (progn (scr-lit "__xcc_sbits") (setq id (sym-intern-scr s 11))))
      (4 (progn (scr-lit "__xcc_sng") (setq id (sym-intern-scr s 9))))
      (5 (progn (scr-lit "errno") (setq id (sym-intern-scr s 5))))
      (t (progn (scr-lit "__xcc_errno") (setq id (sym-intern-scr s 11)))))
    (setf (tx nscr) s)
    id))

(defun lcm-function (name result argc arg)
  "a function of the name NAME that returns RESULT and takes ARG, or with ARGC 0 nothing"
  (declare (type (unsigned-byte 32) name result argc arg))
  (let ((ft (ct-new +ct-func+)) (fst (ct nfl)))
    (declare (type (unsigned-byte 32) ft fst))
    (when (= argc 1) (ct-field 0 arg 0))
    (setf (ct base ft) result (ct fst ft) fst (ct nf ft) argc)
    (sym-new name ft +cs-func+ 0)))

(defun lcm-symbols ()
  "the library unit's math builtins (errno is libc.lisp's static 0)"
  (let ((d (ct-basic +ct-double+)) (f (ct-basic +ct-float+)) (u (ct-basic +ct-ullong+)) (w (ct-basic +ct-uint+)))
    (declare (type (unsigned-byte 32) d f u w))
    (setf (aref *lcm-sym* 0) (lcm-function (lcm-name 0) d 1 d)
          (aref *lcm-sym* 1) (lcm-function (lcm-name 1) u 1 d)
          (aref *lcm-sym* 2) (lcm-function (lcm-name 2) d 1 u)
          (aref *lcm-sym* 3) (lcm-function (lcm-name 3) w 1 f)
          (aref *lcm-sym* 4) (lcm-function (lcm-name 4) f 1 w))))

(defun lcm-errno-decl (native)
  "the declaration that defines errno, or 0 when this unit does not"
  (declare (type (unsigned-byte 32) native))
  (if (or (= native 1) (= (sy stclass (aref *lcm-sym* 5)) +st-extern+))
      0
      (let ((dn (lc-new +ca-decl+ (ct-basic +ct-void+) 0 0)) (s (aref *lcm-sym* 5)))
        (declare (type (unsigned-byte 32) dn s))
        (setf (ca iv dn) s (ca t0 dn) 0 (ca t1 dn) 0 (sy decl s) dn)
        dn)))

(defun lcm-errno-stmt (value native)
  "errno = VALUE"
  (declare (type (unsigned-byte 32) value native))
  (let ((int (ct-basic +ct-int+)) (place 0))
    (declare (type (unsigned-byte 32) int place))
    (if (= native 1)
        (let* ((s (aref *lcm-sym* 6)) (mk (lmark)) (n (lc-new +ca-call+ (ct-ptr int) (lc-id s) (lfinish mk))))
          (declare (type (unsigned-byte 32) s mk n))
          (setf (ca c n) *lcount*)
          (setq place (lc-new +ca-deref+ int n 0)))
        (setq place (lc-id (aref *lcm-sym* 5))))
    (lc-new +ca-expr+ (ct-basic +ct-void+) (lc-assign place (lc-intnum value int)) 0)))

(defun lcm-call (k a)
  "a call of builtin K with the argument A"
  (declare (type (unsigned-byte 32) k a))
  (let* ((s (aref *lcm-sym* k)) (ft (sy ty s)) (mk (lmark)) (n 0))
    (declare (type (unsigned-byte 32) s ft mk n))
    (lpush (lc-cast a (ct fty (ct fst ft))))
    (setq n (lc-new +ca-call+ (ct base ft) (lc-id s) (lfinish mk)))
    (setf (ca c n) *lcount*)
    n))

(defun lcm-limit (k)
  (declare (type (unsigned-byte 32) k))
  (let* ((int (ct-basic +ct-int+)) (cb (tg-char-bits (ct tg)))
         (top (ash 1 (- (* (tg-size-int (ct tg)) cb) 1))))
    (declare (type (unsigned-byte 32) int cb) (type (signed-byte 64) top))
    (case k
      (0 (lc-intnum (- top) int))
      (1 (lc-intnum (- top 1) int))
      (2 (lc-intnum (* (tg-size-long (ct tg)) cb) int))
      (3 (lc-intnum (* (tg-size-llong (ct tg)) cb) int))
      (4 (lc-intnum cb int))
      (5 (lc-intnum (* (tg-size-short (ct tg)) cb) int))
      (6 (lc-intnum (* (tg-size-int (ct tg)) cb) int))
      (7 (lc-intnum (* (tg-size-long (ct tg)) cb) int))
      (t (lc-intnum (* (tg-size-llong (ct tg)) cb) int)))))

(defun lcm-arith (op c1 a b ty)
  "the operation of the characters OP and C1 on A and B, both of TY"
  (declare (type (unsigned-byte 32) op c1 a b ty))
  (lc-binary (lc-op-code op c1) ty a b))

(defun lcm-expr-node (op vars)
  "the expression of the code OP at *LC-PC*, past libc.lisp's; VARS the variables' symbols"
  (declare (type (unsigned-byte 32) op) (type (simple-array (unsigned-byte 32) (128)) vars))
  (let ((int (ct-basic +ct-int+)))
    (declare (type (unsigned-byte 32) int))
    (case op
      (#.+lcm-num64+
       (let* ((lo (lc-word)) (hi (lc-word)))
         (declare (type (unsigned-byte 32) lo hi))
         (lc-intnum (s64 (logior (ash hi 32) lo)) (ct-basic +ct-ullong+))))
      (#.+lcm-fnum+
       (let* ((lo (lc-word)) (hi (lc-word)) (n (lc-new +ca-fnum+ (ct-basic +ct-double+) 0 0)))
         (declare (type (unsigned-byte 32) lo hi n))
         (setf (ca iv n) (s64 (logior (ash hi 32) lo)))
         n))
      (#.+lcm-bin+
       (let* ((ty (lcm-ctype (lc-word))) (c0 (lc-word)) (c1 (lc-word)) (kind (lc-word))
              (a (lc-cast (lc-expr-node) ty)) (b (lc-expr-node)))
         (declare (type (unsigned-byte 32) ty c0 c1 kind a b))
         (cond
           ;; << and >>: the count is an int
           ((= kind 2) (lc-binary (if (= c0 60) +co-shl+ +co-shr+) ty a (lc-cast b int)))
           ((= kind 1) (lcm-arith c0 c1 a (lc-cast b ty) int))
           (t (lcm-arith c0 c1 a (lc-cast b ty) ty)))))
      (#.+lcm-builtin+
       (let* ((k (lc-word)) (a (lc-expr-node)))
         (declare (type (unsigned-byte 32) k a))
         (lcm-call k a)))
      (#.+lcm-conv+
       (let ((ty (lcm-ctype (lc-word))))
         (declare (type (unsigned-byte 32) ty))
         (lc-cast (lc-expr-node) ty)))
      (#.+lcm-addr+
       (let* ((s (aref vars (lc-word))) (n (lc-new +ca-addr+ (ct-ptr (sy ty s)) (lc-id s) 0)))
         (declare (type (unsigned-byte 32) s n))
         (setf (sy addr-taken s) 1)
         n))
      (#.+lcm-limit+ (lcm-limit (lc-word)))
      (t (xcc-full +full-ast+) 0))))

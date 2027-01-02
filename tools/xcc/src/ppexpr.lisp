;;;; ppexpr.lisp - the integer expressions of #if, #elif and #embed's limit (pp.c's cexp)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; C evaluates #if in intmax_t and uintmax_t with the usual arithmetic conversions: a U-suffixed or too
;;;; large constant is uintmax_t, and a negative operand is then converted to the large unsigned value. A
;;;; value is its 64 bits and whether it is unsigned (pp.c's struct cv): each function gives the bits and
;;;; leaves the flag in (CX U), which a caller takes before its next call. && and || do not evaluate the
;;;; operand that cannot change the result, nor ? : the arm not taken: SKIP counts the operands being
;;;; consumed so, where a division by zero is no error.

(in-package :xcc)

(defconstant +cx-buf+ 128)

(defstore cx *cx*
  (start) (n) (i) (err) (skip) (u)
  ;; a number's text, without C23's separators (pp.c's buf[128])
  (nbuf) (buf +cx-buf+ (unsigned-byte 8))
  ;; where num-scan's digits end (parse.lisp)
  (nend))
(defaccess cx *cx*)

(defconstant +u64-max+ #xFFFFFFFFFFFFFFFF)

(defun s64 (v)
  "the bits V as a signed 64-bit integer"
  (declare (type (unsigned-byte 64) v))
  (if (>= v #x8000000000000000) (- v #x10000000000000000) v))

(defun u64 (v)
  "the 64-bit pattern of the integer V"
  (declare (type (signed-byte 65) v))
  (ldb (byte 64 0) v))

(defun cvs (v) "a signed value" (declare (type (unsigned-byte 64) v)) (setf (cx u) 0) v)
(defun cvu (v) "an unsigned value" (declare (type (unsigned-byte 64) v)) (setf (cx u) 1) v)

(defmacro cx-is (text)
  "is the next token TEXT: then past it"
  `(and (< (cx i) (cx n)) (tok-is (+ (cx start) (cx i)) ,text)
        (progn (setf (cx i) (+ (cx i) 1)) t)))

(defun num-text (tok) (declare (type (unsigned-byte 32) tok)) (num-text-n tok +cx-buf+))

(defun num-text-n (tok sz)
  "token TOK's number without C23's digit separators into (CX BUF) -> 1, or 0: too long for a buffer of SZ
   bytes, or a separator that is not between two digits (pp.c's cf_num_text)"
  (declare (type (unsigned-byte 32) tok sz))
  (let* ((len (tk len tok))
         (pre (if (and (> len 2) (= (tb tok 0) 48)
                       (let ((c (tb tok 1))) (or (= c 120) (= c 88) (= c 98) (= c 66))))
                  2 0))
         (n 0) (ok 1))
    (declare (type (unsigned-byte 32) len pre n) (type (unsigned-byte 8) ok))
    (if (> (+ len 1) sz)
        (progn (setf (cx nbuf) 0) 0)
        (progn
          (dotimes (i len)
            (when (= ok 1)
              (let ((c (tb tok i)))
                (declare (type (unsigned-byte 32) c))
                (cond ((/= c 39) (setf (cx buf n) c) (setq n (+ n 1)))
                      ((or (= i 0) (= (+ i 1) len) (= i pre) (not (c-xdigit-p (tb tok (- i 1))))
                           (not (c-xdigit-p (tb tok (+ i 1)))))
                       (setq ok 0))))))
          (setf (cx nbuf) n)
          ok))))

(defun digit-value (c)
  "the value of digit C in any base up to 36, or 99"
  (declare (type (unsigned-byte 32) c))
  (cond ((c-digit-p c) (- c 48))
        ((and (>= c 97) (<= c 122)) (+ 10 (- c 97)))
        ((and (>= c 65) (<= c 90)) (+ 10 (- c 65)))
        (t 99)))

(defun strtoull-buf (from base)
  "strtoull of (CX BUF) from FROM in BASE, past the end of its digits: the value, the greatest when it
   does not fit (ERANGE)"
  (declare (type (unsigned-byte 32) from base))
  (let ((v 0) (k from) (over 0))
    (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) k) (type (unsigned-byte 8) over))
    (loop while (and (< k (cx nbuf)) (< (digit-value (cx buf k)) base))
          do (let ((x (+ (* v base) (digit-value (cx buf k)))))
               (if (> x +u64-max+) (setq over 1) (setq v x)))
             (setq k (+ k 1)))
    (if (= over 1) +u64-max+ v)))

(defun num-value ()
  "the value of the number in (CX BUF) (pp.c's cf_num_value: strtoull of base 0, 0b as base 2)"
  (let ((n (cx nbuf)))
    (declare (type (unsigned-byte 32) n))
    (cond ((and (>= n 2) (= (cx buf 0) 48) (or (= (cx buf 1) 98) (= (cx buf 1) 66))) (strtoull-buf 2 2))
          ((and (>= n 3) (= (cx buf 0) 48) (or (= (cx buf 1) 120) (= (cx buf 1) 88)) (c-xdigit-p (cx buf 2)))
           (strtoull-buf 2 16))
          ((and (>= n 1) (= (cx buf 0) 48)) (strtoull-buf 0 8))
          (t (strtoull-buf 0 10)))))

(defun cx-charval (tok)
  "the value of character constant TOK, as the C front end's lexer gives it (pp.c's cx_charval)"
  (declare (type (unsigned-byte 32) tok))
  (let* ((e (tk len tok)) (p 0) (v 0))
    (declare (type (unsigned-byte 32) e p) (type (unsigned-byte 64) v))
    (when (let ((c (tb tok 0))) (or (= c 76) (= c 117) (= c 85))) (setq p 1))
    (loop while (and (< p e) (/= (tb tok p) 39)) do (setq p (+ p 1)))
    (when (< p e) (setq p (+ p 1)))
    (cond ((>= p e) 0)
          ((/= (tb tok p) 92) (tb tok p))
          (t (setq p (+ p 1))
             (if (>= p e)
                 0
                 (let ((c (tb tok p)))
                   (declare (type (unsigned-byte 32) c))
                   (case c
                     (110 10) (116 9) (114 13) (97 7) (98 8) (102 12) (118 11) ((101 69) 27)
                     (92 92) (39 39) (34 34) (63 63)
                     (120 (setq p (+ p 1))
                      (loop while (and (< p e) (c-xdigit-p (tb tok p)))
                            do (setq v (ldb (byte 32 0) (+ (* v 16) (digit-value (tb tok p)))) p (+ p 1)))
                      v)
                     (t (if (and (>= c 48) (<= c 55))
                            (let ((k 0))
                              (declare (type (unsigned-byte 32) k))
                              (loop while (and (< k 3) (< p e) (>= (tb tok p) 48) (<= (tb tok p) 55))
                                    do (setq v (+ (* v 8) (- (tb tok p) 48)) p (+ p 1) k (+ k 1)))
                              v)
                            c)))))))))

(defun cx-prim ()
  (cond
    ((>= (cx i) (cx n)) (when (= (cx skip) 0) (setf (cx err) 1)) (cvs 0))
    ((cx-is "(")
     (let* ((v (cx-cond)) (u (cx u)))
       (declare (type (unsigned-byte 64) v) (type (unsigned-byte 32) u))
       (when (and (not (cx-is ")")) (= (cx skip) 0)) (setf (cx err) 1))
       (setf (cx u) u)
       v))
    ((or (cx-is "!") (and (= (pp cxx) 1) (cx-is "not"))) (cvs (if (= (cx-prim) 0) 1 0)))
    ((cx-is "-") (let ((v (cx-prim))) (declare (type (unsigned-byte 64) v)) (u64 (- 0 v))))
    ((cx-is "+") (cx-prim))
    ((or (cx-is "~") (and (= (pp cxx) 1) (cx-is "compl")))
     (let ((v (cx-prim))) (declare (type (unsigned-byte 64) v)) (logxor v +u64-max+)))
    (t
     (let ((tok (+ (cx start) (cx i))))
       (declare (type (unsigned-byte 32) tok))
       (setf (cx i) (+ (cx i) 1))
       (cond
         ((= (tk kind tok) +ck-num+)
          ;; a bad number is an error, but its value is still taken (pp.c's)
          (when (and (= (num-text tok) 0) (= (cx skip) 0)) (setf (cx err) 1))
          (progn
              (let ((x (num-value)) (u 0))
                (declare (type (unsigned-byte 64) x) (type (unsigned-byte 8) u))
                (dotimes (k (cx nbuf)) (when (or (= (cx buf k) 117) (= (cx buf k) 85)) (setq u 1)))
                ;; an unsuffixed constant too large for intmax_t is uintmax_t (GCC's extension)
                (when (> x #x7FFFFFFFFFFFFFFF) (setq u 1))
                (if (= u 1) (cvu x) (cvs x)))))
         ((= (tk kind tok) +ck-char+)
          (let ((q (cx-charval tok)) (c (tb tok 0)))
            (declare (type (unsigned-byte 64) q) (type (unsigned-byte 32) c))
            ;; a plain char constant has type int, and char is signed here: '\xff' is -1
            (case c
              ((76 117 85) (cvs (u64 (s64 (ldb (byte 64 0) (if (>= q #x80000000) (- q #x100000000) q))))))
              (t (cvs (u64 (let ((b (logand q 255))) (if (>= b 128) (- b 256) b))))))))
         ((= (tk kind tok) +ck-id+) (cvs (if (tok-is tok "true") 1 0)))
         (t (when (= (cx skip) 0) (setf (cx err) 1)) (cvs 0)))))))

;; the operators of each level, low to high (pp.c's ops[][5])
(defconstant +op-lor+ 1)
(defconstant +op-land+ 2)
(defconstant +op-or+ 3)
(defconstant +op-xor+ 4)
(defconstant +op-and+ 5)
(defconstant +op-eq+ 6)
(defconstant +op-ne+ 7)
(defconstant +op-le+ 8)
(defconstant +op-ge+ 9)
(defconstant +op-lt+ 10)
(defconstant +op-gt+ 11)
(defconstant +op-shl+ 12)
(defconstant +op-shr+ 13)
(defconstant +op-add+ 14)
(defconstant +op-sub+ 15)
(defconstant +op-mul+ 16)
(defconstant +op-div+ 17)
(defconstant +op-mod+ 18)

(defun cx-op (lev)
  "the operator of level LEV that comes next (then past it), or 0"
  (declare (type (unsigned-byte 32) lev))
  (let ((cxx (= (pp cxx) 1)))
    (case lev
      (0 (if (or (cx-is "||") (and cxx (cx-is "or"))) +op-lor+ 0))
      (1 (if (or (cx-is "&&") (and cxx (cx-is "and"))) +op-land+ 0))
      (2 (if (or (cx-is "|") (and cxx (cx-is "bitor"))) +op-or+ 0))
      (3 (if (or (cx-is "^") (and cxx (cx-is "xor"))) +op-xor+ 0))
      (4 (if (or (cx-is "&") (and cxx (cx-is "bitand"))) +op-and+ 0))
      (5 (cond ((cx-is "==") +op-eq+) ((or (cx-is "!=") (and cxx (cx-is "not_eq"))) +op-ne+) (t 0)))
      (6 (cond ((cx-is "<=") +op-le+) ((cx-is ">=") +op-ge+) ((cx-is "<") +op-lt+) ((cx-is ">") +op-gt+) (t 0)))
      (7 (cond ((cx-is "<<") +op-shl+) ((cx-is ">>") +op-shr+) (t 0)))
      (8 (cond ((cx-is "+") +op-add+) ((cx-is "-") +op-sub+) (t 0)))
      (t (cond ((cx-is "*") +op-mul+) ((cx-is "/") +op-div+) ((cx-is "%") +op-mod+) (t 0))))))

(defun cx-apply (op a au b bu)
  "A op B, each with its unsignedness -> the bits, the flag in (CX U)"
  (declare (type (unsigned-byte 32) op au bu) (type (unsigned-byte 64) a b))
  (let ((un (or (= au 1) (= bu 1))))
    (cond
      ((= op +op-lor+) (cvs (if (or (/= a 0) (/= b 0)) 1 0)))
      ((= op +op-land+) (cvs (if (and (/= a 0) (/= b 0)) 1 0)))
      ((= op +op-or+) (setf (cx u) (if un 1 0)) (logior a b))
      ((= op +op-xor+) (setf (cx u) (if un 1 0)) (logxor a b))
      ((= op +op-and+) (setf (cx u) (if un 1 0)) (logand a b))
      ((<= op +op-gt+)
       (let ((cmp (if un
                      (case op (6 (= a b)) (7 (= a b)) (8 (<= a b)) (9 (>= a b)) (10 (< a b)) (t (> a b)))
                      (let ((sa (s64 a)) (sb (s64 b)))
                        (declare (type (signed-byte 64) sa sb))
                        (case op (6 (= sa sb)) (7 (= sa sb)) (8 (<= sa sb)) (9 (>= sa sb)) (10 (< sa sb))
                              (t (> sa sb)))))))
         (cvs (cond
                ((= op +op-ne+) (if cmp 0 1))
                (cmp 1)
                (t 0)))))
      ((= op +op-shl+)
       (setf (cx u) au)
       (ldb (byte 64 0) (ash a (logand b 63))))
      ((= op +op-shr+)
       (setf (cx u) au)
       (if (= au 1) (ash a (- (logand b 63))) (u64 (ash (s64 a) (- (logand b 63))))))
      ((= op +op-add+) (setf (cx u) (if un 1 0)) (ldb (byte 64 0) (+ a b)))
      ((= op +op-sub+) (setf (cx u) (if un 1 0)) (ldb (byte 64 0) (- a b)))
      ((= op +op-mul+) (setf (cx u) (if un 1 0)) (ldb (byte 64 0) (* a b)))
      ((= b 0) (setf (cx err) 1 (cx u) au) a)
      (un (cvu (if (= op +op-div+) (floor a b) (mod a b))))
      ((= b +u64-max+)
       ;; INT64_MIN / -1 is no fault in the evaluator itself
       (cvs (if (= op +op-div+) (u64 (- 0 a)) 0)))
      (t (let ((sa (s64 a)) (sb (s64 b)))
           (declare (type (signed-byte 64) sa sb))
           (cvs (u64 (if (= op +op-div+) (truncate sa sb) (rem sa sb)))))))))

(defun cx-bin (lev)
  (declare (type (unsigned-byte 32) lev))
  (if (= lev 10)
      (cx-prim)
      (let* ((a (cx-bin (+ lev 1))) (au (cx u)) (more 1))
        (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) au) (type (unsigned-byte 8) more))
        (loop while (= more 1)
              do (let ((op (cx-op lev)))
                   (declare (type (unsigned-byte 32) op))
                   (cond
                     ((= op 0) (setq more 0))
                     ((and (= (cx skip) 0) (or (and (= op +op-lor+) (/= a 0)) (and (= op +op-land+) (= a 0))))
                      ;; the left operand decides: the right one is consumed, not evaluated
                      (setf (cx skip) (+ (cx skip) 1))
                      (cx-bin (+ lev 1))
                      (setf (cx skip) (- (cx skip) 1)))
                     (t (let* ((b (cx-bin (+ lev 1))) (bu (cx u)))
                          (declare (type (unsigned-byte 64) b) (type (unsigned-byte 32) bu))
                          (when (= (cx skip) 0)
                            (setq a (cx-apply op a au b bu) au (cx u))))))))
        (setf (cx u) au)
        a)))

(defun cx-cond ()
  (let* ((a (cx-bin 0)) (au (cx u)))
    (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) au))
    (cond
      ((not (cx-is "?")) (setf (cx u) au) a)
      ((/= a 0)
       (let* ((b (cx-cond)) (bu (cx u)))
         (declare (type (unsigned-byte 64) b) (type (unsigned-byte 32) bu))
         (when (and (not (cx-is ":")) (= (cx skip) 0)) (setf (cx err) 1))
         (setf (cx skip) (+ (cx skip) 1))
         (cx-cond)
         (setf (cx skip) (- (cx skip) 1))
         (setf (cx u) bu)
         b))
      (t
       (setf (cx skip) (+ (cx skip) 1))
       (cx-cond)
       (setf (cx skip) (- (cx skip) 1))
       (when (and (not (cx-is ":")) (= (cx skip) 0)) (setf (cx err) 1))
       (cx-cond)))))

(defun cx-eval (start n)
  "the expression of the N tokens from START -> its bits; (CX ERR) and (CX I) tell whether it was one"
  (declare (type (unsigned-byte 32) start n))
  (setf (cx start) start (cx n) n (cx i) 0 (cx err) 0 (cx skip) 0)
  (cx-cond))

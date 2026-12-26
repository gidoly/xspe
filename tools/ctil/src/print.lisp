;;;; print.lisp - the printer of ctil in Lisp: an object of the heap as PRIN1 prints it
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; btil's printer (tools/btil/src/print.c, with escapes: PRIN1), into a buffer of bytes: a symbol with
;;;; its package prefix when *PACKAGE* does not reach it and in bars when it would not read back, a float
;;;; in the fewest digits that read back as it (btil tries 1 to 17 digits with printf and strtod; here the
;;;; digits are exact, rdnum.lisp's scratch numbers, rounded to nearest and ties to even as glibc's printf,
;;;; and read back with the reader's own rounding). With ESC 0, as PRINC prints it. Not yet: *PRINT-CIRCLE*, *PRINT-READABLY*.

(in-package :ctil)

(defconstant +pr-out+ 4194304 "bytes of the printed text")
(defconstant +pr-digits+ 330 "digits of one integer: 1024 bits are 309")

(defstore prs *prs*
  (full) (nout) (out +pr-out+ (unsigned-byte 8))
  (esc)                                     ; 1 PRIN1, 0 PRINC
  (ndig) (dig +pr-digits+ (unsigned-byte 8)))

(defmacro prs (slot &optional (index nil index-p))
  (let ((reader (intern (format nil "PRS-~A" slot) :ctil)))
    (if index-p `(aref (,reader *prs*) ,index) `(,reader *prs*))))

(defun pr-byte (b)
  (declare (type u32 b))
  (let ((n (prs nout)))
    (declare (type u32 n))
    (cond ((>= n +pr-out+) (setf (prs full) 1))
          (t (setf (prs out n) (logand b 255) (prs nout) (+ n 1))))
    0))

(defmacro pr-lit (s)
  "the bytes of S, a string at build time"
  `(progn ,@(loop for c across s collect `(pr-byte ,(char-code c))) 0))

(defun pr-name (n)
  "the bytes of name N"
  (declare (type u32 n))
  (dotimes (i (nm-len n)) (pr-byte (nm-at n i)))
  0)

;;; ---- integers -----------------------------------------------------------------------------------

(defun pr-u64 (v)
  "V in decimal"
  (declare (type u64 v))
  (let ((n 0))
    (declare (type u32 n))
    (loop do (setf (prs dig n) (+ 48 (mod v 10)) n (+ n 1) v (floor v 10))
          while (> v 0))
    (loop while (> n 0) do (setq n (- n 1)) (pr-byte (prs dig n)))
    0))

(defun bn-div10 (x)
  "X = X / 10, rounded down: the remainder"
  (declare (type u32 x))
  (let ((r 0) (i (bns len x)))
    (declare (type u64 r) (type u32 i))
    (loop while (> i 0)
          do (setq i (- i 1))
             (let ((cur (+ (ash r 32) (bn-limb x i))))
               (declare (type u64 cur))
               (setf (bns limb (+ (* x +bn-limbs+) i)) (floor cur 10))
               (setq r (mod cur 10))))
    (bn-trim x)
    r))

(defun pr-big (h)
  "integer H of the heap (1024-bit two's complement) in decimal"
  (declare (type u32 h))
  (let ((neg (if (>= (big-limb h (- +big-limbs+ 1)) #x80000000) 1 0)) (borrow 1) (n 0))
    (declare (type u32 neg borrow n))
    ;; the magnitude into NUM: the limbs inverted and 1 added, for a negative one
    (dotimes (i +big-limbs+)
      (let ((v (if (= neg 1) (+ (logxor (big-limb h i) #xFFFFFFFF) borrow) (big-limb h i))))
        (declare (type u64 v))
        (setf (bns limb (+ (* +bn-num+ +bn-limbs+) i)) (logand v #xFFFFFFFF)
              borrow (if (> v #xFFFFFFFF) 1 0))))
    (setf (bns len +bn-num+) +big-limbs+)
    (bn-trim +bn-num+)
    (when (= neg 1) (pr-byte 45))
    (loop do (setf (prs dig n) (+ 48 (bn-div10 +bn-num+)) n (+ n 1))
          while (> (bns len +bn-num+) 0))
    (loop while (> n 0) do (setq n (- n 1)) (pr-byte (prs dig n)))
    0))

;;; ---- floats -------------------------------------------------------------------------------------

(defun bn-set64 (x v)
  "X = V, a 64-bit number"
  (declare (type u32 x) (type u64 v))
  (setf (bns limb (* x +bn-limbs+)) (logand v #xFFFFFFFF)
        (bns limb (+ (* x +bn-limbs+) 1)) (ash v -32)
        (bns len x) 2)
  (bn-trim x))

(defun bn-scale (x k)
  "X = X * 2^K, K at least 0"
  (declare (type u32 x k))
  (when (> k 0)
    (bn-shl +bn-t+ x k)
    (bn-copy x +bn-t+))
  0)

(defun pr-round-digits (m e prec ex)
  "M * 2^E rounded to an integer of PREC digits at the scale 10^(EX - PREC + 1), to nearest and ties to
   even: the integer"
  (declare (type u64 m) (type s32 e) (type u32 prec) (type s32 ex))
  (let ((k (- (- prec 1) ex)))
    (declare (type s32 k))
    (bn-set64 +bn-num+ m)
    (bn-scale +bn-num+ (if (> e 0) e 0))
    (dotimes (i (if (> k 0) k 0)) (bn-mul-add +bn-num+ 10 0))
    (bn-set +bn-den+ 1)
    (bn-scale +bn-den+ (if (< e 0) (- 0 e) 0))
    (dotimes (i (if (< k 0) (- 0 k) 0)) (bn-mul-add +bn-den+ 10 0))
    (bn-copy +bn-n2+ +bn-num+)
    (bn-copy +bn-d2+ +bn-den+)
    (let ((q (bn-divide)))
      (declare (type u64 q))
      (bn-shl +bn-t+ +bn-n2+ 1)
      (let ((c (bn-cmp +bn-t+ +bn-d2+)))
        (declare (type s32 c))
        (when (or (> c 0) (and (= c 0) (= (logand q 1) 1))) (setq q (+ q 1))))
      q)))

(defun pow10 (n)
  (declare (type u32 n))
  (let ((r 1))
    (declare (type u64 r))
    (dotimes (i n) (setq r (* r 10)))
    r))

(defun pr-float (bits dbl)
  "the float of BITS (a double when DBL is 1), as btil's fmt_float prints it"
  (declare (type u64 bits) (type u32 dbl))
  (let* ((neg (if (= dbl 1) (ash bits -63) (logand (ash bits -31) 1)))
         (ef (if (= dbl 1) (logand (ash bits -52) #x7FF) (logand (ash bits -23) #xFF)))
         (fr (if (= dbl 1) (logand bits #xFFFFFFFFFFFFF) (logand bits #x7FFFFF)))
         (emax (if (= dbl 1) #x7FF #xFF)))
    (declare (type u64 neg ef fr emax))
    (cond
      ((and (= ef emax) (/= fr 0)) (pr-lit "#<NaN>"))
      ((= ef emax) (if (= neg 1) (pr-lit "#<-Inf>") (pr-lit "#<+Inf>")))
      (t
       (let ((m (if (= ef 0) fr (logior fr (if (= dbl 1) #x10000000000000 #x800000))))
             (e (if (= dbl 1) (if (= ef 0) -1074 (- ef 1075)) (if (= ef 0) -149 (- ef 150))))
             (q 0) (ex 0) (prec 1) (done 0))
         (declare (type u64 m q) (type s32 e ex) (type u32 prec done))
         (when (= m 0) (setq done 1 q 0 ex 0))
         ;; the fewest digits that read back as the float
         (loop while (and (= done 0) (<= prec 17))
               do ;; ex: the decimal exponent of the float's first digit, from an estimate
                  (setq ex (floor (* (+ (- (integer-length m) 1) e) 30103) 100000))
                  (let ((tries 0))
                    (declare (type u32 tries))
                    (loop while (< tries 4)
                          do (setq q (pr-round-digits m e prec ex) tries (+ tries 1))
                             (cond ((>= q (pow10 prec)) (setq ex (+ ex 1)))
                                   ((< q (pow10 (- prec 1))) (setq ex (- ex 1)))
                                   (t (setq tries 9)))))
                  (bn-set64 +bn-num+ q)
                  (if (= (rd-round-float (if (= neg 1) 1 0) (+ (- ex prec) 1) dbl) bits)
                      (setq done 1)
                      (setq prec (+ prec 1))))
         (pr-float-digits neg q (if (= m 0) 1 prec) ex dbl))))
    0))

(defun pr-float-digits (neg q nd ex dbl)
  "the float of the ND digits of Q (the first at 10^EX), btil's layout: plain from 10^-3 to below 10^7,
   else one digit, the point, the rest and the exponent"
  (declare (type u64 neg q) (type u32 nd dbl) (type s32 ex))
  (dotimes (i nd)                               ; the digits, first to last
    (setf (prs dig (- nd 1 i)) (+ 48 (mod q 10)) q (floor q 10)))
  (loop while (and (> nd 1) (= (prs dig (- nd 1)) 48)) do (setq nd (- nd 1)))
  (when (= neg 1) (pr-byte 45))
  (cond ((and (>= ex -3) (< ex 7))
         (cond ((< ex 0)
                (pr-lit "0.")
                (let ((i -1)) (declare (type s32 i)) (loop while (> i ex) do (pr-byte 48) (setq i (- i 1))))
                (dotimes (i nd) (pr-byte (prs dig i))))
               (t (dotimes (i (+ ex 1)) (pr-byte (if (< i nd) (prs dig i) 48)))
                  (pr-byte 46)
                  (if (> nd (+ ex 1))
                      (let ((i (+ ex 1))) (declare (type u32 i)) (loop while (< i nd) do (pr-byte (prs dig i)) (setq i (+ i 1))))
                      (pr-byte 48))))
         (when (= dbl 1) (pr-lit "d0")))
        (t (pr-byte (prs dig 0))
           (pr-byte 46)
           (if (> nd 1)
               (let ((i 1)) (declare (type u32 i)) (loop while (< i nd) do (pr-byte (prs dig i)) (setq i (+ i 1))))
               (pr-byte 48))
           (pr-byte (if (= dbl 1) 100 101))
           (when (< ex 0) (pr-byte 45))
           (pr-u64 (if (< ex 0) (- 0 ex) ex))))
  0)

;;; ---- symbols ------------------------------------------------------------------------------------

(defun pr-lower-or-special (c)
  "byte C makes a symbol's name print in bars: lower case, a space, or one of ()'\"`,;|\\#"
  (declare (type u32 c))
  (or (and (>= c 97) (<= c 122)) (= c 32) (and (>= c 9) (<= c 13))
      (= c 40) (= c 41) (= c 39) (= c 34) (= c 96) (= c 44) (= c 59) (= c 124) (= c 92) (= c 35)))

(defun pr-needs-bars (n kw)
  "name N needs bars (btil's sym_needs_bars, on the name as btil keeps it: a keyword's with its colon)"
  (declare (type u32 n kw))
  (let ((len (nm-len n)) (r 0))
    (declare (type u32 len r))
    (cond ((and (= len 0) (= kw 0)) (setq r 1))
          (t (dotimes (i len) (when (pr-lower-or-special (nm-at n i)) (setq r 1)))
             (when (and (= r 0) (= kw 0))
               ;; it would read back as a number: [sign] digits and points, a digit among them
               (let ((digits 0) (other 0) (i (if (and (> len 0) (or (= (nm-at n 0) 43) (= (nm-at n 0) 45))) 1 0)))
                 (declare (type u32 digits other i))
                 (loop while (< i len)
                       do (let ((c (nm-at n i)))
                            (declare (type u32 c))
                            (cond ((and (>= c 48) (<= c 57)) (setq digits (+ digits 1)))
                                  ((/= c 46) (setq other (+ other 1)))))
                          (setq i (+ i 1)))
                 (when (or (and (> digits 0) (= other 0)) (and (= len 1) (= (nm-at n 0) 46)))
                   (setq r 1))))))
    r))

(defun pr-symbol (s)
  (declare (type u32 s))
  (let ((n (sym-name s)) (home (sym-home s)) (kw 0))
    (declare (type u32 n home kw))
    (cond ((= (prs esc) 0) (setq kw 2))
          ((= home +nil+) (pr-lit "#:"))
          ((= home (hps p-kw)) (setq kw 1) (pr-byte 58))
          ((/= (pkg-find-symbol (cur-pkg) n) s)
           (pr-name (pkg-name home))
           (if (/= (logand (sym-flags s) +sf-external+) 0) (pr-byte 58) (pr-lit "::"))))
    (cond ((= kw 2) (pr-name n))
          ((= (pr-needs-bars n kw) 1)
           (pr-byte 124)
           (dotimes (i (nm-len n))
             (let ((c (nm-at n i)))
               (declare (type u32 c))
               (when (or (= c 124) (= c 92)) (pr-byte 92))
               (pr-byte c)))
           (pr-byte 124))
          (t (pr-name n)))
    0))

;;; ---- objects ------------------------------------------------------------------------------------

(defun pr-quote-prefix (x)
  "for (QUOTE y), (FUNCTION y), ... of the reader's symbols: 1 to 5, else 0"
  (declare (type u32 x))
  (let ((h (hp-car x)) (d (hp-cdr x)))
    (declare (type u32 h d))
    (if (and (h-consp d) (= (hp-cdr d) +nil+))
        (cond ((= h (hps s-quote)) 1) ((= h (hps s-function)) 2) ((= h (hps s-quasi)) 3)
              ((= h (hps s-unquote)) 4) ((= h (hps s-splice)) 5) (t 0))
        0)))

(defun pr-obj (x)
  "object X as PRIN1 prints it"
  (declare (type u32 x))
  (let ((k (h-kind x)))
    (declare (type u32 k))
    (cond
      ((h-imm-p x) (pr-u64 (logand x #x7FFFFFFF)))
      ((= k +k-sym+) (pr-symbol x))
      ((= k +k-int+) (pr-big x))
      ((= k +k-flt+) (pr-float (hps fbits (h-index x)) (hps fdbl (h-index x))))
      ((and (= k +k-str+) (= (prs esc) 0))
       (let ((i (h-index x)))
         (declare (type u32 i))
         (dotimes (j (hps slen i)) (pr-byte (hps chars (+ (hps spos i) j))))))
      ((and (= k +k-chr+) (= (prs esc) 0)) (pr-byte (hps code (h-index x))))
      ((= k +k-str+)
       (pr-byte 34)
       (let ((i (h-index x)))
         (declare (type u32 i))
         (dotimes (j (hps slen i))
           (let ((c (hps chars (+ (hps spos i) j))))
             (declare (type u32 c))
             (when (or (= c 34) (= c 92)) (pr-byte 92))
             (pr-byte c))))
       (pr-byte 34))
      ((= k +k-chr+)
       (let ((c (hps code (h-index x))))
         (declare (type u32 c))
         (pr-lit "#\\")
         (cond ((= c 32) (pr-lit "Space")) ((= c 10) (pr-lit "Newline")) ((= c 9) (pr-lit "Tab"))
               ((= c 13) (pr-lit "Return")) ((= c 0) (pr-lit "Nul")) (t (pr-byte c)))))
      ((= k +k-cons+)
       (let ((q (pr-quote-prefix x)))
         (declare (type u32 q))
         (cond ((= q 1) (pr-byte 39)) ((= q 2) (pr-lit "#'")) ((= q 3) (pr-byte 96)) ((= q 4) (pr-byte 44))
               ((= q 5) (pr-lit ",@")))
         (cond ((> q 0) (pr-obj (hp-car (hp-cdr x))))
               (t (pr-byte 40)
                  (let ((more 1))
                    (declare (type u32 more))
                    (loop while (= more 1)
                          do (pr-obj (hp-car x))
                             (setq x (hp-cdr x))
                             (cond ((= x +nil+) (setq more 0))
                                   ((not (h-consp x)) (pr-lit " . ") (pr-obj x) (setq more 0))
                                   (t (pr-byte 32)))))
                  (pr-byte 41)))))
      ((= k +k-vec+)
       (pr-lit "#(")
       (let ((i (h-index x)))
         (declare (type u32 i))
         (dotimes (j (hps vlen i))
           (when (> j 0) (pr-byte 32))
           (pr-obj (hps elems (+ (hps vpos i) j)))))
       (pr-byte 41))
      ((= k +k-struct+)
       (pr-lit "#S(")
       (let ((i (h-index x)))
         (declare (type u32 i))
         (pr-obj (hps st-type i))
         (dotimes (j (hps st-len i))
           (pr-byte 32)
           (pr-obj (hps sslots (+ (hps st-pos i) j)))))
       (pr-byte 41))
      ((= k +k-pkg+) (pr-lit "#<PACKAGE ") (pr-name (pkg-name x)) (pr-byte 62))
      ((= k +k-prim+) (pr-lit "#<FUNCTION ") (pr-name (sym-name (hps p-sym (h-index x)))) (pr-byte 62))
      ((= k +k-fn+)
       (pr-lit "#<FUNCTION ")
       (if (= (hps c-name (h-index x)) +absent+) (pr-lit "LAMBDA") (pr-obj (hps c-name (h-index x))))
       (pr-byte 62))
      (t (pr-lit "#<?>")))
    0))

;;; ---- the entries --------------------------------------------------------------------------------

(ctil-entry pr-reset "pr_reset" () "an empty printed text" (setf (prs nout) 0 (prs full) 0 (prs esc) 1) 0)
(ctil-entry pr-print "pr_print" (h) "object H at the end of the printed text, as PRIN1 prints it: the
   length of the text, 0 when it is full"
  (declare (type u32 h))
  (pr-obj h)
  (if (= (prs full) 1) 0 (prs nout)))
(ctil-entry pr-out-byte "pr_out_byte" (i) "byte I of the printed text" (declare (type u32 i))
  (if (< i +pr-out+) (prs out i) 0))


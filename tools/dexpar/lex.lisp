;;;; lex.lisp - Java's lexical structure: UTF-8, unicode escapes, tokens and literal values
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [JLS21] chapter 3, and 4.2 for the ranges of the values. A source file is first a vector of UTF-16 code
;;;; units (3.1, 3.3), then a vector of tokens. ctil's strings hold one byte for each character, so a string
;;;; literal with a code unit above 255 is a vector of code units instead of a string (STRING-VALUE).
;;;; `>` is always a token of its own (3.5): the parser joins adjacent ones into >>, >>>, >= and >>=.

(in-package :dexpar)

(defvar *file* "" "the path of the file in hand, for the messages")

;; with *KEEP* a number, a refusal is said and counted, and the run goes on after its (catch 'class)
(defvar *keep* nil "the count of classes refused, when the run goes on to the next one")

(defun die (line fmt &rest args)
  (when *keep*
    (incf *keep*)
    (format t "dexpar: ~a:~d: ~?~%" *file* line fmt args)
    (throw 'class nil))
  (error "dexpar: ~a:~d: ~?" *file* line fmt args))

(defun refuse (line what)
  "what Java allows and dexpar does not parse"
  (die line "not parsed: ~a" what))

(defstruct (tok (:constructor make-tok (kind val line pos)))
  kind          ; :id :kw :op :int :long :float :double :char :string :int-min :long-min :eof
  val           ; a string for :id :kw :op, the value of a literal
  line
  pos)          ; the offset in code units, to see that two tokens touch

;;; ---- the source as code units (3.1, 3.3)

(defvar *src* nil "the code units of the file, after the unicode escapes")
(defvar *end* 0)
(defvar *escaped-terminators* nil "offsets of line terminators that an escape wrote: they end no source line")

(defun file-bytes (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence bytes s)
      bytes)))

(defun utf8-units (bytes)
  "the UTF-16 code units of BYTES and their count"
  (let* ((n (length bytes))
         (out (make-array n))
         (i 0)
         (k 0)
         (line 1))
    (flet ((continuation ()
             (incf i)
             (unless (and (< i n) (= (logand (aref bytes i) #xC0) #x80))
               (die line "invalid UTF-8"))
             (logand (aref bytes i) #x3F)))
      (loop while (< i n) do
        (let ((b (aref bytes i)))
          (cond ((< b #x80)
                 (when (= b 10) (incf line))
                 (setf (svref out k) b) (incf k))
                ((= (logand b #xE0) #xC0)
                 (setf (svref out k) (logior (ash (logand b #x1F) 6) (continuation))) (incf k))
                ((= (logand b #xF0) #xE0)
                 (let* ((m (continuation))
                        (l (continuation)))
                   (setf (svref out k) (logior (ash (logand b #x0F) 12) (ash m 6) l)) (incf k)))
                ((= (logand b #xF8) #xF0)
                 (let* ((h (continuation))
                        (m (continuation))
                        (l (continuation))
                        (c (- (logior (ash (logand b 7) 18) (ash h 12) (ash m 6) l) #x10000)))
                   (setf (svref out k) (+ #xD800 (ash c -10))) (incf k)
                   (setf (svref out k) (+ #xDC00 (logand c #x3FF))) (incf k)))
                (t (die line "invalid UTF-8"))))
        (incf i)))
    (values out k)))

(defun hex-value (u)
  "the value of the hexadecimal digit U, or nil"
  (cond ((<= 48 u 57) (- u 48))
        ((<= 97 u 102) (- u 87))
        ((<= 65 u 70) (- u 55))
        (t nil)))

(defun unicode-escapes (units n)
  "3.3: \\uXXXX is its code unit when an even number of raw backslashes precede it"
  (let ((out (make-array n))
        (i 0)
        (k 0)
        (slashes 0)
        (line 1))
    (setq *escaped-terminators* nil)
    (loop while (< i n) do
      (let ((u (svref units i)))
        (cond ((and (= u 92) (evenp slashes) (< (1+ i) n) (= (svref units (1+ i)) 117))
               (let ((j (1+ i))
                     (v 0))
                 (loop while (and (< j n) (= (svref units j) 117)) do (incf j))
                 (dotimes (d 4)
                   (let ((h (and (< j n) (hex-value (svref units j)))))
                     (unless h (die line "bad unicode escape"))
                     (setq v (+ (* v 16) h))
                     (incf j)))
                 (when (or (= v 10) (= v 13)) (push k *escaped-terminators*))
                 (setf (svref out k) v)
                 (incf k)
                 (setq slashes 0 i j)))
              (t
               (setq slashes (if (= u 92) (1+ slashes) 0))
               (when (= u 10) (incf line))
               (setf (svref out k) u)
               (incf k)
               (incf i)))))
    (values out k)))

(defun unit (i)
  "the code unit at I, or -1 past the end"
  (if (< i *end*) (svref *src* i) -1))

(defun units-string (from to)
  "the ASCII code units FROM below TO as a string"
  (let ((s (make-string (- to from))))
    (dotimes (i (- to from) s)
      (setf (char s i) (code-char (svref *src* (+ from i)))))))

(defun string-value (units)
  "a string literal's value: a string when each code unit fits a character of ctil, else a vector"
  (let ((n (length units)))
    (if (every (lambda (u) (< u 256)) units)
        (let ((s (make-string n))
              (i 0))
          (dolist (u units s)
            (setf (char s i) (code-char u))
            (incf i)))
        (let ((v (make-array n))
              (i 0))
          (dolist (u units v)
            (setf (svref v i) u)
            (incf i))))))

;;; ---- natural numbers past ctil's 1023 bits: little-endian lists of 16-bit limbs, zero is nil

(defun bn-muladd (a k c)
  "A * K + C"
  (let ((out nil))
    (dolist (limb a)
      (let ((v (+ (* limb k) c)))
        (push (logand v #xFFFF) out)
        (setq c (ash v -16))))
    (loop while (plusp c) do
      (push (logand c #xFFFF) out)
      (setq c (ash c -16)))
    (nreverse out)))

(defun bn-shl (a s)
  (if (null a)
      nil
      (let ((out (bn-muladd a (ash 1 (mod s 16)) 0)))
        (dotimes (i (floor s 16) out)
          (push 0 out)))))

(defun bn-bits (a)
  (if (null a)
      0
      (+ (* 16 (1- (length a))) (integer-length (car (last a))))))

(defun bn-cmp (a b)
  "-1, 0 or 1; neither has a high zero limb"
  (let ((la (length a))
        (lb (length b)))
    (cond ((< la lb) -1)
          ((> la lb) 1)
          (t (let ((r 0))
               (loop for x in a
                     for y in b
                     do (cond ((< x y) (setq r -1))
                              ((> x y) (setq r 1))))
               r)))))

(defun bn-sub (a b)
  "A - B, with A >= B"
  (let ((out nil)
        (borrow 0))
    (dolist (x a)
      (let ((v (- x (if b (car b) 0) borrow)))
        (setq b (cdr b))
        (setq borrow (if (minusp v) 1 0))
        (push (logand v #xFFFF) out)))
    (loop while (and out (zerop (car out))) do (pop out))
    (nreverse out)))

;;; ---- numbers (3.10.1, 3.10.2)

(defun round-bits (num den mbits emin maxb line)
  "the IEEE 754 bits of NUM/DEN (bignums, not zero), to nearest even: MBITS of significand, the exponent of the
   least subnormal EMIN, the exponent field of infinity MAXB"
  (let ((e (max emin (- (bn-bits num) (bn-bits den) mbits)))
        (q 0))
    (if (>= e 0)
        (setq den (bn-shl den e))
        (setq num (bn-shl num (- e))))
    (when (>= (bn-cmp num (bn-shl den mbits)) 0)
      (incf e)
      (setq den (bn-shl den 1)))
    (loop for i from (1- mbits) downto 0 do
      (let ((s (bn-shl den i)))
        (when (>= (bn-cmp num s) 0)
          (setq num (bn-sub num s))
          (setq q (+ q (ash 1 i))))))
    (let ((half (bn-cmp (bn-shl num 1) den)))
      (when (or (> half 0) (and (= half 0) (oddp q)))
        (incf q)))
    (when (= q (ash 1 mbits))
      (setq q (ash 1 (1- mbits)))
      (incf e))
    (cond ((= q 0) (die line "a floating-point literal rounds to zero"))
          ((< q (ash 1 (1- mbits))) q)
          (t (let ((biased (+ (- e emin) 1)))
               (when (>= biased maxb)
                 (die line "a floating-point literal is too large"))
               (+ (ash biased (1- mbits)) (- q (ash 1 (1- mbits)))))))))

(defun float-bits (digits radix exp10or2 float-p line)
  "the bits of the literal DIGITS (a list of digit values in RADIX, 10 or 16) times 10 or 2 to the EXP10OR2"
  (let ((num nil)
        (den (list 1))
        (count 0))
    (dolist (d digits)
      (setq num (bn-muladd num radix d))
      (when num (incf count)))
    (if (null num)
        0
        (let ((size (if (= radix 10) (+ exp10or2 count) (+ exp10or2 (* 4 count)))))
          (when (> size 1200) (die line "a floating-point literal is too large"))
          (when (< size -1200) (die line "a floating-point literal rounds to zero"))
          (cond
            ((= radix 10)
              (if (>= exp10or2 0)
                  (dotimes (i exp10or2) (setq num (bn-muladd num 10 0)))
                  (dotimes (i (- exp10or2)) (setq den (bn-muladd den 10 0)))))
            ((>= exp10or2 0) (setq num (bn-shl num exp10or2)))
            (t (setq den (bn-shl den (- exp10or2)))))
          (if float-p
              (round-bits num den 24 -149 255 line)
              (round-bits num den 53 -1074 2047 line))))))

(defun scan-digits (i radix)
  "the digit values from I in RADIX, underscores between them, and the offset after them"
  (let ((out nil))
    (loop
      (let* ((u (unit i))
             (d (hex-value u)))
        (cond ((and d (< d radix)) (push d out) (incf i))
              ((and (= u 95) out) (incf i))
              (t (return (values (nreverse out) i))))))))

(defun digits-integer (digits radix limit line)
  (let ((v 0))
    (dolist (d digits v)
      (setq v (+ (* v radix) d))
      (when (> v limit) (die line "an integer literal is too large")))))

(defun exponent-part (i line)
  "the signed exponent from I (after e or p) and the offset after it"
  (let ((sign 1))
    (cond ((= (unit i) 43) (incf i))
          ((= (unit i) 45) (setq sign -1) (incf i)))
    (multiple-value-bind (digits j) (scan-digits i 10)
      (unless digits (die line "an exponent has no digits"))
      (let ((v 0))
        (dolist (d digits)
          (setq v (min 100000 (+ (* v 10) d))))
        (values (* sign v) j)))))

(defun integer-token (digits radix i line pos)
  "the token of an integer literal that ends at I, and the offset after its suffix"
  (let* ((long-p (or (= (unit i) 76) (= (unit i) 108)))
         (bits (if long-p 64 32))
         (v (digits-integer digits radix (1- (ash 1 bits)) line))
         (half (ash 1 (1- bits)))
         (kind (if long-p :long :int)))
    (when long-p (incf i))
    (cond ((/= radix 10)
           (when (>= v half) (setq v (- v (ash 1 bits)))))
          ((= v half)
           (setq kind (if long-p :long-min :int-min)))
          ((> v half) (die line "an integer literal is too large")))
    (values (make-tok kind v line pos) i)))

(defun float-token (digits radix exp i line pos)
  (let* ((u (unit i))
         (float-p (or (= u 102) (= u 70))))
    (when (or float-p (= u 100) (= u 68)) (incf i))
    (values (make-tok (if float-p :float :double) (float-bits digits radix exp float-p line) line pos) i)))

(defun number-token (i line)
  (let ((pos i)
        (x (logior (unit (1+ i)) 32)))
    (cond
      ((and (= (unit i) 48) (= x 120))                                   ; 0x
       (multiple-value-bind (whole j) (scan-digits (+ i 2) 16)
         (let ((fraction nil)
               (dot nil))
           (when (= (unit j) 46)
             (setq dot t)
             (multiple-value-bind (f k) (scan-digits (1+ j) 16)
               (setq fraction f j k)))
           (unless (or whole fraction) (die line "a hexadecimal literal has no digits"))
           (cond ((= (logior (unit j) 32) 112)                           ; p
                  (multiple-value-bind (exp k) (exponent-part (1+ j) line)
                    (float-token (append whole fraction) 16 (- exp (* 4 (length fraction))) k line pos)))
                 (dot (die line "a hexadecimal floating-point literal needs an exponent"))
                 (t (integer-token whole 16 j line pos))))))
      ((and (= (unit i) 48) (= x 98))                                    ; 0b
       (multiple-value-bind (digits j) (scan-digits (+ i 2) 2)
         (unless digits (die line "a binary literal has no digits"))
         (integer-token digits 2 j line pos)))
      (t
       (multiple-value-bind (whole j) (scan-digits i 10)
         (let ((fraction nil)
               (exp 0)
               (float-p nil))
           (when (= (unit j) 46)
             (setq float-p t)
             (multiple-value-bind (f k) (scan-digits (1+ j) 10)
               (setq fraction f j k)))
           (when (= (logior (unit j) 32) 101)                            ; e
             (setq float-p t)
             (multiple-value-bind (e k) (exponent-part (1+ j) line)
               (setq exp e j k)))
           (when (member (unit j) '(102 70 100 68))
             (setq float-p t))
           (cond (float-p (float-token (append whole fraction) 10 (- exp (length fraction)) j line pos))
                 ((and (> (length whole) 1) (= (car whole) 0))
                  (when (some (lambda (d) (> d 7)) whole) (die line "a bad octal literal"))
                  (integer-token (cdr whole) 8 j line pos))
                 (t (integer-token whole 10 j line pos)))))))))

;;; ---- characters and strings (3.10.4, 3.10.5, 3.10.7)

(defun escape-value (i line)
  "the code unit of the character or escape at I, and the offset after it"
  (let ((u (unit i)))
    (cond ((or (= u -1) (= u 10) (= u 13)) (die line "an unterminated literal"))
          ((/= u 92) (values u (1+ i)))
          (t
           (let ((c (unit (1+ i))))
             (cond ((= c 98) (values 8 (+ i 2)))                         ; b
                   ((= c 116) (values 9 (+ i 2)))                        ; t
                   ((= c 110) (values 10 (+ i 2)))                       ; n
                   ((= c 102) (values 12 (+ i 2)))                       ; f
                   ((= c 114) (values 13 (+ i 2)))                       ; r
                   ((= c 115) (values 32 (+ i 2)))                       ; s
                   ((or (= c 34) (= c 39) (= c 92)) (values c (+ i 2)))
                   ((<= 48 c 55)
                    (let ((v (- c 48))
                          (j (+ i 2))
                          (more (if (<= c 51) 2 1)))
                      (loop while (and (plusp more) (<= 48 (unit j) 55)) do
                        (setq v (+ (* v 8) (- (unit j) 48)))
                        (incf j)
                        (decf more))
                      (values v j)))
                   (t (die line "a bad escape"))))))))

(defun string-token (i line)
  (when (and (= (unit (1+ i)) 34) (= (unit (+ i 2)) 34))
    (refuse line "text blocks"))
  (let ((out nil)
        (j (1+ i)))
    (loop while (/= (unit j) 34) do
      (multiple-value-bind (v k) (escape-value j line)
        (push v out)
        (setq j k)))
    (values (make-tok :string (string-value (nreverse out)) line i) (1+ j))))

(defun char-token (i line)
  (when (= (unit (1+ i)) 39) (die line "an empty character literal"))
  (multiple-value-bind (v j) (escape-value (1+ i) line)
    (unless (= (unit j) 39) (die line "a bad character literal"))
    (values (make-tok :char v line i) (1+ j))))

;;; ---- the tokens (3.5 to 3.9, 3.11, 3.12)

(defvar *keywords*
  (let ((h (make-hash-table :test 'equal)))
    (dolist (k '("abstract" "assert" "boolean" "break" "byte" "case" "catch" "char" "class" "const"
                 "continue" "default" "do" "double" "else" "enum" "extends" "final" "finally" "float" "for"
                 "goto" "if" "implements" "import" "instanceof" "int" "interface" "long" "native" "new"
                 "package" "private" "protected" "public" "return" "short" "static" "strictfp" "super"
                 "switch" "synchronized" "this" "throw" "throws" "transient" "try" "void" "volatile" "while"
                 "true" "false" "null"))
      (setf (gethash k h) k))
    h))

(defvar *operators*
  (let ((h (make-hash-table :test 'equal)))
    (dolist (o '("<<=" "..." "->" "::" "++" "--" "&&" "||" "<=" "==" "!=" "+=" "-=" "*=" "/=" "%=" "&=" "|="
                 "^=" "<<" "(" ")" "{" "}" "[" "]" ";" "," "." "@" "=" "<" ">" "!" "~" "?" ":" "+" "-" "*" "/"
                 "&" "|" "^" "%"))
      (setf (gethash o h) o))
    h))

(defun letter-unit-p (u)
  (or (<= 97 u 122) (<= 65 u 90) (= u 95) (= u 36)))

(defun word-unit-p (u)
  (or (letter-unit-p u) (<= 48 u 57)))

(defun operator-token (i line)
  (let ((n (min 3 (- *end* i))))
    (loop
      (when (zerop n) (die line "a character that starts no token: code ~d" (unit i)))
      (let ((o (and (< (unit i) 128)
                    (or (< n 2) (< (unit (+ i 1)) 128))
                    (or (< n 3) (< (unit (+ i 2)) 128))
                    (gethash (units-string i (+ i n)) *operators*))))
        (when o
          (return (values (make-tok :op o line i) (+ i n)))))
      (decf n))))

(defun tokenize (path)
  "the tokens of the file at PATH, a vector that ends with one :eof"
  (multiple-value-bind (units n) (utf8-units (file-bytes path))
    (multiple-value-bind (src end) (unicode-escapes units n)
      (tokenize-units src end))))

(defun string-units (text)
  "the code units of the ASCII text TEXT"
  (let ((v (make-array (length text))))
    (dotimes (i (length text) v)
      (setf (svref v i) (char-code (char text i))))))

(defun tokenize-units (src &optional (end (length src)))
  "the tokens of the code units SRC below END"
  (setq *src* src *end* end)
  (let ((out nil)
        (count 0)
        (i (if (= (unit 0) #xFEFF) 1 0))
        (line 1))
    (flet ((newline-p (i)
             (let ((u (unit i)))
               (and (or (= u 10) (and (= u 13) (/= (unit (1+ i)) 10)))
                    (not (member i *escaped-terminators*))))))
      (loop while (< i *end*) do
        (let ((u (unit i))
              (next (unit (1+ i)))
              (token nil))
          (cond
            ((or (= u 32) (= u 9) (= u 10) (= u 12) (= u 13) (and (= u 26) (= i (1- *end*))))
             (when (newline-p i) (incf line))
             (incf i))
            ((and (= u 47) (= next 47))                                  ; //
             (loop while (and (< i *end*) (/= (unit i) 10) (/= (unit i) 13)) do (incf i)))
            ((and (= u 47) (= next 42))                                  ; /*
             (incf i 2)
             (loop until (and (= (unit i) 42) (= (unit (1+ i)) 47)) do
               (when (>= i *end*) (die line "an unterminated comment"))
               (when (newline-p i) (incf line))
               (incf i))
             (incf i 2))
            ((letter-unit-p u)
             (let ((j (1+ i)))
               (loop while (word-unit-p (unit j)) do (incf j))
               (when (>= (unit j) 128) (refuse line "non-ASCII identifiers"))
               (let* ((s (units-string i j))
                      (k (gethash s *keywords*)))
                 (when (string= s "_") (refuse line "the name `_`"))
                 (setq token (make-tok (if k :kw :id) (or k s) line i))
                 (setq i j))))
            ((or (<= 48 u 57) (and (= u 46) (<= 48 next 57)))
             (multiple-value-bind (tk j) (number-token i line)
               (when (word-unit-p (unit j)) (die line "a bad number"))
               (setq token tk i j)))
            ((= u 34)
             (multiple-value-bind (tk j) (string-token i line)
               (setq token tk i j)))
            ((= u 39)
             (multiple-value-bind (tk j) (char-token i line)
               (setq token tk i j)))
            ((>= u 128) (refuse line "non-ASCII identifiers"))
            (t
             (multiple-value-bind (tk j) (operator-token i line)
               (setq token tk i j))))
          (when token
            (push token out)
            (incf count)))))
    (push (make-tok :eof "end of file" line *end*) out)
    (let ((v (make-array (1+ count))))
      (loop for k from count downto 0 do
        (setf (svref v k) (pop out)))
      v)))

(defun prefixp (prefix s)
  "true when the string S starts with PREFIX"
  (and (<= (length prefix) (length s)) (string= prefix s :end2 (length prefix))))

;;;; read.lisp - the reader of ctil in Lisp: Common Lisp's standard syntax into the heap
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; btil's reader (tools/btil/src/reader.c), step for step, into the heap (heap.lisp): the same syntax,
;;;; the same errors, the same lines, and each symbol interned as it is read, in *PACKAGE*. #. evaluates
;;;; when the evaluator is active and *READ-EVAL* is non-nil, and is refused (+rd-err-eval+) otherwise. Every
;;;; function here is in the static subset. Bytes are ASCII codes: 10 newline, 40 (, 41 ), 59 ;, ...

(in-package :ctil)

;;; ---- capacities and codes -----------------------------------------------------------------------

;; The largest file of the tree, src/os/orbis/gen/nids.lisp, is 2.2 MB of text and 37106 lists.
(defconstant +rd-text+ 4194304 "bytes of one text")
(defconstant +rd-tops+ 65536 "top-level forms of one text")
(defconstant +rd-labels+ 64 "#n= labels in one top-level form")
(defconstant +rd-tok+ 65536 "bytes of one token")

;; why the read stopped (RD-FAILED), btil's messages; RD-FAIL-ARG and RD-FAIL-ARG2 give the detail
(defconstant +rd-err-comment+ 1 "unterminated #| comment")
(defconstant +rd-err-bar+ 2 "unterminated |symbol|")
(defconstant +rd-err-escape+ 3 "\\ at end of input")
(defconstant +rd-err-bits+ 4 "integer literal exceeds 1023 bits")
(defconstant +rd-err-dot+ 5 "dot context error")
(defconstant +rd-err-ratio+ 6 "ratios are not supported")
(defconstant +rd-err-feature+ 7 "bad feature expression")
(defconstant +rd-err-list+ 8 "unterminated list")
(defconstant +rd-err-dot-start+ 9 "dot at start of list")
(defconstant +rd-err-dot-more+ 10 "more than one object after dot")
(defconstant +rd-err-char-end+ 11 "#\\ at end of input")
(defconstant +rd-err-char-name+ 12 "unknown character name")
(defconstant +rd-err-radix+ 13 "bad radix")
(defconstant +rd-err-digits+ 14 "bad digits for radix")
(defconstant +rd-err-label-none+ 15 "#= with no label number")
(defconstant +rd-err-label-twice+ 16 "a #n= label defined twice")
(defconstant +rd-err-ref-none+ 17 "## with no label number")
(defconstant +rd-err-ref-unknown+ 18 "#n# with no #n= before it")
(defconstant +rd-err-ref-circular+ 19 "#n# inside its own #n= object")
(defconstant +rd-err-dispatch+ 20 "unknown # dispatch")
(defconstant +rd-err-close+ 21 "unexpected )")
(defconstant +rd-err-string+ 22 "unterminated string")
(defconstant +rd-err-missing+ 23 "missing object after ...: RD-FAIL-ARG is a +rd-after-...+")
(defconstant +rd-full+ 24 "a capacity is full: RD-FAIL-ARG is a +rd-cap-...+, or 0 and the heap's FULL")
(defconstant +rd-err-no-package+ 25 "there is no package named RD-FAIL-ARG (a name)")
(defconstant +rd-err-not-external+ 26 "symbol RD-FAIL-ARG is not external in package RD-FAIL-ARG2 (names)")
(defconstant +rd-err-eval+ 27 "#. with *read-eval* nil")

;; after what an object is missing (+rd-err-missing+)
(defconstant +rd-after-dot+ 1)
(defconstant +rd-after-function+ 2 "#'")
(defconstant +rd-after-quote+ 3 "'")
(defconstant +rd-after-quasi+ 4 "`")
(defconstant +rd-after-splice+ 5 ",@")
(defconstant +rd-after-unquote+ 6 ",")
(defconstant +rd-after-feature-expr+ 7 "#+ or #-: the feature expression")
(defconstant +rd-after-feature+ 8 "#+ or #-: the object")
(defconstant +rd-after-label+ 9 "#n=")
(defconstant +rd-after-eval+ 10 "#.")

;; which capacity is full (+rd-full+)
(defconstant +rd-cap-heap+ 0 "the heap's: its FULL says which")
(defconstant +rd-cap-text+ 1)
(defconstant +rd-cap-tops+ 5)
(defconstant +rd-cap-labels+ 7)
(defconstant +rd-cap-float+ 8 "the digits of a float: the scratch numbers of rdnum.lisp")
(defconstant +rd-cap-tok+ 9)

;;; ---- the reader's state -------------------------------------------------------------------------

(defstore rds *rds*
  (failed) (fail-arg) (fail-arg2) (fail-line)
  ;; the text and where the reader is in it
  (ntext) (pos) (line) (suppress) (eval-ok)
  (text +rd-text+ (unsigned-byte 8))
  ;; the top-level forms read, and the place in the text after each
  (ntop) (top +rd-tops+) (top-end +rd-tops+)
  ;; the #n= labels of the top-level form being read: the number, the object, 1 once it is read
  (nlabel) (label-n +rd-labels+) (label-obj +rd-labels+) (label-done +rd-labels+)
  ;; the object READ1 gave; the token READ-TOKEN read, and 1 when it had | or \
  (out) (ntok) (tok-esc) (tok +rd-tok+ (unsigned-byte 8)))

(defmacro rds (slot &optional (index nil index-p))
  "the reader's counter SLOT, or element INDEX of its array SLOT"
  (let ((reader (intern (format nil "RDS-~A" slot) :ctil)))
    (if index-p `(aref (,reader *rds*) ,index) `(,reader *rds*))))

(defun rd-fail (code arg)
  "stop the read with CODE and its detail ARG; the first cause is kept"
  (declare (type u32 code arg))
  (when (= (rds failed) 0)
    (setf (rds failed) code (rds fail-arg) arg (rds fail-arg2) 0 (rds fail-line) (rds line)))
  0)

(defun rd-heap-full-p ()
  "the heap is full: the read stops"
  (when (and (/= (hps full) 0) (= (rds failed) 0))
    (rd-fail +rd-full+ +rd-cap-heap+))
  (/= (rds failed) 0))

(defun rd-cons (a d line)
  (declare (type u32 a d line))
  (hp-cons a d line))

;;; ---- characters ---------------------------------------------------------------------------------

(defun rd-peek ()
  "the next byte, -1 at the end"
  (if (< (rds pos) (rds ntext)) (rds text (rds pos)) -1))

(defun rd-getc ()
  "the next byte, taken; -1 at the end"
  (let ((c (rd-peek)))
    (declare (type s32 c))
    (when (>= c 0)
      (setf (rds pos) (+ (rds pos) 1))
      (when (= c 10) (setf (rds line) (+ (rds line) 1))))
    c))

(defun rd-peek2 ()
  "the byte after the next, -1 at the end"
  (if (< (+ (rds pos) 1) (rds ntext)) (rds text (+ (rds pos) 1)) -1))

(defun rd-space-p (c)
  "C's isspace: space, tab, newline, vertical tab, form feed, return"
  (declare (type s32 c))
  (or (= c 32) (and (>= c 9) (<= c 13))))

(defun rd-term-p (c)
  "C ends a token"
  (declare (type s32 c))
  (or (= c -1) (rd-space-p c) (= c 40) (= c 41) (= c 39) (= c 34) (= c 59) (= c 96) (= c 44)))

(defun rd-upper (c)
  (declare (type s32 c))
  (if (and (>= c 97) (<= c 122)) (- c 32) c))

(defun rd-skip-ws ()
  "past spaces, ; comments and #| |# comments, which nest"
  (let ((more 1))
    (declare (type u32 more))
    (loop while (and (= more 1) (= (rds failed) 0))
          do (let ((c (rd-peek)))
               (declare (type s32 c))
               (cond ((rd-space-p c) (rd-getc))
                     ((= c 59) (let ((d (rd-getc)))
                                 (declare (type s32 d))
                                 (loop while (and (/= d -1) (/= d 10)) do (setq d (rd-getc)))))
                     ((and (= c 35) (= (rd-peek2) 124))
                      (rd-getc) (rd-getc)
                      (let ((depth 1))
                        (declare (type u32 depth))
                        (loop while (and (> depth 0) (= (rds failed) 0))
                              do (let ((d (rd-getc)))
                                   (declare (type s32 d))
                                   (cond ((= d -1) (rd-fail +rd-err-comment+ 0))
                                         ((and (= d 124) (= (rd-peek) 35)) (rd-getc) (setq depth (- depth 1)))
                                         ((and (= d 35) (= (rd-peek) 124)) (rd-getc) (setq depth (+ depth 1))))))))
                     (t (setq more 0)))))
    0))

;;; ---- tokens -------------------------------------------------------------------------------------

(defun rd-tok-add (c)
  (declare (type s32 c))
  (cond ((>= (rds ntok) +rd-tok+) (rd-fail +rd-full+ +rd-cap-tok+))
        (t (setf (rds tok (rds ntok)) (logand c 255) (rds ntok) (+ (rds ntok) 1)) 0)))

(defun rd-read-token ()
  "a token's bytes in TOK: upper case but where | or \\ escape them; TOK-ESC 1 when one did"
  (setf (rds ntok) 0 (rds tok-esc) 0)
  (let ((more 1))
    (declare (type u32 more))
    (loop while (and (= more 1) (= (rds failed) 0))
          do (let ((c (rd-peek)))
               (declare (type s32 c))
               (cond ((= c 124)
                      (rd-getc)
                      (setf (rds tok-esc) 1)
                      (let ((in 1))
                        (declare (type u32 in))
                        (loop while (and (= in 1) (= (rds failed) 0))
                              do (let ((d (rd-getc)))
                                   (declare (type s32 d))
                                   (cond ((= d -1) (rd-fail +rd-err-bar+ 0))
                                         ((= d 124) (setq in 0))
                                         (t (when (= d 92) (setq d (rd-getc)))
                                            (rd-tok-add d)))))))
                     ((= c 92)
                      (rd-getc)
                      (setf (rds tok-esc) 1)
                      (let ((d (rd-getc)))
                        (declare (type s32 d))
                        (if (= d -1) (rd-fail +rd-err-escape+ 0) (rd-tok-add d))))
                     ((rd-term-p c) (setq more 0))
                     (t (rd-getc) (rd-tok-add (rd-upper c)))))))
  0)

(defun rd-token-has (byte from)
  "the place of BYTE's first copy in the token from FROM, -1 when it has none"
  (declare (type u32 byte from))
  (let ((i from) (r -1))
    (declare (type u32 i) (type s32 r))
    (loop while (and (< i (rds ntok)) (< r 0))
          do (when (= (rds tok i) byte) (setq r i))
             (setq i (+ i 1)))
    r))

(defun rd-tok-name (from to)
  "the name of the token's bytes FROM to TO"
  (declare (type u32 from to))
  (let ((at (hps nbytes)) (i from))
    (declare (type u32 at i))
    (loop while (< i to) do (nm-byte (rds tok i)) (setq i (+ i 1)))
    (nm-find-tail at)))

(defun rd-token-object (line)
  "the object of the token just read (btil's token_to_obj): a number, or a symbol interned"
  (declare (type u32 line))
  (let ((n (rds ntok)) (r +nil+) (done 0))
    (declare (type u32 n r done))
    (cond
      ((= (rds suppress) 1) (setq done 1))      ; a skipped form's tokens mean nothing: NIL
      ((= (rds tok-esc) 0)
       (let ((k (rd-parse-int 0 n 10)))
         (declare (type s64 k))
         (cond ((>= k 0) (setq r k done 1))
               ((= k -2) (rd-fail +rd-err-bits+ 0) (setq done 1))
               (t (let ((f (rd-parse-float 0 n)))
                    (declare (type s64 f))
                    (cond ((>= f 0) (setq r f done 1))
                          ((/= (rds failed) 0) (setq done 1))
                          ((and (= n 1) (= (rds tok 0) 46)) (rd-fail +rd-err-dot+ 0) (setq done 1))
                          ((and (>= (rd-token-has 47 0) 0) (> n 0) (>= (rds tok 0) 48) (<= (rds tok 0) 57))
                           (rd-fail +rd-err-ratio+ 0) (setq done 1)))))))))
    (when (= done 0)
      (let ((colon (if (= (rds tok-esc) 1) -1 (rd-token-has 58 0))))
        (declare (type s32 colon))
        (cond ((> colon 0)
               ;; PKG:NAME, PKG::NAME
               (let* ((dbl (if (and (< (+ colon 1) n) (= (rds tok (+ colon 1)) 58)) 1 0))
                      (rest (+ colon 1 dbl))
                      (pname (rd-tok-name 0 colon))
                      (p (pkg-find pname))
                      (name (rd-tok-name rest n)))
                 (declare (type u32 dbl rest pname p name))
                 (cond ((= p +nil+) (rd-fail +rd-err-no-package+ pname))
                       ((or (= dbl 1) (= p (hps p-cl)) (= p (hps p-kw))) (setq r (pkg-intern p name)))
                       (t (let ((s (pkg-find-symbol p name)))
                            (declare (type u32 s))
                            (if (or (= s +absent+)
                                    (and (/= (hps status) 2) (= (logand (sym-flags s) +sf-external+) 0)))
                                (progn (rd-fail +rd-err-not-external+ name)
                                       (setf (rds fail-arg2) (pkg-name p)))
                                (setq r s)))))))
              ((and (> n 0) (= (rds tok 0) 58))
               (setq r (pkg-intern (hps p-kw) (rd-tok-name 1 n))))
              (t (setq r (pkg-intern (cur-pkg) (rd-tok-name 0 n)))))))
    r))

;;; ---- features -----------------------------------------------------------------------------------

(defmacro rd-name-is (name lit)
  "name NAME is LIT, a string at build time"
  `(= ,name (nm-literal ,lit)))

(defun rd-feature-true (e)
  "the feature expression E holds (btil's feature_true): a symbol whose keyword is in *FEATURES*, or
   (NOT x), (AND x...), (OR x...)"
  (declare (type u32 e))
  (let ((r 0))
    (declare (type u32 r))
    (cond ((h-symbolp e)
           (let ((kw (if (= (sym-home e) (hps p-kw)) e (pkg-intern (hps p-kw) (sym-name e))))
                 (f (sym-value (hps s-features))))
             (declare (type u32 kw f))
             (loop while (and (h-consp f) (= r 0))
                   do (when (= (hp-car f) kw) (setq r 1))
                      (setq f (hp-cdr f)))))
          ((h-consp e)
           (let ((op (hp-car e)) (args (hp-cdr e)) (name 0))
             (declare (type u32 op args name))
             (when (h-symbolp op) (setq name (sym-name op)))
             (cond ((rd-name-is name "NOT")
                    (setq r (if (= (rd-feature-true (hp-car args)) 1) 0 1)))
                   ((rd-name-is name "AND")
                    (setq r 1)
                    (loop while (and (h-consp args) (= r 1))
                          do (setq r (rd-feature-true (hp-car args)) args (hp-cdr args))))
                   ((rd-name-is name "OR")
                    (loop while (and (h-consp args) (= r 0))
                          do (setq r (rd-feature-true (hp-car args)) args (hp-cdr args))))
                   (t (rd-fail +rd-err-feature+ 0)))))
          (t (rd-fail +rd-err-feature+ 0)))
    r))

;;; ---- lists and objects --------------------------------------------------------------------------

(defun rd-req (after)
  "the next object, required: #+ and #- that skip theirs are passed over"
  (declare (type u32 after))
  (let ((k (read1)) (r +nil+))
    (declare (type u32 k r))
    (loop while (and (= k 2) (= (rds failed) 0))
          do (rd-skip-ws)
             (if (= (rd-peek) 41)
                 (rd-fail +rd-err-missing+ after)
                 (setq k (read1))))
    (cond ((/= (rds failed) 0))
          ((= k 0) (rd-fail +rd-err-missing+ after))
          (t (setq r (rds out))))
    r))

(defun rd-list2 (sym x line)
  "(SYM X), its first cons on LINE"
  (declare (type u32 sym x line))
  (rd-cons sym (rd-cons x +nil+ line) line))

(defun rd-read-list (close)
  "the rest of a list up to the byte CLOSE: its first cons, or NIL"
  (declare (type u32 close))
  (let ((head +nil+) (tail +nil+) (more 1))
    (declare (type u32 head tail more))
    (loop while (and (= more 1) (= (rds failed) 0))
          do (rd-skip-ws)
             (let ((c (rd-peek)))
               (declare (type s32 c))
               (cond ((= (rds failed) 0)
                      (cond ((= c -1) (rd-fail +rd-err-list+ 0))
                            ((= c close) (rd-getc) (setq more 0))
                            ((and (= c 46) (< (+ (rds pos) 1) (rds ntext)) (rd-term-p (rd-peek2)))
                             (rd-getc)
                             (cond ((= tail +nil+) (rd-fail +rd-err-dot-start+ 0))
                                   (t (let ((x (rd-req +rd-after-dot+)))
                                        (declare (type u32 x))
                                        (hp-set-cdr tail x))
                                      (rd-skip-ws)
                                      (unless (= (rd-getc) (the s32 close)) (rd-fail +rd-err-dot-more+ 0))
                                      (setq more 0))))
                            ((= (read1) 1)
                             (let ((cell (rd-cons (rds out) +nil+ (rds line))))
                               (declare (type u32 cell))
                               (cond ((rd-heap-full-p) (setq more 0))
                                     (t (if (= tail +nil+) (setq head cell) (hp-set-cdr tail cell))
                                        (setq tail cell))))))))))
    head))

(defun rd-label-find (n)
  "the place of label N in the labels of this form, -1 when it has none"
  (declare (type u32 n))
  (let ((r -1))
    (declare (type s32 r))
    (dotimes (i (rds nlabel))
      (when (= (rds label-n i) n) (setq r i)))
    r))

(defmacro rd-tok-is (lit)
  "the token is LIT, a string at build time"
  `(and (= (rds ntok) ,(length lit))
        ,@(loop for c across lit for i from 0 collect `(= (rds tok ,i) ,(char-code c)))))

(defun rd-char-name ()
  "the code of the character name in TOK (upper case), -1 for none"
  (cond ((rd-tok-is "SPACE") 32) ((rd-tok-is "NEWLINE") 10) ((rd-tok-is "TAB") 9)
        ((rd-tok-is "RETURN") 13) ((rd-tok-is "LINEFEED") 10) ((rd-tok-is "PAGE") 12)
        ((rd-tok-is "BACKSPACE") 8) ((rd-tok-is "RUBOUT") 127) ((rd-tok-is "NUL") 0)
        ((rd-tok-is "NULL") 0) ((rd-tok-is "ESCAPE") 27) ((rd-tok-is "BELL") 7)
        (t -1)))

(defun rd-dispatch (line)
  "the object after #: 1 with it in OUT, 0 when #+ or #- skipped it (btil's read_dispatch)"
  (declare (type u32 line))
  (let ((c (rd-getc)) (arg -1) (r 1))
    (declare (type s32 c arg) (type u32 r))
    (loop while (and (>= c 48) (<= c 57))
          do (setq arg (+ (if (< arg 0) 0 (* arg 10)) (- c 48)) c (rd-getc)))
    (let ((u (rd-upper c)))
      (declare (type s32 u))
      (cond
        ((= u 39)                                               ; #'
         (setf (rds out) (rd-list2 (hps s-function) (rd-req +rd-after-function+) line)))
        ((= u 92)                                               ; #\
         (let ((first (rd-getc)))
           (declare (type s32 first))
           (setf (rds ntok) 0)
           (cond ((= first -1) (rd-fail +rd-err-char-end+ 0))
                 ((rd-term-p (rd-peek)) (setf (rds out) (hp-char first)))
                 (t (rd-tok-add (rd-upper first))
                    (loop while (and (not (rd-term-p (rd-peek))) (< (rds ntok) 63))
                          do (rd-tok-add (rd-upper (rd-getc))))
                    (let ((code (rd-char-name)))
                      (declare (type s32 code))
                      (if (< code 0)
                          (rd-fail +rd-err-char-name+ 0)
                          (setf (rds out) (hp-char code))))))))
        ((or (= u 88) (= u 66) (= u 79) (= u 82))               ; #x #b #o #nR
         (let ((radix (cond ((= u 88) 16) ((= u 66) 2) ((= u 79) 8) (t arg))))
           (declare (type s32 radix))
           (cond ((or (< radix 2) (> radix 36)) (rd-fail +rd-err-radix+ 0))
                 (t (rd-read-token)
                    (let ((k (rd-parse-int 0 (rds ntok) radix)))
                      (declare (type s64 k))
                      (cond ((= k -2) (rd-fail +rd-err-bits+ 0))
                            ((or (< k 0) (= (rds tok-esc) 1)) (rd-fail +rd-err-digits+ 0))
                            (t (setf (rds out) k))))))))
        ((= u 40)                                               ; #(
         (let ((l (rd-read-list 41)))
           (declare (type u32 l))
           (setf (rds out) (hp-vector-of-list l))))
        ((= u 58)                                               ; #:
         (rd-read-token)
         (let ((s (hp-new-symbol (rd-tok-name 0 (rds ntok)))))
           (declare (type u32 s))
           (sym-set-flag s +sf-uninterned+)
           (setf (rds out) s)))
        ((or (= u 43) (= u 45))                                 ; #+ #-
         (let* ((want (if (= u 43) 1 0)) (save (rds suppress))
                (fe (rd-req +rd-after-feature-expr+))
                (take (if (= (rds suppress) 1) 0 (if (= (rd-feature-true fe) want) 1 0))))
           (declare (type u32 want save fe take))
           (when (= take 0) (setf (rds suppress) 1))
           (let ((x (rd-req +rd-after-feature+)))
             (declare (type u32 x))
             (setf (rds suppress) save)
             (if (= take 1) (setf (rds out) x) (setq r 0)))))
        ((= u 61)                                               ; #n=
         (cond ((< arg 0) (rd-fail +rd-err-label-none+ 0))
               ((= (rds suppress) 1) (setf (rds out) (rd-req +rd-after-label+)))
               ((>= (rd-label-find arg) 0) (rd-fail +rd-err-label-twice+ 0))
               ((>= (rds nlabel) +rd-labels+) (rd-fail +rd-full+ +rd-cap-labels+))
               (t (let ((i (rds nlabel)))
                    (declare (type u32 i))
                    (setf (rds label-n i) arg (rds label-done i) 0 (rds nlabel) (+ i 1))
                    (let ((x (rd-req +rd-after-label+)))
                      (declare (type u32 x))
                      (setf (rds label-obj i) x (rds label-done i) 1 (rds out) x))))))
        ((= u 35)                                               ; #n#
         (cond ((< arg 0) (rd-fail +rd-err-ref-none+ 0))
               ((= (rds suppress) 1) (setf (rds out) +nil+))
               (t (let ((i (rd-label-find arg)))
                    (declare (type s32 i))
                    (cond ((< i 0) (rd-fail +rd-err-ref-unknown+ 0))
                          ((= (rds label-done i) 0) (rd-fail +rd-err-ref-circular+ 0))
                          (t (setf (rds out) (rds label-obj i))))))))
        ((= u 46)                                               ; #.
         (rd-req +rd-after-eval+)
         (when (= (rds failed) 0)
           (cond ((= (rds suppress) 1) (setf (rds out) +nil+))
                 ((= (rds eval-ok) 0) (rd-fail +rd-err-eval+ 0))
                 (t (let ((re (pkg-find-symbol (hps p-cl) (nm-literal "*READ-EVAL*"))))
                      (declare (type u32 re))
                      (if (and (/= re +absent+)
                               (/= (logand (sym-flags re) +sf-bound+) 0)
                               (= (sym-value re) +nil+))
                          (rd-fail +rd-err-eval+ 0)
                          (setf (rds out) (ev-read-eval (rds out)))))))))
        (t (rd-fail +rd-err-dispatch+ 0))))
    r))

(defun rd-string ()
  "the rest of a string after its \": a new string, \\ escaping the next byte"
  (let ((at (hps nchars)) (more 1))
    (declare (type u32 at more))
    (loop while (and (= more 1) (= (rds failed) 0))
          do (let ((c (rd-getc)))
               (declare (type s32 c))
               (cond ((= c -1) (rd-fail +rd-err-string+ 0))
                     ((= c 34) (setq more 0))
                     (t (when (= c 92) (setq c (rd-getc)))
                        (hp-char-byte c)))))
    (hp-string at (- (hps nchars) at))))

(defun read1 ()
  "the next object, in OUT: 0 at the end of the text, 1 when read, 2 when #+ or #- skipped it"
  (rd-skip-ws)
  (let ((c (rd-peek)) (line (rds line)) (r 1))
    (declare (type s32 c) (type u32 line r))
    (cond ((/= (rds failed) 0) (setq r 0))
          ((= c -1) (setq r 0))
          ((= c 40) (rd-getc) (setf (rds out) (hp-set-line (rd-read-list 41) line)))
          ((= c 41) (rd-getc) (rd-fail +rd-err-close+ 0) (setq r 0))
          ((= c 39) (rd-getc) (setf (rds out) (rd-list2 (hps s-quote) (rd-req +rd-after-quote+) line)))
          ((= c 96) (rd-getc) (setf (rds out) (rd-list2 (hps s-quasi) (rd-req +rd-after-quasi+) line)))
          ((= c 44) (rd-getc)
           (if (or (= (rd-peek) 64) (= (rd-peek) 46))
               (progn (rd-getc)
                      (setf (rds out) (rd-list2 (hps s-splice) (rd-req +rd-after-splice+) line)))
               (setf (rds out) (rd-list2 (hps s-unquote) (rd-req +rd-after-unquote+) line))))
          ((= c 34) (rd-getc) (setf (rds out) (rd-string)))
          ((= c 35) (rd-getc) (setq r (if (= (rd-dispatch line) 1) 1 2)))
          (t (rd-read-token) (setf (rds out) (rd-token-object line))))
    (if (rd-heap-full-p) 0 r)))

;;; ---- the entries --------------------------------------------------------------------------------

(defmacro ctil-entry (name c-name lambda-list &body body)
  "an entry of ctil in Lisp: ctil lowers it into itself as ctc_C-NAME (core's DEFINE-ENGINE-ENTRY)"
  `(define-engine-entry ctilcore ,name ,c-name ,lambda-list ,@body))

(ctil-entry rd-reset "rd_reset" ()
  "an empty heap and no text"
  (setf (rds failed) 0 (rds fail-arg) 0 (rds fail-arg2) 0 (rds fail-line) 0 (rds ntext) 0 (rds pos) 0
        (rds line) 1 (rds suppress) 0 (rds eval-ok) 0 (rds ntop) 0 (rds nlabel) 0 (rds out) 0 (rds ntok) 0)
  (hp-reset))

(ctil-entry rd-text-byte "rd_text_byte" (byte)
  "BYTE at the end of the text to read; 1 when the text is full"
  (declare (type u32 byte))
  (let ((n (rds ntext)))
    (declare (type u32 n))
    (cond ((>= n +rd-text+) (rd-fail +rd-full+ +rd-cap-text+) 1)
          (t (setf (rds text n) (logand byte 255) (rds ntext) (+ n 1)) 0))))

(ctil-entry rd-read-all "rd_read_all" ()
  "every top-level form of the text, from its start (btil's read_file): their count, and RD-FAILED
   tells if the read stopped"
  (setf (rds pos) 0 (rds line) 1 (rds ntop) 0)
  (let ((more 1))
    (declare (type u32 more))
    (loop while (= more 1)
          do (rd-skip-ws)
             (setf (rds nlabel) 0)                    ; a label's scope: one form read from the top
             (cond ((or (/= (rds failed) 0) (>= (rds pos) (rds ntext))) (setq more 0))
                   (t (let ((k (read1)))
                        (declare (type u32 k))
                        (cond ((= k 1)
                               (cond ((>= (rds ntop) +rd-tops+) (rd-fail +rd-full+ +rd-cap-tops+) (setq more 0))
                                     (t (setf (rds top (rds ntop)) (rds out) (rds top-end (rds ntop)) (rds pos)
                                              (rds ntop) (+ (rds ntop) 1)))))
                              ((= k 0) (setq more 0))))))))
  (rds ntop))

(ctil-entry rd-failed "rd_failed" () "0, or why the read stopped (+rd-err-...+, +rd-full+)" (rds failed))
(ctil-entry rd-fail-arg "rd_fail_arg" () "the detail of RD-FAILED" (rds fail-arg))
(ctil-entry rd-fail-arg2 "rd_fail_arg2" () "the second detail of RD-FAILED" (rds fail-arg2))
(ctil-entry rd-fail-line "rd_fail_line" () "the line the read stopped on" (rds fail-line))
(ctil-entry rd-heap-full "rd_heap_full" () "the heap's capacity that is full (+hp-cap-...+), or 0" (hps full))
(ctil-entry rd-ntop "rd_ntop" () "the top-level forms read" (rds ntop))
(ctil-entry rd-top "rd_top" (i) "top-level form I" (declare (type u32 i)) (if (< i +rd-tops+) (rds top i) 0))
(ctil-entry rd-top-end "rd_top_end" (i)
  "the place in the text after top-level form I"
  (declare (type u32 i))
  (if (< i +rd-tops+) (rds top-end i) 0))
(ctil-entry rd-line "rd_line" (h) "the line cons H was read on, 0 for another object"
  (declare (type u32 h)) (hp-line h))
(ctil-entry nm-length "nm_length" (n) "the bytes of name N" (declare (type u32 n))
  (if (< n (hps nname)) (nm-len n) 0))
(ctil-entry nm-byte-at "nm_byte_at" (n i) "byte I of name N" (declare (type u32 n i))
  (if (and (< n (hps nname)) (< i (nm-len n))) (nm-at n i) 0))

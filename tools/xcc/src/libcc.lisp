;;;; libcc.lisp - xcc's C library from its DEFCFUN declarations (src/lib/libc/cform.lisp), as one more unit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; When xcc is built, each declaration becomes its C text in a constant table, with the names of the other
;;;; declarations it uses. In a run, the declarations that the program uses and does not define, and those they
;;;; use, make one unit in memory that the preprocessor and the parser take as any other; nothing is read from a
;;;; file. The unit goes before LC-ADD-UNIT's, which sees what it uses of <string.h>.

(in-package :xcc)

;;; ---- the text, made when xcc is built --------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun cio-name (x)
    (if (stringp x) x (substitute #\_ #\- (string-downcase (symbol-name x)))))

  (defun cio-is (x word)
    "is the symbol X the word WORD (of any package)"
    (and (symbolp x) (string= (symbol-name x) word)))

  (defun cio-base (type)
    (cond ((stringp type) type)
          ((cio-is type "VOID") "void") ((cio-is type "CHAR") "char") ((cio-is type "SCHAR") "signed char")
          ((cio-is type "UCHAR") "unsigned char") ((cio-is type "SHORT") "short")
          ((cio-is type "USHORT") "unsigned short") ((cio-is type "INT") "int") ((cio-is type "UINT") "unsigned")
          ((cio-is type "LONG") "long") ((cio-is type "ULONG") "unsigned long") ((cio-is type "LLONG") "long long")
          ((cio-is type "ULLONG") "unsigned long long") ((cio-is type "FLOAT") "float")
          ((cio-is type "DOUBLE") "double") ((cio-is type "BOOL") "_Bool")
          ((and (consp type) (cio-is (car type) "STRUCT")) (format nil "struct ~A" (cio-name (second type))))
          (t (error "libc: no type ~S" type))))

  (defun cio-decl (type name &optional constant)
    "the C declaration of NAME (a string, maybe empty) with TYPE, const when CONSTANT"
    (cond (constant
           (if (and (consp type) (cio-is (car type) "*"))
               (cio-decl (second type) (format nil "*const ~A" name))
               (format nil "const ~A" (cio-decl type name))))
          ((and (consp type) (cio-is (car type) "*")) (cio-decl (second type) (format nil "*~A" name)))
          ((and (consp type) (cio-is (car type) "ARRAY"))
           (let ((n (if (and (plusp (length name)) (char= (char name 0) #\*)) (format nil "(~A)" name) name)))
             (cio-decl (second type) (format nil "~A[~A]" n (if (third type) (cio-expr (third type)) "")))))
          ((and (consp type) (cio-is (car type) "CONST"))
           ;; (const (* x)) is C's pointer to const x, not a const pointer
           (let ((u (second type)))
             (if (and (consp u) (cio-is (car u) "*"))
                 (cio-decl (second u) (format nil "*~A" name) t)
                 (format nil "const ~A" (cio-decl u name)))))
          ((and (consp type) (cio-is (car type) "VOLATILE")) (format nil "volatile ~A" (cio-decl (second type) name)))
          ((and (consp type) (cio-is (car type) "FNPTR"))
           (cio-decl (second type) (format nil "(*~A)(~{~A~^, ~})" name
                                           (or (mapcar (lambda (a) (cio-decl a "")) (cddr type)) '("void")))))
          ((and (consp type) (cio-is (car type) "STATIC")) (format nil "static ~A" (cio-decl (second type) name)))
          ((equal name "") (cio-base type))
          (t (format nil "~A ~A" (cio-base type) name))))

  (defun cio-char (code &optional quote)
    (cond ((= code 10) "\\n") ((= code 9) "\\t") ((= code 13) "\\r") ((= code 0) "\\0") ((= code 92) "\\\\")
          ((and (= code (char-code quote))) (format nil "\\~C" quote))
          ((<= 32 code 126) (string (code-char code)))
          (t (format nil "\\~3,'0o" code))))

  (defun cio-str (s)
    (with-output-to-string (o)
      (write-char #\" o)
      (loop for c across s do (write-string (cio-char (char-code c) #\") o))
      (write-char #\" o)))

  (defparameter *cio-binops*
    '(("+" . "+") ("-" . "-") ("*" . "*") ("/" . "/") ("MOD" . "%") ("<" . "<") ("<=" . "<=") (">" . ">")
      (">=" . ">=") ("=" . "==") ("/=" . "!=") ("AND" . "&&") ("OR" . "||") ("LOGAND" . "&") ("LOGIOR" . "|")
      ("LOGXOR" . "^") ("<<" . "<<") (">>" . ">>")))

  (defun cio-expr (x)
    (cond ((integerp x) (if (minusp x) (format nil "(~D)" x) (format nil "~D" x)))
          ((floatp x) (let ((*read-default-float-format* 'double-float)) (format nil "~F" x)))
          ((characterp x) (format nil "'~A'" (cio-char (char-code x) #\')))
          ((or (symbolp x) (stringp x)) (cio-name x))
          (t
           (let* ((h (car x)) (a (cdr x)) (op (and (symbolp h) (assoc (symbol-name h) *cio-binops* :test #'string=))))
             (cond
               (op (if (cdr a)
                       (format nil (concatenate 'string "(~{~A~^ " (cdr op) " ~})") (mapcar #'cio-expr a))
                       (format nil "(~A~A)" (cdr op) (cio-expr (first a)))))
               ((cio-is h "STR") (cio-str (first a)))
               ((cio-is h "NOT") (format nil "(!~A)" (cio-expr (first a))))
               ((cio-is h "LOGNOT") (format nil "(~~~A)" (cio-expr (first a))))
               ((cio-is h "?") (format nil "(~A ? ~A : ~A)" (cio-expr (first a)) (cio-expr (second a))
                                       (cio-expr (third a))))
               ((cio-is h "DEREF") (format nil "(*~A)" (cio-expr (first a))))
               ((cio-is h "ADDR") (format nil "(&~A)" (cio-expr (first a))))
               ((cio-is h "AREF") (format nil "~A[~A]" (cio-expr (first a)) (cio-expr (second a))))
               ((cio-is h "->") (format nil "~A->~A" (cio-expr (first a)) (cio-name (second a))))
               ((cio-is h "DOT") (format nil "~A.~A" (cio-expr (first a)) (cio-name (second a))))
               ((cio-is h "CAST") (format nil "((~A)~A)" (cio-decl (first a) "") (cio-expr (second a))))
               ((cio-is h "SIZEOF")
                (let ((v (first a)))
                  (format nil "sizeof(~A)" (if (or (and (symbolp v) (member (symbol-name v)
                                                                           '("CHAR" "INT" "LONG" "DOUBLE" "SHORT"
                                                                             "LLONG" "UCHAR" "UINT" "ULONG")
                                                                           :test #'string=))
                                                   (and (consp v) (member (symbol-name (car v))
                                                                          '("*" "STRUCT" "CONST" "ARRAY")
                                                                          :test #'string=)))
                                               (cio-decl v "")
                                               (cio-expr v)))))
               ((cio-is h "VA-START") (format nil "va_start(~A, ~A)" (cio-expr (first a)) (cio-expr (second a))))
               ((cio-is h "VA-ARG") (format nil "va_arg(~A, ~A)" (cio-expr (first a)) (cio-decl (second a) "")))
               ((cio-is h "VA-COPY") (format nil "va_copy(~A, ~A)" (cio-expr (first a)) (cio-expr (second a))))
               ((cio-is h "VA-END") (format nil "va_end(~A)" (cio-expr (first a))))
               ((cio-is h "PRE++") (format nil "(++~A)" (cio-expr (first a))))
               ((cio-is h "PRE--") (format nil "(--~A)" (cio-expr (first a))))
               ((cio-is h "POST++") (format nil "(~A++)" (cio-expr (first a))))
               ((cio-is h "POST--") (format nil "(~A--)" (cio-expr (first a))))
               ((cio-is h "INCF") (format nil "(~A += ~A)" (cio-expr (first a)) (cio-expr (second a))))
               ((cio-is h "DECF") (format nil "(~A -= ~A)" (cio-expr (first a)) (cio-expr (second a))))
               ((cio-is h "SETF") (format nil "(~A = ~A)" (cio-expr (first a)) (cio-expr (second a))))
               ((cio-is h "CALL") (format nil "~A(~{~A~^, ~})" (cio-expr (first a)) (mapcar #'cio-expr (cdr a))))
               (t (format nil "~A(~{~A~^, ~})" (cio-name h) (mapcar #'cio-expr a))))))))

  (defun cio-body (forms)
    (format nil "{~%~{~A~}}~%" (mapcar #'cio-stmt forms)))

  (defun cio-binding (b)
    (destructuring-bind (name type &optional (init nil initp)) b
      (cond ((not initp) (format nil "~A" (cio-decl type (cio-name name))))
            ((and (consp init) (cio-is (car init) "LIST"))
             (format nil "~A = {~{~A~^, ~}}" (cio-decl type (cio-name name)) (mapcar #'cio-expr (cdr init))))
            (t (format nil "~A = ~A" (cio-decl type (cio-name name)) (cio-expr init))))))

  (defun cio-stmt (f)
    (if (atom f)
        (format nil "~A;~%" (cio-expr f))
        (let ((h (car f)) (a (cdr f)))
          (cond
            ((or (cio-is h "LET") (cio-is h "LET*"))
             (format nil "{~%~{~A;~%~}~{~A~}}~%" (mapcar #'cio-binding (first a)) (mapcar #'cio-stmt (rest a))))
            ((cio-is h "SETF") (format nil "~A = ~A;~%" (cio-expr (first a)) (cio-expr (second a))))
            ((cio-is h "INCF") (format nil "~A += ~A;~%" (cio-expr (first a)) (cio-expr (if (cdr a) (second a) 1))))
            ((cio-is h "DECF") (format nil "~A -= ~A;~%" (cio-expr (first a)) (cio-expr (if (cdr a) (second a) 1))))
            ((cio-is h "IF") (format nil "if (~A) ~A~@[else ~A~]" (cio-expr (first a)) (cio-body (list (second a)))
                                     (and (cddr a) (cio-body (list (third a))))))
            ((cio-is h "WHEN") (format nil "if (~A) ~A" (cio-expr (first a)) (cio-body (rest a))))
            ((cio-is h "UNLESS") (format nil "if (!~A) ~A" (cio-expr (first a)) (cio-body (rest a))))
            ((cio-is h "COND")
             (format nil "~{~A~^else ~}"
                     (mapcar (lambda (c) (if (eq (car c) t)
                                             (cio-body (cdr c))
                                             (format nil "if (~A) ~A" (cio-expr (car c)) (cio-body (cdr c)))))
                             a)))
            ((cio-is h "WHILE") (format nil "while (~A) ~A" (cio-expr (first a)) (cio-body (rest a))))
            ((cio-is h "DO-WHILE") (format nil "do ~Awhile (~A);~%" (cio-body (rest a)) (cio-expr (first a))))
            ((cio-is h "FOR")
             (destructuring-bind (init c step) (first a)
               (format nil "for (~A; ~A; ~A) ~A"
                       (cond ((null init) "") ((cio-is (car init) "SETF") (cio-expr init)) (t (cio-binding init)))
                       (if c (cio-expr c) "") (if step (cio-expr step) "") (cio-body (rest a)))))
            ((cio-is h "SWITCH")
             (format nil "switch (~A) {~%~{~A~}}~%" (cio-expr (first a))
                     (mapcar (lambda (c)
                               (format nil "~{~A~}{~%~{~A~}}~%break;~%"
                                       (if (eq (car c) t)
                                           '("default: ")
                                           (mapcar (lambda (k) (format nil "case ~A: " (cio-expr k)))
                                                   (if (listp (car c)) (car c) (list (car c)))))
                                       (mapcar #'cio-stmt (cdr c))))
                             (rest a))))
            ((cio-is h "BREAK") (format nil "break;~%"))
            ((cio-is h "CONTINUE") (format nil "continue;~%"))
            ((cio-is h "RETURN") (if a (format nil "return ~A;~%" (cio-expr (first a))) (format nil "return;~%")))
            ((cio-is h "PROGN") (cio-body a))
            (t (format nil "~A;~%" (cio-expr f)))))))

  (defun cio-words (tree names acc)
    "the indices in NAMES of the declarations that TREE names, into ACC"
    (cond ((consp tree)
           (unless (cio-is (car tree) "STR")
             (loop for x = tree then (cdr x) while (consp x)
                   do (setq acc (cio-words (car x) names acc)))))
          ((and tree (or (symbolp tree) (stringp tree)))
           (let ((i (position (cio-name tree) names :test #'equal)))
             (when i (pushnew i acc)))))
    acc)

  (defun cio-params (args)
    (if args
        (format nil "~{~A~^, ~}" (mapcar (lambda (a) (if (cio-is a "VARIADIC") "..."
                                                         (cio-decl (second a) (cio-name (first a)))))
                                         (mapcar (lambda (a) (if (eq a :variadic) 'variadic a)) args)))
        "void"))

  (defun cio-item (item names)
    "(kind name prototype text refs) of a declaration; kind 0 decl, 1 object, 2 function"
    (ecase (first item)
      (:decl
       (destructuring-bind (name &rest spec) (rest item)
         (let ((n (cio-name name)))
           (list 0 n ""
                 (cond ((eq (first spec) :enum)
                        (format nil "enum {~{~A~^, ~}};~%" (mapcar (lambda (e) (format nil "~A = ~A" (cio-name (first e))
                                                                                      (cio-expr (second e))))
                                                                   (rest spec))))
                       ((cio-is (first spec) "TYPEDEF")
                        (format nil "typedef ~A;~%" (cio-decl (second spec) n)))
                       (t (format nil "struct ~A {~%~{~A;~%~}};~%" n (mapcar #'cio-binding spec))))
                 '()))))
      (:var
       (destructuring-bind (name type init extern) (rest item)
         (let* ((n (cio-name name))
                (decl (cio-decl type n)))
           (list 1 n (format nil "~A ~A;~%" (if extern "extern" "static") decl)
                 (format nil "~:[static ~;~]~A~@[ = ~A~];~%" extern decl
                         (and init (if (and (consp init) (cio-is (car init) "LIST"))
                                       (format nil "{~{~A~^, ~}}" (mapcar #'cio-expr (cdr init)))
                                       (cio-expr init))))
                 (cio-words (list type init) names '())))))
      (:fun
       (destructuring-bind (name args result clause static body) (rest item)
         (declare (ignore clause))
         (let* ((n (cio-name name))
                (head (format nil "~:[~;static ~]~A" static
                              (cio-decl result (format nil "~A(~A)" n (cio-params args))))))
           (list 2 n (format nil "~A;~%" head)
                 (format nil "~A~%~A" head (cio-body body))
                 (cio-words (list body result args) names '())))))))

  (defparameter *cio-head*
    "#include <stddef.h>
#include <stdint.h>
#include <stdarg.h>
#include <limits.h>
#include <float.h>
#include <ctype.h>
#include <errno.h>
#include <string.h>
#include <stdlib.h>
#include <stdio.h>
#include <wchar.h>
#include <wctype.h>
#include <uchar.h>
#include <xcc/sys.h>
")

  (defun cio-encode ()
    "-> the items' words and the text"
    (let* ((names (mapcar (lambda (i) (cio-name (second i))) libc::*cio-items*))
           (items (mapcar (lambda (i) (cio-item i names)) libc::*cio-items*))
           (text (make-string-output-stream))
           (n 0) (words '()) (refs '()) (nrefs 0))
      (flet ((put (s) (let ((at n)) (write-string s text) (incf n (length s)) (list at (length s)))))
        (let ((head (put *cio-head*)))
          (loop for it in items for i from 0
                do (destructuring-bind (kind name proto body deps) it
                     (let ((nm (put name)) (pr (put proto)) (tx (put body))
                           (rs (remove i deps)))
                       (push (append (list kind) nm pr tx (list nrefs (length rs))) words)
                       (dolist (r rs) (push r refs) (incf nrefs)))))
          (values (apply #'append (nreverse words)) (nreverse refs) head
                  (get-output-stream-string text) (length items)))))))

(defmacro cio-define-tables ()
  (multiple-value-bind (words refs head text nitems) (cio-encode)
    (flet ((table (name type list)
             `(progn
                (declaim (type (simple-array ,type (,(max 1 (length list)))) ,name))
                (defparameter ,name (make-array ,(max 1 (length list)) :element-type ',type
                                                                       :initial-contents ',(or list '(0)))))))
      `(progn
         (defconstant +cio-n+ ,nitems)
         (defconstant +cio-head-len+ ,(second head))
         ;; each item: kind, name, prototype and text (offset and length each), first reference, their count
         ,(table '*cio-items-tab* '(unsigned-byte 32) words)
         ,(table '*cio-refs-tab* '(unsigned-byte 32) refs)
         ,(table '*cio-text* '(unsigned-byte 8) (map 'list #'char-code text))))))

(cio-define-tables)

;;; ---- in a run --------------------------------------------------------------------------------------------------

(declaim (type (simple-array (unsigned-byte 8) (#.+cio-n+)) *cio-take*))
(defvar *cio-take* (make-array +cio-n+ :element-type '(unsigned-byte 8) :initial-element 0)
  "1: the unit has the item's definition; 2: its prototype only")

(defun cio-field (i f)
  (declare (type (unsigned-byte 32) i f))
  (aref *cio-items-tab* (+ (* 9 i) f)))

(defun cio-intern (off len)
  (declare (type (unsigned-byte 32) off len))
  (let ((s (tx nscr)) (id 0))
    (declare (type (unsigned-byte 32) s id))
    (dotimes (i len) (scr-byte (aref *cio-text* (+ off i))))
    (setq id (sym-intern-scr s len))
    (setf (tx nscr) s)
    id))

(defun cio-mark-of (i)
  "1 the program defines item I, 2 it names it, both 3"
  (declare (type (unsigned-byte 32) i))
  (lk mark (cio-intern (cio-field i 1) (cio-field i 2))))

(defun cio-wanted ()
  "the items the program uses and does not define, with what they use, into *CIO-TAKE* -> how many functions
   and objects"
  (let ((n 0) (more 1))
    (declare (type (unsigned-byte 32) n more))
    (dotimes (i +cio-n+)
      (setf (aref *cio-take* i) 0)
      (cio-intern (cio-field i 1) (cio-field i 2)))
    (dotimes (i (tx nnames)) (setf (lk mark i) 0))
    (dotimes (k (un n)) (unit-names-mark k))
    (rs-mark-externs)
    (cx-mark-externs)
    (dotimes (i +cio-n+)
      (when (and (/= (cio-field i 0) 0) (= (cio-mark-of i) 2))
        (setf (aref *cio-take* i) 1 n (+ n 1))))
    (loop while (= more 1)
          do (setq more 0)
             (dotimes (i +cio-n+)
               (when (= (aref *cio-take* i) 1)
                 (let ((at (cio-field i 7)))
                   (declare (type (unsigned-byte 32) at))
                   (dotimes (k (cio-field i 8))
                     (let ((r (aref *cio-refs-tab* (+ at k))))
                       (declare (type (unsigned-byte 32) r))
                       (when (and (= (aref *cio-take* r) 0) (/= (cio-field r 0) 0))
                         (setf (aref *cio-take* r) (if (= (logand (cio-mark-of r) 1) 1) 2 1) more 1)
                         (when (= (aref *cio-take* r) 1) (setq n (+ n 1))))))))))
    n))

(defun cio-emit (off len)
  "LEN bytes of the library's text at OFF to the pool"
  (declare (type (unsigned-byte 32) off len))
  (let ((at (tx ntext)))
    (declare (type (unsigned-byte 32) at))
    (if (> (+ at len 1) +text-cap+)
        (xcc-full +full-text+)
        (progn (dotimes (i len) (setf (tx text (+ at i)) (aref *cio-text* (+ off i))))
               (setf (tx ntext) (+ at len))))))

(defmacro cio-emit-lit (string)
  `(let ((at (tx ntext)))
     (declare (type (unsigned-byte 32) at))
     (if (> (+ at ,(length string) 1) +text-cap+)
         (xcc-full +full-text+)
         (progn ,@(loop for c across string for i from 0 collect `(setf (tx text (+ at ,i)) ,(char-code c)))
                (setf (tx ntext) (+ at ,(length string)))))))

(defun cio-emit-native ()
  (cio-emit-lit "#define __xspe_cc_native__ 1
"))

(defun cio-write-text ()
  "the unit's C into the pool: the headers, the structures, the prototypes, the objects, the functions"
  ;; <errno.h> names the host's errno there, as in the program's own units
  (when (= (mn native-memory) 1) (cio-emit-native))
  (cio-emit 0 +cio-head-len+)
  (dotimes (i +cio-n+)
    (when (= (cio-field i 0) 0) (cio-emit (cio-field i 5) (cio-field i 6))))
  (dotimes (i +cio-n+)
    (when (/= (aref *cio-take* i) 0) (cio-emit (cio-field i 3) (cio-field i 4))))
  (dotimes (kind 2)
    (dotimes (i +cio-n+)
      (when (and (= (aref *cio-take* i) 1) (= (cio-field i 0) (+ kind 1)))
        (cio-emit (cio-field i 5) (cio-field i 6))))))

(defun lcc-add-unit (need-start)
  "the unit of the DEFCFUN declarations that the program uses, if any -> 0, or 1 when it does not compile (a
   fault of xcc, said on stderr). With NEED-START 1 only for a program that takes the library's start"
  (declare (type (unsigned-byte 32) need-start))
  (when (= (cio-wanted) 0) (return-from lcc-add-unit 0))
  (when (and (= need-start 1) (= (lc-start-defined-p) 0)) (return-from lcc-add-unit 0))
  (let ((start (tx ntext)) (s (tx nscr)) (name 0) (inhibit (cw inhibit)) (ntok 0))
    (declare (type (unsigned-byte 32) start s name inhibit ntok))
    (cio-write-text)
    (when (/= (tx full) 0) (return-from lcc-add-unit 0))
    (let ((len (- (tx ntext) start)))
      (declare (type (unsigned-byte 32) len))
      (setf (tx text (tx ntext)) 0 (tx ntext) (+ (tx ntext) 1))
      (scr-lit "<libc>")
      (setq name (fname-from-scr s 6))
      (setf (tx nscr) s (cw inhibit) 1 (pp object) 0 (pp defs-len) 0 (pp imac-len) 0 (pp incl-len) 0)
      (setq *gnu89* 0 *gnu89-inline* 0 *implicit* 0)
      (setq ntok (cf-preprocess name 6 start len (mn tg))))
    (when (= ntok 0)
      (dotimes (k (pp nperr)) (msg-byte (pp perr k)))
      (say "")
      (return-from lcc-add-unit 1))
    (let ((ok (cf-parse ntok (mn tg))))
      (declare (type (unsigned-byte 32) ok))
      (setf (cw inhibit) inhibit (un path (un cur)) (st-lit "<libc>"))
      (when (= ok 0)
        (dotimes (j (ps nerr)) (msg-byte (ps err j)))
        (say "")
        (return-from lcc-add-unit 1)))
    0))

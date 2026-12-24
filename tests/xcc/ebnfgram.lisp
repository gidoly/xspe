;;;; ebnfgram.lisp - small grammars of the EBNF parser generator (tools/xcc/ebnf), and their lexer
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each grammar runs on token arrays that a driver fills: a calculator with actions on a value stack, a
;;;; predicate at the front of an alternative (C's typedef names), LL(2), an ordered choice with a memo, a
;;;; greedy option (the dangling else). Everything here is in the static subset: ebnf.lisp runs it in the
;;;; evaluator, and ebnflow.lisp lowers it to C.

(defpackage :ebnf-test (:use :cl :core :ebnf))
(in-package :ebnf-test)

;;; ---- the lexer: kinds and values in arrays ------------------------------------------------------

(defconstant +k-eof+ 0)
(defconstant +k-num+ 1)
(defconstant +k-id+ 2)
(defconstant +k-plus+ 3)
(defconstant +k-minus+ 4)
(defconstant +k-star+ 5)
(defconstant +k-lp+ 6)
(defconstant +k-rp+ 7)
(defconstant +k-semi+ 8)
(defconstant +k-eq+ 9)
(defconstant +k-bang+ 10)
(defconstant +k-ques+ 11)
(defconstant +k-if+ 12)
(defconstant +k-else+ 13)

(defconstant +ntok+ 64)
(declaim (type (simple-array (unsigned-byte 32) (64)) *kind* *val*))
(defvar *kind* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *val* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(declaim (type (unsigned-byte 32) *ntok* *pos* *sp* *failed* *fail-pos* *fail-id*))
(defvar *ntok* 0)
(defvar *pos* 0)
(defvar *failed* 0)
(defvar *fail-pos* 0)
(defvar *fail-id* 0)

(defun tk-peek (i)
  (declare (type (unsigned-byte 32) i))
  (if (< (+ *pos* i) *ntok*) (aref *kind* (+ *pos* i)) +k-eof+))
(defun tk-next () (when (< *pos* *ntok*) (setq *pos* (+ *pos* 1))))
(defun tk-last () "the value of the token just consumed" (if (> *pos* 0) (aref *val* (- *pos* 1)) 0))
(defun tk-fail (id)
  "the furthest mismatch wins: its place and its expected set"
  (declare (type (unsigned-byte 32) id))
  (when (or (= *failed* 0) (>= *pos* *fail-pos*))
    (setq *failed* 1 *fail-pos* *pos* *fail-id* id)))

;;; ---- the value stack -------------------------------------------------------------------------------

(declaim (type (simple-array (unsigned-byte 32) (32)) *stack*))
(defvar *stack* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *sp* 0)
(defun push-v (v) (declare (type (unsigned-byte 32) v)) (setf (aref *stack* *sp*) v) (setq *sp* (+ *sp* 1)))
(defun pop-v () (setq *sp* (- *sp* 1)) (aref *stack* *sp*))
(defun act-num () (push-v (tk-last)))
(defun act-add () (let ((b (pop-v)) (a (pop-v))) (push-v (wrap 32 (+ a b)))))
(defun act-sub () (let ((b (pop-v)) (a (pop-v))) (push-v (wrap 32 (- a b)))))
(defun act-mul () (let ((b (pop-v)) (a (pop-v))) (push-v (wrap 32 (* a b)))))
(defun act-neg () (push-v (wrap 32 (- (pop-v)))))

;;; ---- 1. a calculator: actions, repetition, recursion ----------------------------------------------

(defgrammar calc
  (:prefix calc) (:peek tk-peek) (:next tk-next) (:fail tk-fail)
  (:tokens (num +k-num+) (eof +k-eof+))
  (:literals ("+" +k-plus+) ("-" +k-minus+) ("*" +k-star+) ("(" +k-lp+) (")" +k-rp+))
  (:text "
    (* the start rule ends with the end of the input *)
    input   = sum EOF ;
    sum     = product { '+' product <act-add> | '-' product <act-sub> } ;
    product = atom { '*' atom <act-mul> } ;
    atom    = NUM <act-num> | '(' sum ')' | '-' atom <act-neg> ;
  "))

;;; ---- 2. a predicate decides between two alternatives that start alike ---------------------------

(declaim (type (unsigned-byte 32) *type-name* *decls* *assigns*))
(defvar *type-name* 7 "the value of the one identifier that names a type")
(defvar *decls* 0)
(defvar *assigns* 0)
(defun is-type () (if (= (tk-peek 0) +k-id+) (if (= (aref *val* *pos*) *type-name*) 1 0) 0))
(defun act-decl () (setq *decls* (+ *decls* 1)))
(defun act-assign () (setq *assigns* (+ *assigns* 1)))

(defgrammar typed
  (:prefix typed) (:peek tk-peek) (:next tk-next) (:fail tk-fail)
  (:tokens (id +k-id+) (num +k-num+) (eof +k-eof+))
  (:literals (";" +k-semi+) ("=" +k-eq+))
  (:text "
    block = { stmt } EOF ;
    stmt  = ? is-type ? ID ID ';' <act-decl>
          | ID '=' NUM ';' <act-assign> ;
  "))

;;; ---- 3. LL(2) ------------------------------------------------------------------------------------

(defgrammar two
  (:prefix two) (:k 2) (:peek tk-peek) (:next tk-next) (:fail tk-fail)
  (:tokens (id +k-id+) (num +k-num+) (eof +k-eof+))
  (:literals ("=" +k-eq+) ("(" +k-lp+) (")" +k-rp+))
  (:text "
    line = ( ID '=' NUM <act-assign> | ID '(' ')' <act-decl> ) EOF ;
  "))

;;; ---- 4. an ordered choice, with a memo of the rule both alternatives start with -------------------

(declaim (type (unsigned-byte 32) *runs*))
(defvar *runs* 0 "the times the rule words ran its body")
(defun tk-mark () (wrap 32 (+ (* *sp* 256) *pos*)))
(defun tk-reset (m) (declare (type (unsigned-byte 32) m)) (setq *pos* (logand m 255) *sp* (ash m -8)))
(defun count-words () (setq *runs* (+ *runs* 1)) (push-v 0))
(defun one-more () (push-v (wrap 32 (+ (pop-v) 1))))
(defun words-result () (aref *stack* (- *sp* 1)))
(defun words-replay (v) (declare (type (unsigned-byte 32) v)) (setf (aref *stack* (- *sp* 1)) v))

(defgrammar tried
  (:prefix tried) (:peek tk-peek) (:next tk-next) (:fail tk-fail) (:mark tk-mark) (:reset tk-reset)
  (:result words-result) (:replay words-replay) (:memo-size 64)
  (:tokens (id +k-id+) (eof +k-eof+))
  (:literals ("!" +k-bang+) ("?" +k-ques+))
  (:text "
    shout = ( words '!' <act-decl> / words '?' <act-assign> ) EOF ;
    words @memo = <count-words> ID <one-more> { ID <one-more> } ;
  "))

;;; ---- 5. the dangling else, greedy ----------------------------------------------------------------

(defgrammar ifs
  (:prefix ifs) (:peek tk-peek) (:next tk-next) (:fail tk-fail)
  (:tokens (id +k-id+) (eof +k-eof+))
  (:literals ("if" +k-if+) ("else" +k-else+))
  (:text "
    top = st EOF ;
    st  = 'if' st [ 'else' <act-decl> st ]! | ID <act-assign> ;
  "))


;;; ---- 6. precedence levels with a rule's variable; an open sequence and an error exit -------------------

(declaim (type (unsigned-byte 32) *no-atom*))
(defvar *no-atom* 0 "the times the error exit said what was wanted")
(defun is-paren () (if (= (tk-peek 0) +k-lp+) 1 0))
(defun no-atom () (setq *no-atom* (+ *no-atom* 1)))
(defmacro act-op () '(setq op (aref *kind* (- *pos* 1))))
(defmacro act-bin ()
  '(cond ((= op +k-plus+) (act-add)) ((= op +k-minus+) (act-sub)) (t (act-mul))))

(defgrammar ops
  (:prefix ops) (:peek tk-peek) (:next tk-next) (:fail tk-fail)
  (:tokens (num +k-num+) (eof +k-eof+))
  (:literals ("+" +k-plus+) ("-" +k-minus+) ("*" +k-star+) ("(" +k-lp+) (")" +k-rp+))
  (:locals ("sum" (op 0)))
  (:text "
    whole = sum EOF ;
    sum   = atom { @left '+' '-' ; '*' : <act-op> : <act-bin> } ;
    atom  = NUM <act-num> | ~ ? is-paren ? '(' sum ')' | ~ ^no-atom^ ;
  "))

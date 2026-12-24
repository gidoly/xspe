;;;; ebnflow.lisp - the grammars of ebnfgram.lisp lowered to C and run (lower_ebnf)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The parsers that DEFGRAMMAR makes are in the static subset: ctil lowers them, and the program parses
;;;; some of ebnf.lisp's inputs. Each line gives 1 or 0 (the parse matched or not), the value on top of
;;;; the stack, the place of the furthest mismatch and the first kind it expected.

(in-package :ebnf-test)

(defun put (i kind val)
  (declare (type (unsigned-byte 32) i kind val))
  (setf (aref *kind* i) kind (aref *val* i) val)
  (setq *ntok* (+ i 1)))

(defun start ()
  (setq *pos* 0 *sp* 0 *failed* 0 *fail-pos* 0 *fail-id* 0 *decls* 0 *assigns* 0 *runs* 0))

(defun say (label ok)
  (declare (type (unsigned-byte 32) ok))
  (host-write-string label)
  (host-write-dec ok)
  (host-write-string " top ")
  (host-write-dec (if (> *sp* 0) (aref *stack* (- *sp* 1)) 0))
  (host-write-string " fail ")
  (host-write-dec *fail-pos*)
  (host-write-string " decls ")
  (host-write-dec *decls*)
  (host-write-string " assigns ")
  (host-write-dec *assigns*)
  (host-write-string " runs ")
  (host-write-dec *runs*)
  (host-newline))

(define-entry main "main" ()
  ;; 1+2*3
  (start) (put 0 +k-num+ 1) (put 1 +k-plus+ 0) (put 2 +k-num+ 2) (put 3 +k-star+ 0) (put 4 +k-num+ 3)
  (say "calc " (calc-input))
  ;; 1+* : fails at 2, expecting a number, ( or -
  (start) (put 0 +k-num+ 1) (put 1 +k-plus+ 0) (put 2 +k-star+ 0)
  (say "calc-bad " (calc-input))
  (host-write-string "expected ")
  (dotimes (i (calc-expected-count *fail-id*))
    (host-write-dec (calc-expected-at *fail-id* i)) (host-write-string " "))
  (host-newline)
  ;; T x; y = 1;
  (start) (put 0 +k-id+ 7) (put 1 +k-id+ 1) (put 2 +k-semi+ 0) (put 3 +k-id+ 2) (put 4 +k-eq+ 0)
  (put 5 +k-num+ 1) (put 6 +k-semi+ 0)
  (say "typed " (typed-block))
  ;; a ( )
  (start) (put 0 +k-id+ 1) (put 1 +k-lp+ 0) (put 2 +k-rp+ 0)
  (say "two " (two-line))
  ;; a b c ?
  (start) (tried-memo-reset) (put 0 +k-id+ 1) (put 1 +k-id+ 2) (put 2 +k-id+ 3) (put 3 +k-ques+ 0)
  (say "tried " (tried-shout))
  ;; if if a else b
  (start) (put 0 +k-if+ 0) (put 1 +k-if+ 0) (put 2 +k-id+ 1) (put 3 +k-else+ 0) (put 4 +k-id+ 2)
  (say "ifs " (ifs-top))
  ;; 2*3+4*5-6
  (start) (put 0 +k-num+ 2) (put 1 +k-star+ 0) (put 2 +k-num+ 3) (put 3 +k-plus+ 0) (put 4 +k-num+ 4)
  (put 5 +k-star+ 0) (put 6 +k-num+ 5) (put 7 +k-minus+ 0) (put 8 +k-num+ 6)
  (say "ops " (ops-whole))
  ;; 1+* : the error exit
  (start) (put 0 +k-num+ 1) (put 1 +k-plus+ 0) (put 2 +k-star+ 0)
  (say "ops-bad " (ops-whole)))

#-ctil (main)

;;;; ebnf.lisp - the EBNF parser generator (tools/xcc/ebnf): the grammars of ebnfgram.lisp, and what it refuses
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each grammar of ebnfgram.lisp on inputs that it accepts and that it does not (the place and the expected
;;;; kinds of the furthest mismatch). Then each problem that DEFGRAMMAR refuses, by GRAMMAR-PROBLEMS, and the
;;;; report of a small grammar.

(in-package :ebnf-test)

;;; ---- the driver ----------------------------------------------------------------------------------

(defun lex (tokens)
  "TOKENS, a list of kinds or (kind value), into the arrays, and the parser's state reset"
  (setq *ntok* 0 *pos* 0 *sp* 0 *failed* 0 *fail-pos* 0 *fail-id* 0 *decls* 0 *assigns* 0 *runs* 0)
  (dolist (tk tokens)
    (setf (aref *kind* *ntok*) (if (consp tk) (first tk) tk)
          (aref *val* *ntok*) (if (consp tk) (second tk) 0))
    (incf *ntok*)))

(defun expected (fn-count fn-at)
  (loop for i below (funcall fn-count *fail-id*) collect (funcall fn-at *fail-id* i)))

(defun run (what parse tokens fn-count fn-at)
  (lex tokens)
  (let ((r (funcall parse)))
    (if (= r 1)
        (format t "~A: ok~@[ ~D~]~%" what
                (and (> *sp* 0) (let ((v (aref *stack* (- *sp* 1)))) (if (>= v #x80000000) (- v #x100000000) v))))
        (format t "~A: fails at ~D, expected ~A~%" what *fail-pos* (expected fn-count fn-at)))))

(defun n (v) (list +k-num+ v))
(defun id (v) (list +k-id+ v))

(run "1+2*3" 'calc-input (list (n 1) +k-plus+ (n 2) +k-star+ (n 3)) 'calc-expected-count 'calc-expected-at)
(run "(1+2)*-3" 'calc-input (list +k-lp+ (n 1) +k-plus+ (n 2) +k-rp+ +k-star+ +k-minus+ (n 3))
     'calc-expected-count 'calc-expected-at)
(run "10-4-3" 'calc-input (list (n 10) +k-minus+ (n 4) +k-minus+ (n 3)) 'calc-expected-count 'calc-expected-at)
(run "1+*" 'calc-input (list (n 1) +k-plus+ +k-star+) 'calc-expected-count 'calc-expected-at)
(run "(1" 'calc-input (list +k-lp+ (n 1)) 'calc-expected-count 'calc-expected-at)

(run "T x; y = 1;" 'typed-block (list (id 7) (id 1) +k-semi+ (id 2) +k-eq+ (n 1) +k-semi+)
     'typed-expected-count 'typed-expected-at)
(format t "  decls ~D assigns ~D~%" *decls* *assigns*)
(run "y x;" 'typed-block (list (id 2) (id 1) +k-semi+) 'typed-expected-count 'typed-expected-at)

(run "a = 1" 'two-line (list (id 1) +k-eq+ (n 1)) 'two-expected-count 'two-expected-at)
(format t "  decls ~D assigns ~D~%" *decls* *assigns*)
(run "a ( )" 'two-line (list (id 1) +k-lp+ +k-rp+) 'two-expected-count 'two-expected-at)
(format t "  decls ~D assigns ~D~%" *decls* *assigns*)
(run "a 1" 'two-line (list (id 1) (n 1)) 'two-expected-count 'two-expected-at)

(tried-memo-reset)
(run "a b c ?" 'tried-shout (list (id 1) (id 2) (id 3) +k-ques+) 'tried-expected-count 'tried-expected-at)
(format t "  decls ~D assigns ~D, words ran ~D time~:P~%" *decls* *assigns* *runs*)
(tried-memo-reset)
(run "a !" 'tried-shout (list (id 1) +k-bang+) 'tried-expected-count 'tried-expected-at)
(format t "  decls ~D assigns ~D, words ran ~D time~:P~%" *decls* *assigns* *runs*)

(run "if if a else b" 'ifs-top (list +k-if+ +k-if+ (id 1) +k-else+ (id 2)) 'ifs-expected-count 'ifs-expected-at)
(format t "  elses ~D ids ~D~%" *decls* *assigns*)

(run "2*3+4*5-6" 'ops-whole (list (n 2) +k-star+ (n 3) +k-plus+ (n 4) +k-star+ (n 5) +k-minus+ (n 6))
     'ops-expected-count 'ops-expected-at)
(run "10-4-3" 'ops-whole (list (n 10) +k-minus+ (n 4) +k-minus+ (n 3)) 'ops-expected-count 'ops-expected-at)
(run "(1+2)*3" 'ops-whole (list +k-lp+ (n 1) +k-plus+ (n 2) +k-rp+ +k-star+ (n 3))
     'ops-expected-count 'ops-expected-at)
(run "1+*" 'ops-whole (list (n 1) +k-plus+ +k-star+) 'ops-expected-count 'ops-expected-at)
(format t "  no-atom ~D~%" *no-atom*)

;;; ---- what DEFGRAMMAR refuses --------------------------------------------------------------------

(defun problems (what text &rest options)
  (format t "~A:~{~%  ~A~}~%" what
          (apply #'grammar-problems 'bad (list* (list :text text)
                                                '(:tokens (id +k-id+) (num +k-num+) (eof +k-eof+))
                                                '(:literals ("=" +k-eq+) ("(" +k-lp+) ("if" +k-if+) ("else" +k-else+))
                                                options))))

(problems "LL(1) conflict" "s = ID '=' NUM | ID '(' ;")
(problems "the same at k = 2" "s = ID '=' NUM | ID '(' ;" '(:k 2))
(problems "a guard on the later alternative" "s = ID '=' | ? p ? ID '(' ;")
(problems "left recursion" "s = s '=' ID | ID ;")
(problems "indirect left recursion" "s = [ '(' ] t ; t = s ID | NUM ;")
(problems "an empty loop" "s = { [ ID ] } NUM ;")
(problems "an unknown rule and token" "s = t '+' ;")
(problems "the dangling else, not greedy" "st = 'if' st [ 'else' st ] | ID ;")
(problems "a repetition and what follows" "s = { ID } ID ;")
(problems "an open sequence with no predicate before an alternative" "s = ~ ID | NUM ;")
(problems "an open sequence in an ordered choice" "s = ~ ID / NUM ;")
(problems "an open sequence with no predicate as a body" "s = [ ~ ID ] NUM ;")
(problems "an open sequence alone" "s = ~ ID ;")
(problems "an operator in two levels" "s = NUM { @left '=' ; '=' 'if' : : } ;")
(problems "fine" "s = { ID '=' } NUM ;")
(format t "~A" (grammar-report 'calc '(:text "e = t { '=' t } ; t = ID | '(' e ;")
                               '(:tokens (id +k-id+)) '(:literals ("=" +k-eq+) ("(" +k-lp+))))

;;;; read.lisp - the EBNF text of a grammar into rules, at macroexpansion time
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The syntax is ISO/IEC 14977's [ISO14977] (rule = alternatives ; with [ ], { }, ( ) and (* comments *)),
;;;; with these additions, which README.md describes:
;;;;
;;;;   NAME          a token class of the lexer (every letter upper case): IDENT, NUMBER, EOF
;;;;   "x" 'x'       a literal token of the lexer: "(", 'sizeof'
;;;;   a / b         an ordered choice: try a, and b if a fails (| is a choice that LL(k) decides)
;;;;   [ x ]!  { x }!  greedy: on a conflict with what follows, take x (the dangling else)
;;;;   ~ x           an open sequence: it is not chosen by lookahead. It is taken when its front predicate
;;;;                 gives 1, or, as the last alternative of |, when no earlier one is taken
;;;;   ? name ?      a semantic predicate: the call (name) must give 1. At the front of an alternative it
;;;;                 is part of the decision.
;;;;   < name >      an action: the call (name), which consumes nothing
;;;;   ^ name ^      an error exit: the call (name), which says what was wanted; the match fails. It adds
;;;;                 nothing to FIRST, and stands only after ~
;;;;   { @left L : x : y }
;;;;                 left-associative infix operators by precedence: L is the levels, from the loosest, each
;;;;                 the literals or classes of one level, the levels parted by ;. It stands once in a rule,
;;;;                 in the rule's top sequence: rule = a { @left L : x : y } b. After a, each operator of L
;;;;                 is taken, then x, then the rule again for the right operand (with the operators of
;;;;                 tighter levels only), then y. b ends each operand. One function climbs all the levels.
;;;;   rule @memo =  the rule keeps its result for each place (only under an ordered choice)
;;;;
;;;; The commas of ISO's concatenation may be left out. The reader gives a list of rules, each
;;;; (name attributes node), the nodes as compile-time lists:
;;;;
;;;;   (:t "x")  (:t NAME)        a token: literal text, or class name (a string of capitals)
;;;;   (:n "rule")                a rule
;;;;   (:seq node...)             a sequence (no items: the empty sequence)
;;;;   (:alt :det|:try node...)   alternatives: decided by LL(k), or tried in order
;;;;   (:opt node greedy)         [ ]
;;;;   (:rep node greedy)         { }
;;;;   (:open node)              ~ node
;;;;   (:pred "name") (:act "name") (:err "name")
;;;;
;;;; A rule with { @left } has the attribute (:left N...), the operators of each level, and in its node the
;;;; equal repetition of (:seq operators x rule y), which the analyses read as written out.

(in-package :ebnf)

(defun ebnf-error (fmt &rest args)
  (error "ebnf: ~?" fmt args))

;;; ---- tokens of the EBNF text ------------------------------------------------------------------

(defun name-char-p (c)
  (or (alphanumericp c) (char= c #\-) (char= c #\_)))

(defun class-name-p (s)
  "is S a token class: no lower-case letter, and a letter first"
  (and (alpha-char-p (char s 0)) (every (lambda (c) (not (lower-case-p c))) s)))

(defun ebnf-tokens (text)
  "the tokens of TEXT: (kind value line), kind :name :string :punct :pred :act"
  (let ((i 0) (n (length text)) (line 1) (out nil))
    (labels ((peekc (&optional (d 0)) (if (< (+ i d) n) (char text (+ i d)) nil))
             (skip-ws ()
               (loop
                 (let ((c (peekc)))
                   (cond ((null c) (return))
                         ((char= c #\Newline) (incf line) (incf i))
                         ((member c '(#\Space #\Tab #\Return #\Page)) (incf i))
                         ((and (char= c #\() (eql (peekc 1) #\*))
                          (let ((start line))
                            (incf i 2)
                            (loop
                              (cond ((>= i n) (ebnf-error "line ~D: a comment (* has no *)" start))
                                    ((and (char= (char text i) #\*) (eql (peekc 1) #\))) (incf i 2) (return))
                                    (t (when (char= (char text i) #\Newline) (incf line)) (incf i))))))
                         (t (return))))))
             (word ()
               (let ((s i))
                 (loop while (and (peekc) (name-char-p (peekc))) do (incf i))
                 (subseq text s i)))
             (enclosed (close what)
               ;; a name between ? ?, or < >, spaces around it allowed
               (skip-ws)
               (unless (and (peekc) (alpha-char-p (peekc)))
                 (ebnf-error "line ~D: ~A wants a name" line what))
               (let ((w (word)))
                 (skip-ws)
                 (unless (eql (peekc) close)
                   (ebnf-error "line ~D: ~A ~A has no closing ~A" line what w close))
                 (incf i)
                 w)))
      (loop
        (skip-ws)
        (let ((c (peekc)))
          (when (null c) (return))
          (cond ((alpha-char-p c) (push (list :name (word) line) out))
                ((or (char= c #\") (char= c #\'))
                 (let ((s (1+ i)) (l line))
                   (incf i)
                   (loop
                     (cond ((>= i n) (ebnf-error "line ~D: a literal ~A has no closing ~A" l c c))
                           ((char= (char text i) #\Newline) (ebnf-error "line ~D: a literal goes past its line" l))
                           ((char= (char text i) c) (return))
                           (t (incf i))))
                   (when (= s i) (ebnf-error "line ~D: an empty literal" l))
                   (push (list :string (subseq text s i) l) out)
                   (incf i)))
                ((char= c #\?) (incf i) (push (list :pred (enclosed #\? "the predicate ?") line) out))
                ((char= c #\^) (incf i) (push (list :err (enclosed #\^ "the error exit ^") line) out))
                ((char= c #\<) (incf i) (push (list :act (enclosed #\> "the action <") line) out))
                ((find c "=;|/[]{}(),!@~:")
                 (incf i)
                 (push (list :punct c line) out))
                (t (ebnf-error "line ~D: the character ~S is not EBNF" line c)))))
      (nreverse out))))

;;; ---- the rules ----------------------------------------------------------------------------------

(defun left-in-p (node)
  (and (consp node) (or (eq (car node) :left) (some #'left-in-p (cdr node)))))

(defun infix (name body attrs)
  "BODY and ATTRS of the rule NAME, with its { @left } written out as a repetition"
  (unless (left-in-p body) (return-from infix (values body attrs)))
  (let* ((items (if (eq (first body) :seq) (rest body) (list body)))
         (lefts (remove :left items :key #'first :test-not #'eq)))
    (unless (and (= (length lefts) 1) (notany #'left-in-p (remove (first lefts) items)))
      (ebnf-error "the rule ~A: one { @left }, in the rule's top sequence" name))
    (when (member :memo attrs) (ebnf-error "the rule ~A: @memo with { @left }" name))
    (destructuring-bind (levels before after) (rest (first lefts))
      (let ((rep (list :rep (list :seq (list* :alt :det (apply #'append levels)) before (list :n name) after) t)))
        (values (cons :seq (substitute rep (first lefts) items))
                (cons (list* :left (mapcar #'length levels)) attrs))))))

(defun read-ebnf (text)
  "the rules of the EBNF TEXT: a list of (name attributes node line), in the order of the text"
  (let ((toks (ebnf-tokens text)) (rules nil))
    (labels ((peek () (car toks))
             (punctp (c) (let ((tk (peek))) (and tk (eq (first tk) :punct) (char= (second tk) c))))
             (line () (if toks (third (peek)) "end"))
             (expect (c what)
               (unless (punctp c)
                 (ebnf-error "line ~A: ~A wants ~A~@[, not ~S~]" (line) what c (second (peek))))
               (pop toks))
             (alts (closer)
               ;; seq { (| or /) seq }: one kind of bar at one level
               (let ((seqs (list (seq))) (kind nil))
                 (loop while (or (punctp #\|) (punctp #\/))
                       do (let ((k (if (punctp #\|) :det :try)))
                            (when (and kind (not (eq kind k)))
                              (ebnf-error "line ~A: | and / at the same level: put one of them in ( )" (line)))
                            (setq kind k)
                            (pop toks)
                            (push (seq) seqs)))
                 (unless (or (null toks) (punctp closer))
                   (ebnf-error "line ~A: ~S where ~A or an item could be" (line) (second (peek)) closer))
                 (if (cdr seqs) (list* :alt kind (nreverse seqs)) (car seqs))))
             (seq ()
               (let ((items nil) (open nil))
                 (when (punctp #\~) (pop toks) (setq open t))
                 (loop
                   (let ((it (item)))
                     (unless it (return))
                     (push it items)
                     (when (punctp #\,) (pop toks))))
                 (let ((s (if (and items (null (cdr items))) (car items) (cons :seq (nreverse items)))))
                   (if open (list :open s) s))))
             (left ()
               ;; after "{": @left level { ; level } : items : items }
               (pop toks)
               (let ((a (pop toks)))
                 (unless (and a (eq (first a) :name) (string= (second a) "left"))
                   (ebnf-error "line ~A: in { } the attribute is @left" (line))))
               (let ((levels nil) before after)
                 (loop
                   (let ((ops (loop while (and (peek) (or (eq (first (peek)) :string)
                                                          (and (eq (first (peek)) :name)
                                                               (class-name-p (second (peek))))))
                                    collect (list :t (second (pop toks))))))
                     (unless ops (ebnf-error "line ~A: @left: a level wants an operator" (line)))
                     (push ops levels))
                   (unless (punctp #\;) (return))
                   (pop toks))
                 (expect #\: "@left")
                 (setq before (seq))
                 (expect #\: "@left")
                 (setq after (seq))
                 (expect #\} "{ @left ... }")
                 (list :left (nreverse levels) before after)))
             (bang ()
               (when (punctp #\!) (pop toks) t))
             (item ()
               (let ((tk (peek)))
                 (cond ((null tk) nil)
                       ((eq (first tk) :name)
                        (pop toks)
                        (if (class-name-p (second tk)) (list :t (second tk)) (list :n (second tk))))
                       ((eq (first tk) :string) (pop toks) (list :t (second tk)))
                       ((eq (first tk) :pred) (pop toks) (list :pred (second tk)))
                       ((eq (first tk) :act) (pop toks) (list :act (second tk)))
                       ((eq (first tk) :err) (pop toks) (list :err (second tk)))
                       ((punctp #\[) (pop toks)
                        (let ((x (alts #\]))) (expect #\] "[ ... ]") (list :opt x (bang))))
                       ((punctp #\{) (pop toks)
                        (if (punctp #\@)
                            (left)
                            (let ((x (alts #\}))) (expect #\} "{ ... }") (list :rep x (bang)))))
                       ((punctp #\() (pop toks)
                        (let ((x (alts #\)))) (expect #\) "( ... )") x))
                       ((punctp #\!) (ebnf-error "line ~A: ! follows only ] or }" (line)))
                       (t nil)))))
      (loop while toks
            do (let ((tk (pop toks)) (attrs nil))
                 (unless (eq (first tk) :name)
                   (ebnf-error "line ~A: a rule starts with its name, not ~S" (third tk) (second tk)))
                 (when (class-name-p (second tk))
                   (ebnf-error "line ~A: ~A is a token class (all capitals), not a rule name" (third tk) (second tk)))
                 (loop while (punctp #\@)
                       do (pop toks)
                          (let ((a (pop toks)))
                            (unless (and a (eq (first a) :name) (string= (second a) "memo"))
                              (ebnf-error "line ~A: the rule ~A: the attribute is @memo" (third tk) (second tk)))
                            (pushnew :memo attrs)))
                 (expect #\= (format nil "the rule ~A" (second tk)))
                 (let ((body (alts #\;)))
                   (expect #\; (format nil "the rule ~A" (second tk)))
                   (multiple-value-setq (body attrs) (infix (second tk) body attrs))
                   (when (find (second tk) rules :key #'first :test #'string=)
                     (ebnf-error "line ~A: the rule ~A is defined twice" (third tk) (second tk)))
                   (push (list (second tk) attrs body (third tk)) rules)))))
    (nreverse rules)))

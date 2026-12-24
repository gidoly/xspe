;;;; first.lisp - FIRST and FOLLOW sets of k tokens, and the LL(k) decisions of a grammar
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A set is a list of tuples, each a list of token kinds (integers) of at most k: a tuple shorter than
;;;; k is one whose derivation ends there (at the end of the start rule). The context of a place in a
;;;; rule is the list of nodes that come after it, ended by (:follow rule): the lookahead of an
;;;; alternative there is FIRST-k of the alternative, then its context. That is strong LL(k) with the
;;;; context of the place, a bit stronger than strong LL(k) with only FOLLOW of the rule [LLK70].

(in-package :ebnf)

(defstruct (gram (:conc-name g-))
  name
  rules        ; (name attrs node line), the order of the text
  (table (make-hash-table :test 'equal))      ; name -> (name attrs node line)
  start        ; the start rule's name
  kmax         ; the grammar's largest k
  (first (make-hash-table :test 'equal))      ; (k . name) -> set
  (follow (make-hash-table :test 'equal))     ; (k . name) -> set
  occurrences  ; (name . context) for each (:n name) of every body
  problems)    ; strings: what the grammar cannot be, refused by DEFGRAMMAR

;;; ---- sets ---------------------------------------------------------------------------------------

(defun set-union (a b)
  (let ((h (make-hash-table :test 'equal)) (out nil))
    (dolist (x a) (unless (gethash x h) (setf (gethash x h) t) (push x out)))
    (dolist (x b) (unless (gethash x h) (setf (gethash x h) t) (push x out)))
    (nreverse out)))

(defun set-equal (a b)
  (and (= (length a) (length b))
       (let ((h (make-hash-table :test 'equal)))
         (dolist (x a) (setf (gethash x h) t))
         (every (lambda (x) (gethash x h)) b))))

(defun concat-k (a b k)
  "A then B, each tuple cut to K: a tuple of A that is K long already needs nothing of B"
  (let ((h (make-hash-table :test 'equal)) (out nil))
    (dolist (x a)
      (if (>= (length x) k)
          (unless (gethash x h) (setf (gethash x h) t) (push x out))
          (dolist (y b)
            (let ((z (append x y)))
              (when (> (length z) k) (setq z (subseq z 0 k)))
              (unless (gethash z h) (setf (gethash z h) t) (push z out))))))
    (nreverse out)))

(defun cut-k (set k)
  (set-union nil (mapcar (lambda (x) (if (> (length x) k) (subseq x 0 k) x)) set)))

(defun tuples-overlap-p (x y)
  "can one input start with both X and Y: one is a prefix of the other (a short tuple ends there, and
   what comes after it is not known)"
  (loop for a in x for b in y always (= a b)))

(defun sets-overlap (a b)
  "the tuples of A that overlap one of B"
  (remove-if-not (lambda (x) (some (lambda (y) (tuples-overlap-p x y)) b)) a))

;;; ---- FIRST-k ----------------------------------------------------------------------------------

(defun first-k (g node k)
  "FIRST-k of NODE, with the rules' sets as the tables hold them now"
  (ecase (first node)
    (:t (list (list (second node))))
    (:n (or (gethash (cons k (second node)) (g-first g)) nil))
    (:follow (or (gethash (cons k (second node)) (g-follow g)) nil))
    (:seq (first-k-seq g (rest node) k))
    (:open (first-k g (second node) k))
    (:alt (reduce (lambda (s x) (set-union s (first-k g x k))) (cddr node) :initial-value nil))
    (:opt (set-union (list nil) (first-k g (second node) k)))
    (:rep (let ((x (first-k g (second node) k)) (r (list nil)))
            ;; R = () or X then R, to its fixed point (at most K rounds add something)
            (loop (let ((r2 (set-union (list nil) (concat-k x r k))))
                    (when (set-equal r2 r) (return r))
                    (setq r r2)))))
    ((:pred :act) (list nil))
    (:err nil)))

(defun first-k-seq (g nodes k)
  (let ((s (list nil)))
    (dolist (x nodes s)
      (when (every (lambda (tu) (>= (length tu) k)) s) (return s))
      (setq s (concat-k s (first-k g x k) k)))))

(defun compute-first (g k)
  (unless (gethash (cons k (g-start g)) (g-first g))
    (loop (let ((changed nil))
            (dolist (r (g-rules g))
              (let* ((key (cons k (first r))) (old (gethash key (g-first g)))
                     (new (set-union old (first-k g (third r) k))))
                (unless (set-equal old new) (setf (gethash key (g-first g)) new changed t))))
            (unless changed (return))))
    ;; a rule that derives nothing has the empty set: mark it as computed
    (dolist (r (g-rules g))
      (unless (gethash (cons k (first r)) (g-first g)) (setf (gethash (cons k (first r)) (g-first g)) nil)))))

;;; ---- contexts and FOLLOW-k --------------------------------------------------------------------

(defun walk-contexts (node context fn)
  "call FN on each node under NODE with its context (the nodes after it, ended by (:follow rule))"
  (funcall fn node context)
  (case (first node)
    (:seq (loop for (x . rest) on (rest node)
                do (walk-contexts x (append rest context) fn)))
    (:alt (dolist (x (cddr node)) (walk-contexts x context fn)))
    ((:opt :open) (walk-contexts (second node) context fn))
    (:rep (walk-contexts (second node) (cons node context) fn))))

(defun collect-occurrences (g)
  (setf (g-occurrences g) nil)
  (dolist (r (g-rules g))
    (walk-contexts (third r) (list (list :follow (first r)))
                   (lambda (node context)
                     (when (eq (first node) :n) (push (cons (second node) context) (g-occurrences g)))))))

(defun compute-follow (g k)
  (compute-first g k)
  (unless (gethash (cons k (g-start g)) (g-follow g))
    (dolist (r (g-rules g)) (setf (gethash (cons k (first r)) (g-follow g)) nil))
    ;; the start rule is followed by the end of the input
    (setf (gethash (cons k (g-start g)) (g-follow g)) (list nil))
    (loop (let ((changed nil))
            (dolist (o (g-occurrences g))
              (let* ((key (cons k (car o))) (old (gethash key (g-follow g)))
                     (new (set-union old (first-k-seq g (cdr o) k))))
                (unless (set-equal old new) (setf (gethash key (g-follow g)) new changed t))))
            (unless changed (return))))))

(defun lookahead (g node context k)
  "the tuples of K tokens that can start NODE at a place of this CONTEXT"
  (compute-follow g k)
  (first-k-seq g (cons node context) k))

;;; ---- the decisions ------------------------------------------------------------------------------

(defun guard-of (node)
  "the predicate at the front of NODE (an alternative), or NIL"
  (case (first node)
    (:pred (second node))
    (:seq (and (rest node) (guard-of (second node))))
    (:open (guard-of (second node)))
    (t nil)))

(defun open-p (node)
  (eq (first node) :open))

(defun check-open (g)
  "~ stands only where the order of the text says what it takes: as the last alternative of |, or in front of
   a predicate that says when"
  (dolist (r (g-rules g))
    (walk-contexts (third r) nil
                   (lambda (node context)
                     (declare (ignore context))
                     (flet ((bad (what)
                              (push (format nil "the rule ~A: ~~ ~A" (first r) what) (g-problems g))))
                       (case (first node)
                         (:alt (loop for (a . rest) on (cddr node)
                                     do (when (and rest (open-p a) (not (guard-of a)))
                                          (bad "without a predicate before another alternative"))
                                        (when (and (eq (second node) :try) (open-p a))
                                          (bad "in an ordered choice"))))
                         ((:opt :rep) (when (and (open-p (second node)) (not (guard-of (second node))))
                                        (bad "without a predicate as the body of [ ] or { }"))))))))
  (dolist (r (g-rules g))
    (when (open-p (third r))
      (push (format nil "the rule ~A: ~~ with no alternative before it" (first r)) (g-problems g)))))

(defun tuple-text (g tuple)
  (format nil "~{~A~^ ~}" (mapcar (lambda (kind) (kind-name g kind)) tuple)))

(defun decide (g where alts context greedy &optional optional)
  "the decision among ALTS (nodes) at a place of CONTEXT: (k set...), each alternative's lookahead set
   at the smallest k up to the grammar's that tells them apart, where a predicate at the front of an
   earlier alternative, or GREEDY (the first alternative), may settle an overlap. Else a problem is
   recorded and the sets of the largest k are given. OPTIONAL: the alternatives are the body of a [ ] or
   { } and the empty sequence, for the message."
  (let ((guards (mapcar #'guard-of alts)) (last nil))
    (loop for k from 1 to (g-kmax g)
          do (let ((sets (mapcar (lambda (a) (lookahead g a context k)) alts)) (bad nil))
               (loop for (si . rest) on sets for i from 0
                     do (loop for sj in rest for j from (1+ i)
                              do (let ((o (sets-overlap si sj)))
                                   (when (and o (not (nth i guards)) (not (and greedy (= i 0)))
                                              ;; an open alternative takes what the earlier ones leave
                                              (not (open-p (nth j alts))))
                                     (push (list i j o) bad)))))
               (setq last (list k sets (nreverse bad)))
               (unless (third last) (return-from decide (cons k sets)))))
    (destructuring-bind (k sets bad) last
      (dolist (b bad)
        (destructuring-bind (i j o) b
          (push (format nil "~A: ~A both start with ~A at k = ~D~:[~; (and ~D more)~]"
                        where (if optional "its body and what follows"
                                  (format nil "alternatives ~D and ~D" (1+ i) (1+ j)))
                        (tuple-text g (first o)) k (rest o) (length (rest o)))
                (g-problems g))))
      (cons k sets))))

(defun check-left-recursion (g)
  "a rule that can call itself before it consumes a token is refused: its function would not end"
  (compute-first g 1)
  (let ((left (make-hash-table :test 'equal)))
    ;; the rules each rule can call first: through its nullable prefix
    (labels ((nullable (node) (member nil (first-k g node 1)))
             (lefts (node)
               (case (first node)
                 (:n (list (second node)))
                 (:seq (let ((out nil))
                         (dolist (x (rest node) out)
                           (setq out (append out (lefts x)))
                           (unless (nullable x) (return out)))))
                 (:alt (loop for x in (cddr node) append (lefts x)))
                 (:open (lefts (second node)))
                 ((:opt :rep) (lefts (second node)))
                 (t nil))))
      (dolist (r (g-rules g)) (setf (gethash (first r) left) (remove-duplicates (lefts (third r)) :test #'string=)))
      (dolist (r (g-rules g))
        (let ((seen nil) (todo (gethash (first r) left)))
          (loop while todo
                do (let ((x (pop todo)))
                     (cond ((string= x (first r))
                            (push (format nil "the rule ~A calls itself before it consumes a token (left recursion)"
                                          (first r))
                                  (g-problems g))
                            (return))
                           ((not (member x seen :test #'string=))
                            (push x seen)
                            (setq todo (append (gethash x left) todo)))))))))))

(defun check-empty-loops (g)
  "a repetition whose body can consume nothing would not end"
  (dolist (r (g-rules g))
    (walk-contexts (third r) nil
                   (lambda (node context)
                     (declare (ignore context))
                     ;; an open body's guard says when another round starts: it has to consume
                     (when (and (eq (first node) :rep) (not (open-p (second node)))
                                (member nil (first-k g (second node) 1)))
                       (push (format nil "the rule ~A: a repetition { } whose body can consume nothing" (first r))
                             (g-problems g)))))))

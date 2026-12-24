;;;; emit.lisp - DEFGRAMMAR: a grammar to recursive-descent functions in the static subset
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (defgrammar NAME
;;;;   (:prefix P)                    each rule R is the function P-R: () -> 1 when it matched, 0 when not
;;;;   (:k 1)                         the most tokens of lookahead a decision may use
;;;;   (:start R)                     the start rule (the first rule of the text when not given)
;;;;   (:peek F) (:next F) (:fail F)  the lexer: (F I) the kind of the token I after this one (0 this
;;;;                                  one), (F) past this token, (F ID) a mismatch, ID a set of expected
;;;;                                  kinds (P-EXPECTED-COUNT, P-EXPECTED-AT)
;;;;   (:mark F) (:reset F)           with / or @memo: (F) the parser's state as a u32, (F STATE) back to it
;;;;   (:result F) (:replay F)        with @memo: (F) what the rule made, as a u32, (F VALUE) make it again
;;;;   (:memo-size N)                 with @memo: the slots of the memo, a power of two (default 4096)
;;;;   (:tokens (NAME CONSTANT)...)   the token classes: the name in the text, its kind's constant
;;;;   (:literals ("x" CONSTANT)...)  the literal tokens
;;;;   (:locals ("rule" (V INIT [TYPE])...)...)  variables of one rule's function, bound in order on entry
;;;;                                  (u32 when no TYPE). An action or a predicate that is a macro sees them.
;;;;   (:text "..."))                 the grammar, in EBNF (read.lisp)
;;;;
;;;; Every kind's constant must be defined when the form is expanded: the decisions compare the values.
;;;; A predicate ? p ? is the call (p), an action < a > the call (a), both in the package of the form;
;;;; a predicate gives 1 or 0, and an action's value is not used. Each problem of the grammar
;;;; (GRAMMAR-PROBLEMS) stops the expansion with its text.

(in-package :ebnf)

(defun kind-name (g kind)
  (or (cdr (assoc kind (getf (g-name g) :kind-names))) (format nil "#~D" kind)))

(defun option (options key &optional default)
  (let ((o (assoc key options)))
    (if o (second o) default)))

(defun resolve (g node options)
  "NODE with each token's text replaced by its kind, and each rule and predicate checked"
  (ecase (first node)
    (:t (let* ((text (second node))
               (entry (if (class-name-p text)
                          (assoc text (cdr (assoc :tokens options)) :test #'string-equal :key #'string)
                          (assoc text (cdr (assoc :literals options)) :test #'equal))))
          (unless entry
            (push (if (class-name-p text)
                      (format nil "the token ~A is not in :tokens" text)
                      (format nil "the token ~S is not in :literals" text))
                  (g-problems g))
            (return-from resolve (list :t 0)))
          (let ((c (second entry)))
            (unless (and (symbolp c) (boundp c) (integerp (symbol-value c)))
              (push (format nil "the token ~A: ~S is not a defined integer constant" text c) (g-problems g))
              (return-from resolve (list :t 0)))
            (let ((kind (symbol-value c)))
              (pushnew (cons kind (if (class-name-p text) text (format nil "~S" text)))
                       (getf (g-name g) :kind-names) :key #'car)
              (list :t kind)))))
    (:n (unless (gethash (second node) (g-table g))
          (push (format nil "the rule ~A is used and not defined" (second node)) (g-problems g)))
        node)
    (:seq (cons :seq (mapcar (lambda (x) (resolve g x options)) (rest node))))
    (:alt (list* :alt (second node) (mapcar (lambda (x) (resolve g x options)) (cddr node))))
    ((:opt :rep) (list (first node) (resolve g (second node) options) (third node)))
    (:open (list :open (resolve g (second node) options)))
    ((:pred :act :err) node)))

(defun make-grammar (name options)
  (let* ((text (or (option options :text) (ebnf-error "the grammar ~A has no :text" name)))
         (g (make-gram :name (list :name name) :kmax (option options :k 1))))
    (setf (g-rules g) (read-ebnf text))
    (unless (g-rules g) (ebnf-error "the grammar ~A has no rule" name))
    (dolist (r (g-rules g)) (setf (gethash (first r) (g-table g)) r))
    (setf (g-start g) (let ((s (option options :start)))
                        (if s (string-downcase (string s)) (first (first (g-rules g))))))
    (unless (gethash (g-start g) (g-table g)) (ebnf-error "the grammar ~A: no start rule ~A" name (g-start g)))
    (dolist (l (cdr (assoc :locals options)))
      (unless (gethash (first l) (g-table g))
        (push (format nil "the rule ~A of :locals is not defined" (first l)) (g-problems g))))
    (setf (g-rules g) (mapcar (lambda (r) (list (first r) (second r) (resolve g (third r) options) (fourth r)))
                              (g-rules g)))
    (dolist (r (g-rules g)) (setf (gethash (first r) (g-table g)) r))
    (unless (g-problems g)
      (check-open g)
      (collect-occurrences g)
      (check-left-recursion g)
      (check-empty-loops g))
    g))

;;; ---- the emitter --------------------------------------------------------------------------------

(defstruct (emitter (:conc-name e-))
  g options pkg prefix
  (sets (make-hash-table :test 'equal)) (nsets 0) (set-list nil)   ; the expected sets
  (memo-rules nil)
  dry)                                                              ; only the decisions: no hook needed

(defun sym (e fmt &rest args)
  (intern (string-upcase (apply #'format nil fmt args)) (e-pkg e)))

(defun hook (e key)
  (let ((f (option (e-options e) key)))
    (unless (or f (e-dry e)) (ebnf-error "the grammar ~A needs ~S" (getf (g-name (e-g e)) :name) key))
    f))

(defun rule-fn (e name) (sym e "~A-~A" (e-prefix e) name))

(defun expected-id (e kinds)
  "the number of the set of KINDS (sorted, once each) in the table P-EXPECTED-..."
  (let ((key (sort (remove-duplicates kinds) #'<)))
    (or (gethash key (e-sets e))
        (prog1 (setf (gethash key (e-sets e)) (e-nsets e))
          (push key (e-set-list e))
          (incf (e-nsets e))))))

(defun fail-form (e kinds)
  `(progn (,(hook e :fail) ,(expected-id e kinds)) nil))

(defun heads (sets)
  (remove-duplicates (loop for s in sets append (loop for tu in s when tu collect (first tu)))))

(defun la-test (e set depth)
  "a form true when the tokens from DEPTH on start with a tuple of SET (each cut to what is left)"
  (cond ((member nil set) t)
        (t (let ((groups nil))
             (dolist (tu set)
               (let ((g (assoc (first tu) groups)))
                 (if g (push (rest tu) (cdr g)) (push (list (first tu) (rest tu)) groups))))
             (setq groups (sort groups #'< :key #'car))
             (if (every (lambda (g) (member nil (cdr g))) groups)
                 `(case (,(hook e :peek) ,depth) (,(mapcar #'car groups) t) (t nil))
                 `(case (,(hook e :peek) ,depth)
                    ,@(mapcar (lambda (g) `((,(car g)) ,(la-test e (cdr g) (1+ depth)))) groups)
                    (t nil)))))))

(defun emit-node (e rule node context)
  "a form that matches NODE, true when it did: CONTEXT is what follows it in RULE"
  (let ((g (e-g e)))
    (ecase (first node)
      (:open (emit-node e rule (second node) context))
      (:t `(cond ((= (,(hook e :peek) 0) ,(second node)) (,(hook e :next)) t)
                 (t ,@(cdr (fail-form e (list (second node)))))))
      (:n `(/= (,(rule-fn e (second node))) 0))
      (:pred `(cond ((/= (,(intern (string-upcase (second node)) (e-pkg e))) 0) t)
                    (t ,@(cdr (fail-form e nil)))))
      (:act `(progn (,(intern (string-upcase (second node)) (e-pkg e))) t))
      (:err `(progn (,(intern (string-upcase (second node)) (e-pkg e))) nil))
      (:seq (cond ((null (rest node)) t)
                  ((null (cddr node)) (emit-node e rule (second node) context))
                  (t `(and ,@(loop for (x . rest) on (rest node)
                                   collect (emit-node e rule x (append rest context)))))))
      (:alt (if (eq (second node) :try)
                (emit-try e rule (cddr node) context)
                (emit-choice e rule (cddr node) context nil (format nil "the rule ~A" rule))))
      (:opt (let* ((d (decide g (format nil "the rule ~A, [ ]" rule) (list (second node) '(:seq)) context
                              (third node) t))
                   (sets (cdr d)))
              `(if ,(alt-test e (second node) (first sets) d)
                   ,(emit-node e rule (strip-guard (second node)) context)
                   t)))
      (:rep (let* ((ctx (cons node context))
                   ;; another round is the body then the loop again; the exit, what follows the loop
                   (d (decide g (format nil "the rule ~A, { }" rule) (list (list :seq (second node) node) '(:seq))
                              context (third node) t))
                   (sets (cdr d)) (ok (gensym "OK")))
              `(let ((,ok 1))
                 (declare (type (unsigned-byte 32) ,ok))
                 (loop while (and (= ,ok 1) ,(alt-test e (second node) (first sets) d))
                       do (unless ,(emit-node e rule (strip-guard (second node)) ctx) (setq ,ok 0)))
                 (= ,ok 1)))))))

(defun strip-guard (node)
  "NODE without its front predicate, which the decision has called"
  (cond ((eq (first node) :pred) '(:seq))
        ((eq (first node) :open) (strip-guard (second node)))
        ((and (eq (first node) :seq) (rest node) (guard-of (second node)))
         (cons :seq (cons (strip-guard (second node)) (cddr node))))
        (t node)))

(defun alt-test (e node set d)
  (declare (ignore d))
  (let ((test (if (eq (first node) :open) t (la-test e set 0))) (guard (guard-of node)))
    (cond ((null guard) test)
          ((eq test t) `(/= (,(intern (string-upcase guard) (e-pkg e))) 0))
          (t `(and ,test (/= (,(intern (string-upcase guard) (e-pkg e))) 0))))))

(defun emit-choice (e rule alts context greedy where)
  (let* ((d (decide (e-g e) where alts context greedy)) (sets (cdr d)))
    ;; the alternatives are tested on one look at the token at hand: nothing between them moves
    (let* ((la (gensym "LA"))
           (peek0 (list (hook e :peek) 0))
           (clauses (loop for a in alts for s in sets
                          collect `(,(subst la peek0 (alt-test e a s d) :test #'equal)
                                     ,(emit-node e rule (strip-guard a) context)))))
      `(let ((,la ,peek0))
         (declare (type (unsigned-byte 32) ,la) (ignorable ,la))
         (cond ,@clauses
               ,@(unless (eq (first (first (last clauses))) t)
                   `((t ,@(cdr (fail-form e (heads sets)))))))))))

(defun emit-try (e rule alts context)
  "an ordered choice: each alternative from the same state, until one matches"
  (let ((m (gensym "M")))
    `(let ((,m (,(hook e :mark))))
       (declare (type (unsigned-byte 32) ,m))
       (cond ,@(loop for a in alts
                     collect `((cond (,(emit-node e rule a context) t) (t (,(hook e :reset) ,m) nil)) t))
             (t nil)))))

(defun emit-left (e name node sizes locals)
  "a rule with { @left }: one function climbs the levels. P-NAME-AT takes the operators of the levels MIN
   and tighter"
  (let* ((items (rest node))
         (rep (find :rep items :key #'first))
         (inner (rest (second rep)))
         (kinds (mapcar #'second (cddr (first inner))))
         (before (second inner)) (after (fourth inner))
         (at (sym e "~A-~A-at" (e-prefix e) name))
         (context (list (list :follow name)))
         (level (gensym "LEVEL")) (ok (gensym "OK")) (min (gensym "MIN"))
         (table (loop for n in sizes for l from 1
                      collect (list (loop repeat n collect (pop kinds)) l)))
         (head (ldiff items (member rep items)))
         (tail (rest (member rep items)))
         (seq (lambda (xs) (emit-node e name (cons :seq xs) context))))
    ;; the repetition's conflicts are found as for any other
    (unless (e-dry e) (emit-node e name rep (append tail context)))
    `(progn
       (defun ,at (,min)
         (declare (type (unsigned-byte 32) ,min))
         (let* ,(mapcar (lambda (l) (list (first l) (second l))) locals)
           (declare ,@(mapcar (lambda (l) `(type ,(or (third l) '(unsigned-byte 32)) ,(first l))) locals)
                    (ignorable ,@(mapcar #'first locals)))
           (if (and ,(funcall seq head)
                    (let ((,ok 1))
                      (declare (type (unsigned-byte 32) ,ok))
                      (loop while (= ,ok 1)
                            do (let ((,level (case (,(hook e :peek) 0) ,@table (t 0))))
                                 (declare (type (unsigned-byte 32) ,level))
                                 (when (< ,level ,min) (return))
                                 (,(hook e :next))
                                 (unless (and ,(funcall seq (list before))
                                              (/= (,at (+ ,level 1)) 0)
                                              ,(funcall seq (list after)))
                                   (setq ,ok 0))))
                      (= ,ok 1))
                    ,(funcall seq tail))
               1 0)))
       (defun ,(rule-fn e name) () (,at 1)))))

(defun emit-rule (e r index)
  (destructuring-bind (name attrs node line) r
    (declare (ignore line))
    (let ((left (assoc :left (remove-if-not #'consp attrs)))
          (locals (cdr (assoc name (cdr (assoc :locals (e-options e))) :test #'string=))))
      (when left (return-from emit-rule (emit-left e name node (rest left) locals))))
    (let ((body (emit-node e name node (list (list :follow name))))
          (locals (cdr (assoc name (cdr (assoc :locals (e-options e))) :test #'string=))))
      (cond ((member :memo attrs) (emit-memo e name index body))
            (locals
             `(defun ,(rule-fn e name) ()
                (let* ,(mapcar (lambda (l) (list (first l) (second l))) locals)
                  (declare ,@(mapcar (lambda (l) `(type ,(or (third l) '(unsigned-byte 32)) ,(first l))) locals)
                           (ignorable ,@(mapcar #'first locals)))
                  (if ,body 1 0))))
            (t `(defun ,(rule-fn e name) () (if ,body 1 0)))))))

(defun memo-var (e what) (sym e "*~A-memo-~A*" (e-prefix e) what))

(defun emit-memo (e name index body)
  "the rule's result for each state: a hit puts back the state after it, and what it made"
  (push name (e-memo-rules e))
  (let ((p (gensym "P")) (s (gensym "S")) (r (gensym "R")) (mask (1- (option (e-options e) :memo-size 4096))))
    `(defun ,(rule-fn e name) ()
       (let* ((,p (,(hook e :mark)))
              (,s (logand (+ (* ,p 31) ,index) ,mask)))
         (declare (type (unsigned-byte 32) ,p ,s))
         (cond ((and (= (aref ,(memo-var e "rule") ,s) ,(1+ index)) (= (aref ,(memo-var e "state") ,s) ,p))
                (cond ((= (aref ,(memo-var e "ok") ,s) 1)
                       (,(hook e :reset) (aref ,(memo-var e "end") ,s))
                       (,(hook e :replay) (aref ,(memo-var e "value") ,s))
                       1)
                      (t 0)))
               (t (let ((,r (if ,body 1 0)))
                    (declare (type (unsigned-byte 32) ,r))
                    (setf (aref ,(memo-var e "rule") ,s) ,(1+ index)
                          (aref ,(memo-var e "state") ,s) ,p
                          (aref ,(memo-var e "ok") ,s) ,r
                          (aref ,(memo-var e "end") ,s) (,(hook e :mark))
                          (aref ,(memo-var e "value") ,s) (if (= ,r 1) (,(hook e :result)) 0))
                    ,r)))))))

(defun u32-table (var values)
  (let ((n (max 1 (length values))))
    `((declaim (type (simple-array (unsigned-byte 32) (,n)) ,var))
      (defvar ,var (make-array ,n :element-type '(unsigned-byte 32)
                                  :initial-contents ',(or values (list 0)))))))

(defun grammar-forms (name options)
  "the forms of DEFGRAMMAR, or an error with the grammar's problems"
  (let* ((g (make-grammar name options))
         (e (make-emitter :g g :options options :pkg *package*
                          :prefix (string (option options :prefix name)))))
    (let ((defuns (unless (g-problems g)
                    (loop for r in (g-rules g) for i from 0 collect (emit-rule e r i)))))
      (when (g-problems g)
        (ebnf-error "the grammar ~A is not LL(~D):~{~%  ~A~}" name (g-kmax g) (reverse (g-problems g))))
      (let* ((sets (reverse (e-set-list e)))
             (offsets (let ((o 0)) (mapcar (lambda (s) (prog1 o (incf o (length s)))) sets)))
             (exp-n (sym e "~A-expected-count" (e-prefix e)))
             (exp-at (sym e "~A-expected-at" (e-prefix e)))
             (v-off (sym e "*~A-expected-offset*" (e-prefix e)))
             (v-kind (sym e "*~A-expected-kind*" (e-prefix e)))
             (size (option options :memo-size 4096)))
        (when (and (e-memo-rules e) (/= (logand size (1- size)) 0))
          (ebnf-error "the grammar ~A: :memo-size ~D is not a power of two" name size))
        `(progn
           ,@(u32-table v-off (append offsets (list (reduce #'+ (mapcar #'length sets)))))
           ,@(u32-table v-kind (apply #'append sets))
           ,@(when (e-memo-rules e)
               (loop for w in '("rule" "state" "ok" "end" "value")
                     append `((declaim (type (simple-array (unsigned-byte 32) (,size)) ,(memo-var e w)))
                              (defvar ,(memo-var e w) (make-array ,size :element-type '(unsigned-byte 32)
                                                                       :initial-element 0)))))
           ,@(when (e-memo-rules e)
               `((defun ,(sym e "~A-memo-reset" (e-prefix e)) ()
                   "forget every result of the memo: before each parse"
                   (dotimes (i ,size) (setf (aref ,(memo-var e "rule") i) 0)))))
           (defun ,exp-n (id)
             "the kinds in the expected set ID that the parser gave its :fail"
             (declare (type (unsigned-byte 32) id))
             (if (< id ,(length sets)) (- (aref ,v-off (+ id 1)) (aref ,v-off id)) 0))
           (defun ,exp-at (id i)
             "kind I of the expected set ID"
             (declare (type (unsigned-byte 32) id i))
             (if (< i (,exp-n id)) (aref ,v-kind (+ (aref ,v-off id) i)) 0))
           ,@defuns
           ',name)))))

(defmacro defgrammar (name &rest options)
  "NAME's parser, from the EBNF of its :text (see the head of this file)"
  (grammar-forms name options))

(defun grammar-problems (name &rest options)
  "the problems of the grammar NAME with OPTIONS (as DEFGRAMMAR's), a list of strings: none when it is
   LL(k) and complete. For tests of what DEFGRAMMAR refuses."
  (let ((g (make-grammar name options)))
    (unless (g-problems g)
      (let ((e (make-emitter :g g :options options :pkg *package* :prefix "x" :dry t)))
        (dolist (r (g-rules g)) (emit-node e (first r) (third r) (list (list :follow (first r)))))))
    (reverse (g-problems g))))

(defun grammar-report (name &rest options)
  "a text of each rule's FIRST-1 and FOLLOW-1, for a grammar's author"
  (let ((g (make-grammar name options)))
    (compute-follow g 1)
    (with-output-to-string (s)
      (dolist (r (g-rules g))
        (format s "~A~%  first  ~{~A~^ ~}~%  follow ~{~A~^ ~}~%" (first r)
                (mapcar (lambda (tu) (if tu (tuple-text g tu) "()")) (gethash (cons 1 (first r)) (g-first g)))
                (mapcar (lambda (tu) (if tu (tuple-text g tu) "$")) (gethash (cons 1 (first r)) (g-follow g))))))))

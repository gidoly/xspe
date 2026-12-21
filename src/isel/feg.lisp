;;;; feg.lisp - the flat e-graph's Lisp side (port of ucas src/egraph.c).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The ISA-neutral interface to the flat e-graph, the engine fegcore.lisp
;;;; (docs/ctil.md, "Engines"): FEG-SATURATE and FEG-EQUIV give its entries the
;;;; expression and the rules node by node and read the terms back as lists.
;;;; Also the encoding of core-vocabulary expressions into FEG expressions and
;;;; back.
;;;;
;;;; Non-integer / opaque subexpressions (guest registers (:reg r), state
;;;; slots (:slot s), memory reads, static expressions, etc.) are interned as
;;;; (:var id) leaves before saturation and restored on decode, so the
;;;; engine runs entirely over flat integer arrays.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(feg-encode feg-decode feg-compile-rule feg-saturate feg-equiv
            feg-rewrite-alts *feg-core-rules* *feg-inferred-rules*
            *feg-rounds* *feg-max-nodes* *feg-max-alts*)))

  (defvar *feg-rounds* 6 "default saturation rounds for flat e-graph")
  (defvar *feg-max-nodes* 16384 "default node budget for flat e-graph")
  (defvar *feg-max-alts* 8 "cheapest root-class alternatives extracted per call")

  (defun feg-i64-p (x)
    (and (integerp x) (>= x (- (ash 1 63))) (< x (ash 1 64))))

  (defun feg-encode (expr)
    "Encode a core-vocabulary expression into FEG syntax -> (values feg-expr opaque-vec)."
    (let ((opaque nil) (tab (make-hash-table :test 'equal)))
      (labels ((intern-opaque (x)
                 (let ((hit (gethash x tab)))
                   (if hit
                       (list :var hit)
                       (let ((id (length opaque)))
                         (setf (gethash x tab) id)
                         (push x opaque)
                         (list :var id)))))
               (nest-left (op args)
                 (let ((acc (enc (first args))))
                   (dolist (a (cdr args) acc)
                     (setq acc (list op acc (enc a))))))
               (enc (x)
                 (cond
                   ((feg-i64-p x) x)
                   ((or (atom x) (keywordp (car x)) (eq (car x) 'quote))
                    (intern-opaque x))
                   ((and (eq (car x) '+) (>= (length (cdr x)) 2))
                    (nest-left :add (cdr x)))
                   ((and (eq (car x) '-) (= (length x) 2))
                    (list :neg (enc (second x))))
                   ((and (eq (car x) '-) (= (length x) 3))
                    (list :sub (enc (second x)) (enc (third x))))
                   ((and (eq (car x) '*) (>= (length (cdr x)) 2))
                    (nest-left :mul (cdr x)))
                   ((and (eq (car x) 'logand) (>= (length (cdr x)) 2))
                    (nest-left :and (cdr x)))
                   ((and (eq (car x) 'logior) (>= (length (cdr x)) 2))
                    (nest-left :or (cdr x)))
                   ((and (eq (car x) 'logxor) (>= (length (cdr x)) 2))
                    (nest-left :xor (cdr x)))
                   ((and (eq (car x) 'lognot) (= (length x) 2))
                    (list :not (enc (second x))))
                   ((and (eq (car x) 'ash) (= (length x) 3)
                         (integerp (third x)) (>= (third x) 0) (< (third x) 64))
                    (list :shl (enc (second x)) (third x)))
                   ((and (eq (car x) 'wrap) (= (length x) 3)
                         (integerp (second x)) (<= 1 (second x) 64))
                    (list :wrap (second x) (enc (third x))))
                   ((and (eq (car x) 'sext) (= (length x) 3)
                         (integerp (second x)) (<= 1 (second x) 64))
                    (list :sext (second x) (enc (third x))))
                   (t (intern-opaque x)))))
        (let ((fe (enc expr)))
          (values fe (coerce (nreverse opaque) 'vector))))))

  (defun feg-decode (fe opaque-vec &optional (width 64))
    "Decode FEG expression FE back to core vocabulary using OPAQUE-VEC."
    (labels ((dec (x)
               (cond
                 ((integerp x)
                  (if (< x 0) (ldb (byte width 0) x) x))
                 ((atom x) x)
                 ((eq (car x) :var) (svref opaque-vec (second x)))
                 ((eq (car x) :add) (list '+ (dec (second x)) (dec (third x))))
                 ((eq (car x) :sub) (list '- (dec (second x)) (dec (third x))))
                 ((eq (car x) :mul) (list '* (dec (second x)) (dec (third x))))
                 ((eq (car x) :and) (list 'logand (dec (second x)) (dec (third x))))
                 ((eq (car x) :or)  (list 'logior (dec (second x)) (dec (third x))))
                 ((eq (car x) :xor) (list 'logxor (dec (second x)) (dec (third x))))
                 ((eq (car x) :neg) (list '- (dec (second x))))
                 ;; The e-graph's NOT is WIDTH bits wide, so its complement is wrapped to them, as
                 ;; an x86 form's body spells it (ANDN: (logand (wrap 64 (lognot src1)) src2)):
                 ;; a bare LOGNOT is a negative integer, which no tile's body matches.
                 ((eq (car x) :not) (list 'wrap width (list 'lognot (dec (second x)))))
                 ((eq (car x) :andn)
                  (list 'logand (list 'wrap width (list 'lognot (dec (second x)))) (dec (third x))))
                 ((eq (car x) :shl) (list 'ash (dec (second x)) (dec (third x))))
                 ((eq (car x) :shr)
                  (let ((b (dec (third x))))
                    (if (integerp b)
                        (list 'ash (list 'wrap width (dec (second x))) (- b))
                        (list 'ash (list 'wrap width (dec (second x))) (list '- b)))))
                 ((eq (car x) :sar)
                  (let ((b (dec (third x))))
                    (if (integerp b)
                        (list 'ash (list 'sext width (dec (second x))) (- b))
                        (list 'ash (list 'sext width (dec (second x))) (list '- b)))))
                 ((eq (car x) :wrap) (list 'wrap (second x) (dec (third x))))
                 ((eq (car x) :sext) (list 'sext (second x) (dec (third x))))
                 (t x))))
      (dec fe)))

  (defun feg-compile-pat (pat vars)
    "Compile a core pattern over VARS into FEG pattern syntax, or nil if unsupported."
    (labels ((cp (x)
               (cond
                 ((member x vars) (list :pvar (position x vars)))
                 ((feg-i64-p x) x)
                 ((atom x) (return-from feg-compile-pat nil))
                 ((and (eq (car x) '+) (= (length x) 3)) (list :add (cp (second x)) (cp (third x))))
                 ((and (eq (car x) '+) (= (length x) 4))
                  (list :add (list :add (cp (second x)) (cp (third x))) (cp (fourth x))))
                 ((and (eq (car x) '-) (= (length x) 2)) (list :neg (cp (second x))))
                 ((and (eq (car x) '-) (= (length x) 3)) (list :sub (cp (second x)) (cp (third x))))
                 ((and (eq (car x) '*) (= (length x) 3)) (list :mul (cp (second x)) (cp (third x))))
                 ((and (eq (car x) 'logand) (= (length x) 3)) (list :and (cp (second x)) (cp (third x))))
                 ((and (eq (car x) 'logior) (= (length x) 3)) (list :or (cp (second x)) (cp (third x))))
                 ((and (eq (car x) 'logxor) (= (length x) 3)) (list :xor (cp (second x)) (cp (third x))))
                 ((and (eq (car x) 'lognot) (= (length x) 2)) (list :not (cp (second x))))
                 ((and (eq (car x) 'ash) (= (length x) 3) (integerp (third x)) (>= (third x) 0))
                  (list :shl (cp (second x)) (third x)))
                 ((and (eq (car x) 'wrap) (= (length x) 3) (integerp (second x)))
                  (list :wrap (second x) (cp (third x))))
                 ((and (eq (car x) 'sext) (= (length x) 3) (integerp (second x)))
                  (list :sext (second x) (cp (third x))))
                 (t (return-from feg-compile-pat nil)))))
      (cp pat)))

  (defun feg-compile-rule (vars lhs rhs &optional both)
    "Compile (VARS LHS RHS BOTH) to a FEG rule (feg-lhs feg-rhs both), or nil."
    (let ((fl (feg-compile-pat lhs vars))
          (fr (feg-compile-pat rhs vars)))
      (and fl fr (list fl fr (if both t nil)))))

  ;; Core algebraic identities (every one SAT-proved in tests/isel/egraph.lisp)
  (defparameter *feg-core-rules*
    (list
     ;; Commutativity
     '((:add (:pvar 0) (:pvar 1)) (:add (:pvar 1) (:pvar 0)) nil)
     '((:mul (:pvar 0) (:pvar 1)) (:mul (:pvar 1) (:pvar 0)) nil)
     '((:and (:pvar 0) (:pvar 1)) (:and (:pvar 1) (:pvar 0)) nil)
     '((:or  (:pvar 0) (:pvar 1)) (:or  (:pvar 1) (:pvar 0)) nil)
     '((:xor (:pvar 0) (:pvar 1)) (:xor (:pvar 1) (:pvar 0)) nil)
     ;; Associativity
     '((:add (:add (:pvar 0) (:pvar 1)) (:pvar 2)) (:add (:pvar 0) (:add (:pvar 1) (:pvar 2))) t)
     '((:and (:and (:pvar 0) (:pvar 1)) (:pvar 2)) (:and (:pvar 0) (:and (:pvar 1) (:pvar 2))) t)
     '((:or  (:or  (:pvar 0) (:pvar 1)) (:pvar 2)) (:or  (:pvar 0) (:or  (:pvar 1) (:pvar 2))) t)
     '((:xor (:xor (:pvar 0) (:pvar 1)) (:pvar 2)) (:xor (:pvar 0) (:xor (:pvar 1) (:pvar 2))) t)
     ;; Identities & annihilators
     '((:add (:pvar 0) 0) (:pvar 0) nil)
     '((:sub (:pvar 0) 0) (:pvar 0) nil)
     '((:sub (:pvar 0) (:pvar 0)) 0 nil)
     '((:mul (:pvar 0) 1) (:pvar 0) nil)
     '((:mul (:pvar 0) 0) 0 nil)
     '((:and (:pvar 0) 0) 0 nil)
     '((:and (:pvar 0) -1) (:pvar 0) nil)
     '((:and (:pvar 0) (:pvar 0)) (:pvar 0) nil)
     '((:or  (:pvar 0) 0) (:pvar 0) nil)
     '((:or  (:pvar 0) -1) -1 nil)
     '((:or  (:pvar 0) (:pvar 0)) (:pvar 0) nil)
     '((:xor (:pvar 0) 0) (:pvar 0) nil)
     '((:xor (:pvar 0) (:pvar 0)) 0 nil)
     '((:xor (:pvar 0) -1) (:not (:pvar 0)) t)
     ;; Involution, negation, subtraction, ANDN, De Morgan
     '((:not (:not (:pvar 0))) (:pvar 0) nil)
     '((:neg (:neg (:pvar 0))) (:pvar 0) nil)
     '((:sub 0 (:pvar 0)) (:neg (:pvar 0)) t)
     '((:add (:pvar 0) (:neg (:pvar 1))) (:sub (:pvar 0) (:pvar 1)) t)
     '((:add (:not (:pvar 0)) 1) (:neg (:pvar 0)) t)
     '((:add (:add (:not (:pvar 0)) (:pvar 1)) 1) (:sub (:pvar 1) (:pvar 0)) t)
     '((:and (:not (:pvar 0)) (:pvar 1)) (:andn (:pvar 0) (:pvar 1)) t)
     '((:and (:pvar 1) (:not (:pvar 0))) (:andn (:pvar 0) (:pvar 1)) nil)
     '((:not (:and (:pvar 0) (:pvar 1))) (:or (:not (:pvar 0)) (:not (:pvar 1))) t)
     '((:not (:or  (:pvar 0) (:pvar 1))) (:and (:not (:pvar 0)) (:not (:pvar 1))) t)
     ;; Modular wrap absorption (64-bit and 32-bit)
     '((:wrap 64 (:wrap 64 (:pvar 0))) (:wrap 64 (:pvar 0)) nil)
     '((:wrap 32 (:wrap 64 (:pvar 0))) (:wrap 32 (:pvar 0)) nil)
     '((:wrap 32 (:wrap 32 (:pvar 0))) (:wrap 32 (:pvar 0)) nil)
     '((:wrap 64 (:add (:wrap 64 (:pvar 0)) (:pvar 1))) (:wrap 64 (:add (:pvar 0) (:pvar 1))) nil)
     '((:wrap 64 (:sub (:wrap 64 (:pvar 0)) (:pvar 1))) (:wrap 64 (:sub (:pvar 0) (:pvar 1))) nil)
     '((:wrap 64 (:sub (:pvar 0) (:wrap 64 (:pvar 1)))) (:wrap 64 (:sub (:pvar 0) (:pvar 1))) nil)
     '((:wrap 64 (:and (:wrap 64 (:pvar 0)) (:pvar 1))) (:wrap 64 (:and (:pvar 0) (:pvar 1))) nil)
     '((:wrap 64 (:or  (:wrap 64 (:pvar 0)) (:pvar 1))) (:wrap 64 (:or  (:pvar 0) (:pvar 1))) nil)
     '((:wrap 64 (:xor (:wrap 64 (:pvar 0)) (:pvar 1))) (:wrap 64 (:xor (:pvar 0) (:pvar 1))) nil)
     '((:wrap 64 (:neg (:wrap 64 (:pvar 0)))) (:wrap 64 (:neg (:pvar 0))) nil)
     '((:wrap 64 (:not (:wrap 64 (:pvar 0)))) (:wrap 64 (:not (:pvar 0))) nil)))

  (defvar *feg-inferred-rules* nil
    "SAT-proved rules inferred by Ruler (src/isel/rules.lisp), in FEG rule syntax.")

  ;; ---- the e-graph: fegcore.lisp's entries, given lists ----

  (defparameter *feg-ops*
    '(("ADD" . 3) ("+" . 3) ("SUB" . 4) ("-" . 4) ("MUL" . 5) ("*" . 5)
      ("AND" . 6) ("LOGAND" . 6) ("OR" . 7) ("LOGIOR" . 7) ("XOR" . 8) ("LOGXOR" . 8)
      ("SHL" . 9) ("SHR" . 10) ("SAR" . 11) ("NEG" . 12) ("NOT" . 13) ("LOGNOT" . 13)
      ("ANDN" . 14) ("WRAP" . 15) ("SEXT" . 16))
    "the names of the operations (the symbol's name, of any package) and their numbers in fegcore.lisp")

  (defparameter *feg-op-keys*
    #(:none :none :none :add :sub :mul :and :or :xor :shl :shr :sar :neg :not :andn :wrap :sext)
    "the keyword of each operation number, as the terms give it")

  (defun feg-op-code (sym)
    (unless (symbolp sym) (error "%feg: expected op symbol, got ~S" sym))
    (or (cdr (assoc (symbol-name sym) *feg-ops* :test #'string=))
        (error "%feg: unknown op ~A" (symbol-name sym))))

  (defun feg-op-unary-p (op) (or (= op +feg-neg+) (= op +feg-not+)))
  (defun feg-op-imm-p (op) (or (= op +feg-wrap+) (= op +feg-sext+)))

  (defun feg-word (x)
    "the low 64 bits of integer X, as a signed integer"
    (let ((u (ldb (byte 64 0) x)))
      (if (logbitp 63 u) (- u (ash 1 64)) u)))

  (defun feg-int (x what)
    (unless (integerp x) (error "%feg: ~A must be integer, got ~S" what x))
    (feg-word x))

  (defun feg-put-expr (x)
    "the class of FEG expression X, its nodes added operands first; -1 past the max-nodes"
    (cond
      ((integerp x) (fegc-add +feg-const+ 0 0 (feg-word x)))
      ((not (consp x)) (error "%feg: bad expr ~S" x))
      ((eq (car x) :var) (fegc-add +feg-var+ (feg-int (second x) "var id") 0 0))
      (t (let ((op (feg-op-code (car x))))
           (cond ((feg-op-unary-p op)
                  (let ((a (feg-put-expr (second x))))
                    (if (< a 0) -1 (fegc-add op a -1 0))))
                 ((feg-op-imm-p op)
                  (let* ((w (feg-int (second x) "width")) (b (feg-put-expr (third x))))
                    (if (< b 0) -1 (fegc-add op w b 0))))
                 (t (let* ((a (feg-put-expr (second x))) (b (feg-put-expr (third x))))
                      (if (or (< a 0) (< b 0)) -1 (fegc-add op a b 0)))))))))

  (defun feg-put-pattern (x)
    "the pattern of FEG pattern X, its nodes added operands first"
    (cond
      ((integerp x) (fegc-pattern +feg-const+ 0 0 (feg-word x)))
      ((not (consp x)) (error "%feg: bad pattern ~S" x))
      ((eq (car x) :pvar) (fegc-pattern +feg-pvar+ (feg-int (second x) "pvar id") 0 0))
      ((eq (car x) :var) (fegc-pattern +feg-var+ (feg-int (second x) "var id") 0 0))
      (t (let ((op (feg-op-code (car x))))
           (cond ((feg-op-unary-p op) (fegc-pattern op (feg-put-pattern (second x)) -1 0))
                 ((feg-op-imm-p op)
                  (let ((w (feg-int (second x) "width")))
                    (fegc-pattern op w (feg-put-pattern (third x)) 0)))
                 (t (let* ((a (feg-put-pattern (second x))) (b (feg-put-pattern (third x))))
                      (fegc-pattern op a b 0))))))))

  (defun feg-put-rules (rules)
    "each rule (lhs rhs both) of RULES into the e-graph"
    (dolist (r rules)
      (let* ((l (feg-put-pattern (first r))) (rr (feg-put-pattern (second r))))
        (fegc-rule l rr (if (third r) 1 0)))))

  (defun feg-term (e)
    "the FEG expression of term E of the last extraction"
    (let ((op (fegc-term-op e)))
      (cond ((= op +feg-const+) (fegc-term-ki e))
            ((= op +feg-var+) (list :var (fegc-term-a e)))
            ((feg-op-unary-p op) (list (svref *feg-op-keys* op) (feg-term (fegc-term-a e))))
            ((feg-op-imm-p op) (list (svref *feg-op-keys* op) (fegc-term-a e) (feg-term (fegc-term-b e))))
            (t (list (if (< op (length *feg-op-keys*)) (svref *feg-op-keys* op) :none)
                     (feg-term (fegc-term-a e)) (feg-term (fegc-term-b e)))))))

  (defun feg-full-p ()
    "true, with a line on stderr, when a capacity of fegcore.lisp's store is full: no answer then"
    (let ((why (fegc-failed)))
      (unless (= why 0)
        (format *error-output* "feg: the e-graph's ~A are full (~A, fegcore.lisp): no answer~%"
                (case why (1 "nodes") (2 "table slots") (3 "pattern nodes") (4 "rules") (5 "goals of a match")
                      (t "terms"))
                (case why (1 "+FEG-NODES+") (2 "+FEG-TABLE+") (3 "+FEG-PATTERNS+") (4 "+FEG-RULES+")
                      (5 "+FEG-GOALS+") (t "+FEG-TERMS+")))
        t)))

  (defvar *feg-sat-memo* (make-hash-table :test 'equal))
  (defvar *feg-sat-memo-rules* nil)

  (defun feg-saturate (fe &key (rules nil rules-p)
                             (width 64) (rounds *feg-rounds*)
                             (max-nodes *feg-max-nodes*) (max-alts *feg-max-alts*))
    "Saturate FEG expression FE -> (best-fe best-cost nclasses nnodes rounds-run alts), or nil when
     the e-graph's store is full."
    (let* ((use-cache (not rules-p))
           (key (and use-cache (list fe width rounds max-nodes max-alts))))
      (when use-cache
        (unless (eq *feg-sat-memo-rules* *feg-inferred-rules*)
          (clrhash *feg-sat-memo*)
          (setq *feg-sat-memo-rules* *feg-inferred-rules*))
        (multiple-value-bind (hit found) (gethash key *feg-sat-memo*)
          (when found (return-from feg-saturate hit))))
      (fegc-start width max-nodes)
      (let ((root (feg-put-expr fe)))
        (feg-put-rules (if rules-p rules (append *feg-core-rules* *feg-inferred-rules*)))
        (let* ((nrun (fegc-saturate rounds))
               (nalts (fegc-extract root max-alts))
               (res (unless (feg-full-p)
                      (list (if (>= (fegc-best-root) 0) (feg-term (fegc-best-root)) nil)
                            (fegc-best-cost) (fegc-classes) (fegc-nodes) nrun
                            (loop for i below nalts collect (feg-term (fegc-alt-root i)))))))
          (when (and use-cache (< (hash-table-count *feg-sat-memo*) 4096))
            (setf (gethash key *feg-sat-memo*) res))
          res))))

  (defun feg-equiv (fe1 fe2 &key (rules (append *feg-core-rules* *feg-inferred-rules*))
                              (width 64) (rounds *feg-rounds*) (max-nodes *feg-max-nodes*))
    "Check whether FE1 and FE2 become equivalent under RULES (nil when the e-graph's store is full)."
    (fegc-start width max-nodes)
    (let* ((r1 (feg-put-expr fe1)) (r2 (feg-put-expr fe2)))
      (feg-put-rules rules)
      (fegc-saturate rounds)
      (and (not (feg-full-p)) (= (fegc-same r1 r2) 1))))

  (defun feg-rewrite-alts (expr &key (rules nil rules-p)
                                  (width 64) (rounds *feg-rounds*)
                                  (max-nodes *feg-max-nodes*) (max-alts *feg-max-alts*))
    "Saturate core expression EXPR in the flat e-graph and return decoded alternative
     core expressions (best first, deduplicated)."
    (multiple-value-bind (fe ovec) (feg-encode expr)
      (if (or (integerp fe) (and (consp fe) (eq (car fe) :var)))
          (list expr)
          (let* ((res (if rules-p
                          (feg-saturate fe :rules rules :width width :rounds rounds
                                        :max-nodes max-nodes :max-alts max-alts)
                          (feg-saturate fe :width width :rounds rounds
                                        :max-nodes max-nodes :max-alts max-alts)))
                 (alts (sixth res))
                 (out nil))
            (dolist (a alts (nreverse out))
              (let ((d (feg-decode a ovec width)))
                (unless (member d out :test #'equal)
                  (push d out))))))))

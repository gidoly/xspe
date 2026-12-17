;;;; egraph.lisp - equality saturation over the core primitives, and tiling over its classes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Method: e-graphs and equality saturation [TATE09] [EGG21] (the op index,
;;;; the parent lists and the deferred, worklist rebuild are egg's), after
;;;; ucas 7677671a src/egraph.c; tiling as costed tree tiling [BURS88]
;;;; [AGT89], each class's best tile chosen over its members (docs/refs.md,
;;;; docs/meta.md).
;;;;
;;;; An e-graph holds an expression as classes of equal terms. An e-node is
;;;; an operation on classes, (op class...), or a leaf kept whole, (:leaf
;;;; x): an integer, a field, a guest register (:reg r), a state slot. Axioms
;;;; (DEFAXIOM, and every DEFREWRITE of tile.lisp) are applied to every
;;;; match: the other side is added and its class merged with the matched
;;;; one. After a round the classes are closed under congruence (two nodes
;;;; with the same operation on the same classes are one class), repairing
;;;; only the parents of the classes merged in that round. Saturation stops
;;;; when a round adds nothing, or at the node or round limit.
;;;;
;;;; The classes, nodes, congruence and matching are egcore.lisp's store, in
;;;; the static subset, which ctil lowers into itself and runs as C (docs/ctil.md,
;;;; "Engines"). This file keeps what is symbolic: it numbers operations and
;;;; leaves, compiles the axioms' sides and the tiles' bodies into the store's
;;;; patterns and programs, answers the store's questions (what a leaf is, a
;;;; fold, the unify hook) and turns its classes back into terms and plans.
;;;; The store works the way this file used to:
;;;;  - an index from each operation to the classes that have a node of it,
;;;;    so an axiom is matched only where its left side's operation is;
;;;;  - each class's parents (the nodes that use it), so a merge repairs
;;;;    only them;
;;;;  - a cap on the matches of one axiom in a round (*EG-MATCHES*), which
;;;;    keeps commutativity and associativity from flooding the graph.
;;;;
;;;; Three analyses ride along, as in egg:
;;;;  - a class's constant value, when a node of it folds (constant
;;;;    folding: the class gets the integer leaf);
;;;;  - "static": the class's value depends on instruction fields and
;;;;    constants only, so a translator computes it when it translates (an
;;;;    immediate, a mask);
;;;;  - an unsigned width bound (UWIDTH of match.lisp, per class): (wrap w c)
;;;;    is c when c is known to fit w bits.
;;;;
;;;; EG-COVER tiles a class: the cheapest of the tiles matching any of its
;;;; members (the tiles' bodies matched against the graph), a leaf, or a
;;;; static choice, with the hooks of the tree cover (tile.lisp): leaves,
;;;; operand targets, the unify hook for immediates' views. So a covering
;;;; whose guest spelling differs from the host's is found when the axioms
;;;; connect the two.
;;;;
;;;; Nothing here must be right for results to be right: whatever the
;;;; search extracts is proved by prove.lisp before it is used. Axioms only
;;;; steer, so a wrong axiom costs search time, never correctness.
;;;; tests/isel/egraph.lisp proves each axiom by SAT for any 72-bit signed
;;;; operands, its widths at 8, 16, 32 and 64. A DEFREWRITE with :widths
;;;; holds only for operands of those widths: it is proved for them, and the
;;;; saturation applies it only where the classes' widths prove them. An axiom
;;;; that holds only for narrow operands without saying so fails the test.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(defaxiom eg-new eg-add eg-union eg-rebuild eg-saturate eg-find eg-classes eg-term
            eg-static-p eg-const eg-stats eg-cover eg-seed *axioms* *eg-matches*))

  ;; ---- axioms ------------------------------------------------------------------

  (defvar *axioms* nil "((name vars lhs rhs when-fn) ...): equalities for saturation")

  (defmacro defaxiom (name vars lhs rhs &key when both)
    "LHS = RHS for every value of VARS where WHEN (a test over the VARS that
     are constants, others nil) holds; BOTH: also used right to left"
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (setq *axioms*
             (append (remove-if (lambda (a) (member (first a) '(,name ,(intern (format nil "~A<" name)))))
                                *axioms*)
                     (list (list ',name ',vars ',lhs ',rhs
                                 ,(and when `(lambda ,vars (declare (ignorable ,@vars)) ,when))))
                     ,(and both
                           `(list (list ',(intern (format nil "~A<" name)) ',vars ',rhs ',lhs
                                        ,(and when `(lambda ,vars (declare (ignorable ,@vars)) ,when)))))))
       ',name))

  ;; ---- what the store numbers -------------------------------------------------------
  ;; Operations and leaves keep their numbers for the whole run, in every e-graph.

  (defvar *eg-op-ids* (make-hash-table) "an operation's symbol -> its number in the store, from 1")
  (defvar *eg-op-syms* (make-hash-table) "a number -> its operation's symbol")
  (defvar *eg-leaf-ids* (make-hash-table :test 'equal) "a leaf (EQUAL) -> its number, from 0")
  (defvar *eg-leaf-values* (make-hash-table) "a number -> its leaf")

  (defparameter *foldable* '(+ - * logand logior logxor lognot ash 1+ 1- min max abs integer-length logcount))

  (defparameter *foldable-core* '("WRAP" "SEXT" "BSWAP" "ROTL" "ROTR" "CLZ" "CTZ" "POPCNT")
    "core forms folded by evaluating them (their arguments all constants)")

  (defun eg-width-rule (op)
    "how the store bounds a node of OP's unsigned width (egcore.lisp's +WIDTH-...+): the first
     operand's constant for a wrap or a memory read, its length for a count, the operands' for
     the logic, the shift's for ASH"
    (let ((name (and (symbolp op) (symbol-name op))))
      (cond ((null name) +width-none+)
            ((member name '("WRAP" "BSWAP" "MEM-READ" "LE-MEM") :test #'string=) +width-first+)
            ((member name '("CLZ" "POPCNT") :test #'string=) +width-length+)
            ((eq op 'ldb) +width-ldb+)
            ((string= name "B2I") +width-bit+)
            ((eq op 'logand) +width-and+)
            ((member op '(logior logxor)) +width-or+)
            ((eq op 'ash) +width-ash+)
            (t +width-none+))))

  (defun eg-folds-p (op)
    (or (member op *foldable*) (and (symbolp op) (member (symbol-name op) *foldable-core* :test #'string=))))

  (defun eg-op-tell (op n)
    "tell the store operation N's rules"
    (egc-op n (eg-width-rule op) (if (eg-folds-p op) 1 0))
    (eg-ok))

  (defun eg-op (op)
    "OP's number, the store told its rules the first time"
    (or (gethash op *eg-op-ids*)
        (let ((n (1+ (hash-table-count *eg-op-ids*))))
          (setf (gethash n *eg-op-syms*) op (gethash op *eg-op-ids*) n)
          (eg-op-tell op n)
          n)))

  (defun eg-op-sym (n) (if (= n 0) :leaf (gethash n *eg-op-syms*)))

  (defun eg-leaf (x)
    "leaf X's number"
    (or (gethash x *eg-leaf-ids*)
        (let ((n (hash-table-count *eg-leaf-ids*)))
          (setf (gethash n *eg-leaf-values*) x (gethash x *eg-leaf-ids*) n))))

  (defun eg-leaf-value (n) (gethash n *eg-leaf-values*))

  (defun eg-clamp (x)
    "integer X as the store keeps it, within +-2^62: a width or a shift past that is too wide anyway"
    (max (- (ash 1 62)) (min (ash 1 62) x)))

  ;; ---- the store's failures -------------------------------------------------------------

  (defparameter *eg-capacities*
    (list (list +full-classes+ '+eg-classes+ "classes") (list +full-nodes+ '+eg-nodes+ "nodes")
          (list +full-args+ '+eg-args+ "operands of nodes") (list +full-cells+ '+eg-cells+ "list cells")
          (list +full-ops+ '+eg-ops+ "operations") (list +full-consts+ '+eg-consts+ "constants")
          (list +full-patterns+ '+eg-patterns+ "pattern nodes") (list +full-program+ '+eg-program+ "instructions")
          (list +full-arena+ '+eg-arena+ "bindings of one match") (list +full-todo+ '+eg-todo+ "merges of a round")
          (list +full-values+ '+eg-values+ "classes the merges bind") (list +full-stack+ '+eg-stack+ "stack entries")
          (list +full-hooks+ '+eg-hooks+ "unify hook answers of one tile"))
    "each capacity's code (EGC-WHAT), its constant and what it counts")

  (defun eg-broken (status)
    "the store stopped for good (STATUS +EG-FULL+ or +EG-ODD-WIDTH+): say why"
    (cond ((= status +eg-odd-width+)
           (error "e-graph: class ~D got a width bound of ~D bits; the store keeps 0 to 2^31 - 2 (egcore.lisp)"
                  (egc-ask-class) (egc-odd-width)))
          ((= status +eg-full+)
           (let ((cap (assoc (egc-what) *eg-capacities*)))
             (if cap
                 (error "e-graph: the store holds ~D ~A at most (~A, egcore.lisp), and this e-graph needs more"
                        (symbol-value (second cap)) (third cap) (second cap))
                 (error "e-graph: the store is full, of capacity code ~D, which egraph.lisp does not know" (egc-what)))))
          (t (error "e-graph: the store answered ~D, which is no answer egcore.lisp gives" status))))

  (defun eg-store-use ()
    "what the store holds now of each capacity: ((constant used capacity what) ...); the e-graph's
     counts grow until the next EG-NEW, a match's and a round's start again with each"
    (mapcar (lambda (cap)
              (list (second cap)
                    (if (= (first cap) +full-ops+) (hash-table-count *eg-op-ids*) (egc-used (first cap)))
                    (symbol-value (second cap)) (third cap)))
            *eg-capacities*))

  (defun eg-ok ()
    (let ((f (egc-failed)))
      (unless (= f 0) (eg-broken f))))

  ;; ---- the store, made egraph.lisp's -----------------------------------------------------

  (defvar *eg-serial* 0 "the number egraph.lisp gave the store it last told what it knows")

  (defvar *eg-compiled* nil "what the store holds until EGC-FORGET: an EGC table (see EG-FORGET)")

  (defstruct (eg-compiled (:conc-name egx-))
    (axioms (make-hash-table :test 'equal))   ; (vars lhs rhs) -> (pattern from to regular)
    (matches (make-hash-table :test 'equal))  ; (pattern . vars) of EMATCH and TMATCH -> its pattern
    (forms (make-hash-table))                 ; a pattern node the unify hook may meet -> (form . vars)
    (tile-sets nil))                          ; ((tiles . groups) ...), the last used first

  (defun eg-forget ()
    "drop every pattern and program from the store, and what egraph.lisp kept of them"
    (egc-forget)
    (setq *eg-compiled* (make-eg-compiled)))

  (defun eg-store ()
    "make the store egraph.lisp's: one it has not told what it knows (ctil's lowered store, or the
     evaluated Lisp's after %NATIVES changed which runs) gets a number, every operation's rules and
     no pattern or program"
    (unless (and (/= *eg-serial* 0) (= (egc-serial) *eg-serial*))
      (setq *eg-serial* (1+ *eg-serial*))
      (egc-set-serial *eg-serial*)
      (eg-forget)
      (maphash (lambda (op n) (eg-op-tell op n)) *eg-op-ids*)
      (egc-op-names (eg-op 'wrap) (eg-op 'byte))))

  ;; ---- the graph --------------------------------------------------------------

  (defstruct (egraph (:conc-name eg-))
    (serial 0)                              ; its store's number
    (generation 0)                          ; its number in that store
    (terms (make-hash-table))               ; class -> its smallest term as the last rebuild found it
    (fields nil)                            ; alist: field symbol -> width
    (reg-width 64))

  (defun eg-new (&key fields (reg-width 64))
    "an empty e-graph; the store holds one at a time, so the one before is of no use from now on"
    (eg-store)
    (let ((generation (egc-reset)))
      (dolist (op *never-static*) (egc-never-static (eg-op op)))
      (dolist (op *pure-fns*) (egc-never-static (eg-op op)))
      (eg-ok)
      (make-egraph :serial *eg-serial* :generation generation :fields fields :reg-width reg-width)))

  (defun eg-check (g)
    "G is the e-graph the store holds"
    (unless (and (= (eg-serial g) (egc-serial)) (= (eg-generation g) (egc-generation)))
      (error "e-graph ~D of store ~D used after EG-NEW made e-graph ~D of store ~D: the store holds one at a time"
             (eg-generation g) (eg-serial g) (egc-generation) (egc-serial))))

  ;; ---- the store's questions -------------------------------------------------------

  (defvar *eg-matching* nil "the unify hook's context while a match runs: (vector-of-terms), or nil")

  (defun eg-tell-leaf (g leaf)
    "what leaf LEAF is: static, an integer, how wide"
    (let* ((x (eg-leaf-value leaf))
           (static (or (integerp x) (and (symbolp x) (or (assoc x (eg-fields g)) (static-p x)))))
           (w (cond ((and (integerp x) (>= x 0)) (integer-length x))
                    ((and (consp x) (eq (car x) :reg)) (eg-reg-width g))
                    ((and (symbolp x) (assoc x (eg-fields g))) (cdr (assoc x (eg-fields g))))
                    (*uwidth-leaf* (funcall *uwidth-leaf* x))
                    (t nil))))
      (unless (or (null w) (and (integerp w) (<= 0 w #x7FFFFFFE)))
        (error "e-graph: leaf ~S has a width bound of ~S bits; the store keeps 0 to 2^31 - 2" x w))
      (if (integerp x)
          (egc-tell-leaf (if static 1 0) 1 (eg-clamp x) (integer-length x) (if w (1+ w) 0))
          (egc-tell-leaf (if static 1 0) 0 0 0 (if w (1+ w) 0)))))

  (defun eg-class-const (c)
    (let ((k (egc-konst c))) (if (= k 0) nil (eg-leaf-value (1- k)))))

  (defun eval-fold (op vals)
    (cond ((and (eq op 'ash) (> (abs (second vals)) 1024)) (throw 'fold nil))
          ;; a width out of range: not folded (a wrap of 2^64 bits would not end)
          ((and (member (symbol-name op) *foldable-core* :test #'string=) (not (<= 1 (first vals) 1024)))
           (throw 'fold nil))
          ((macro-function op) (eval (cons op vals)))
          (t (apply (symbol-function op) vals))))

  (defun eg-tell-fold (n)
    "node N's operands are constants: its value, when it folds to an integer"
    (let ((v (catch 'fold (eval-fold (eg-op-sym (egc-node-op n))
                                     (loop for i below (egc-node-len n) collect (eg-class-const (egc-node-arg n i)))))))
      (when (integerp v)
        (egc-tell-const (eg-leaf v) (eg-clamp v) (integer-length v)))))

  (defun eg-hook-term (i) (aref (first *eg-matching*) i))

  (defun eg-binding-alist (b vars)
    "the store's binding B as an alist, the variable of slot I being (nth I VARS): a class, or
     (:term x) where the unify hook bound a term"
    (loop for x = b then (egc-binding-rest x) until (= x 0)
          collect (let ((v (egc-binding-value x)))
                    (cons (nth (egc-binding-slot x) vars)
                          (if (< v +eg-term+) v (list :term (eg-hook-term (- v +eg-term+))))))))

  (defun eg-tell-hook (g)
    "the unify hook on pattern EGC-ASK-X against the term of class EGC-ASK-CLASS, the binding's
     classes as their terms: the first variable it binds that the binding has not, or nothing"
    (let* ((pv (or (gethash (egc-ask-x) (egx-forms *eg-compiled*))
                   (error "e-graph: the store asked the unify hook about pattern ~D, which no tile has" (egc-ask-x))))
           (vars (cdr pv))
           (tb (mapcar (lambda (x) (cons (car x) (if (integerp (cdr x)) (%eg-term g (cdr x)) (second (cdr x)))))
                       (eg-binding-alist (egc-ask-binding) vars)))
           (h (funcall *unify-hook* (car pv) (%eg-term g (egc-ask-class)) vars tb))
           (new (and (not (member h '(:none :fail))) (find-if-not (lambda (x) (assoc (car x) tb)) h))))
      (if new
          (let ((slot (position (car new) vars)) (terms (first *eg-matching*)))
            (unless slot
              (error "e-graph: the unify hook bound ~S, which is not one of the tile's variables ~S" (car new) vars))
            (when (>= (second *eg-matching*) (length terms))
              (let ((more (make-array (* 2 (length terms)))))
                (replace more terms)
                (setf (first *eg-matching*) more terms more)))
            (setf (aref terms (second *eg-matching*)) (cdr new))
            (egc-tell-hook slot (+ +eg-term+ (second *eg-matching*)))
            (incf (second *eg-matching*)))
          (egc-tell-hook +eg-unbound+ 0))))

  (defun eg-answer (g status)
    "answer the store's questions until the job that asked is done"
    (loop
      (cond ((= status +eg-done+) (return))
            ((= status +eg-ask-leaf+) (eg-tell-leaf g (egc-ask-x)))
            ((= status +eg-ask-fold+) (eg-tell-fold (egc-ask-x)))
            ((and (= status +eg-ask-hook+) *eg-matching*) (eg-tell-hook g))
            (t (eg-broken status)))
      (setq status (egc-run))))

  ;; ---- reading the graph ------------------------------------------------------

  (defun eg-find (g c) (eg-check g) (egc-find c))

  (defun %eg-classes ()
    (loop for i below (egc-all-classes) collect (egc-found i)))

  (defun eg-classes (g)
    "the root classes, the newest first"
    (eg-check g)
    (%eg-classes))

  (defun eg-node-ids (c)
    "the nodes of C's class, a list of their numbers (a copy: the store's lists change in place)"
    (loop for k = (egc-nodes c) then (egc-cdr k) until (= k 0) collect (egc-car k)))

  (defun eg-node-form (n)
    "node N as (op class...), or (:leaf . x)"
    (if (= (egc-node-op n) 0)
        (cons :leaf (eg-leaf-value (egc-node-arg n 0)))
        (cons (eg-op-sym (egc-node-op n)) (loop for i below (egc-node-len n) collect (egc-node-arg n i)))))

  (defun %eg-class-nodes (c) (mapcar #'eg-node-form (eg-node-ids c)))
  (defun eg-class-nodes (g c) (eg-check g) (%eg-class-nodes c))

  (defun eg-const (g c)
    (eg-check g)
    (let ((k (egc-konst c))) (if (= k 0) (values nil nil) (values (eg-leaf-value (1- k)) t))))

  (defun %eg-static-p (c) (/= (egc-static c) 0))
  (defun eg-static-p (g c) (eg-check g) (if (%eg-static-p c) (values t t) (values nil nil)))

  (defun eg-uwidth (g c)
    (eg-check g)
    (let ((w (egc-width c))) (if (= w 0) (values nil nil) (values (1- w) t))))

  (defun eg-op-classes (g op)
    "the root classes with a node of operation OP"
    (eg-check g)
    (if (gethash op *eg-op-ids*)
        (loop for i below (egc-op-classes (eg-op op)) collect (egc-found i))
        nil))

  (defun eg-stats (g) (eg-check g) (list (egc-all-classes) (egc-count)))

  ;; ---- terms ----------------------------------------------------------------------

  (defun eg-snapshot (g c)
    "class C's smallest term as the last rebuild found it (C as it was then, merged since or not)"
    (multiple-value-bind (term found) (gethash c (eg-terms g))
      (if found
          term
          (let ((n (1- (egc-best-of c))))
            (when (< n 0) (error "e-graph: class ~D has no term from the last rebuild" c))
            (setf (gethash c (eg-terms g))
                  (if (= (egc-node-op n) 0)
                      (eg-leaf-value (egc-node-arg n 0))
                      (cons (eg-op-sym (egc-node-op n))
                            (loop for i below (egc-node-len n) collect (eg-snapshot g (egc-node-arg n i))))))))))

  (defun %eg-term (g c)
    (let ((r (egc-find c)))
      (if (/= (egc-best r) 0)
          (eg-snapshot g r)
          (let ((n (egc-car (egc-nodes r))))
            (if (= (egc-node-op n) 0)
                (eg-leaf-value (egc-node-arg n 0))
                (cons (eg-op-sym (egc-node-op n))
                      (loop for i below (egc-node-len n) collect (%eg-term g (egc-node-arg n i)))))))))

  (defun eg-term (g c)
    "the smallest term of class C (a static class's from static nodes only, so that it is computed
     when an instruction is translated), as the last rebuild found it; a class added since: its
     first node's"
    (eg-check g)
    (%eg-term g c))

  ;; ---- adding and merging -------------------------------------------------------------

  (defun eg-emit-term (x)
    "the instructions that leave term X's class on the store's stack; (:class c) in X is class c"
    (cond ((and (consp x) (eq (car x) :class)) (egc-instruction +ins-class+ (second x) 0))
          ((or (atom x) (keywordp (car x)) (eq (car x) 'quote) (not (symbolp (car x))))
           (egc-instruction +ins-leaf+ (eg-leaf x) 0))
          (t (dolist (y (cdr x)) (eg-emit-term y))
             (egc-instruction +ins-node+ (eg-op (car x)) (length (cdr x))))))

  (defun %eg-add (g x)
    (let ((from (egc-program)))
      (eg-emit-term x)
      (eg-ok)
      (eg-answer g (egc-add from))
      (egc-result)))

  (defun eg-add (g x)
    "the class of term X; (:class c) in X is class c"
    (eg-check g)
    (%eg-add g x))

  (defun %eg-union (a b)
    (let ((r (egc-union a b)))
      (when (= r 2) (eg-ok))
      (= r 1)))

  (defun eg-union (g a b)
    "merge the classes of A and B; -> t when they were apart"
    (eg-check g)
    (%eg-union a b))

  (defun %eg-rebuild (g)
    (eg-answer g (egc-rebuild))
    (clrhash (eg-terms g)))

  (defun eg-rebuild (g)
    "close the classes under congruence, repairing the users of the classes
     merged since the last rebuild (egg's rebuild); then each class's
     smallest term"
    (eg-check g)
    (%eg-rebuild g)
    g)

  ;; ---- matching -------------------------------------------------------------------

  (defun eg-pattern-kids (pat vars &optional (child #'eg-pattern))
    "the pattern nodes of PAT's operands, made (an operation's; nil for any other pattern)"
    (if (or (member pat vars) (atom pat) (keywordp (car pat)) (not (symbolp (car pat))))
        nil
        (mapcar (lambda (p) (funcall child p vars)) (cdr pat))))

  (defun eg-pattern-node (pat vars kids)
    "PAT's own pattern node, its operands' nodes KIDS made: a variable (its place in VARS), an
     integer (a class whose constant it is), a leaf, an operation, or what heads no node"
    (cond ((member pat vars) (egc-pattern +pat-var+ (position pat vars) 0))
          ((integerp pat) (egc-pattern +pat-int+ (eg-leaf pat) 0))
          ((or (atom pat) (keywordp (car pat))) (egc-pattern +pat-leaf+ (eg-leaf pat) 0))
          (t (let ((p (if (symbolp (car pat))
                          (egc-pattern +pat-op+ (eg-op (car pat)) (length kids))
                          (egc-pattern +pat-never+ 0 0))))
               (loop for k in kids for i from 0 do (egc-pattern-kid p i k))
               (setf (gethash p (egx-forms *eg-compiled*)) (cons pat vars))
               p))))

  (defun eg-pattern (pat vars)
    "PAT, over the variables VARS, as the store's pattern"
    (eg-pattern-node pat vars (eg-pattern-kids pat vars)))

  (defun eg-hits (g first len c vars-of)
    "the patterns FIRST .. FIRST + LEN - 1 matched against class C (with the unify hook when there is
     one): for each that matches, its place and its bindings (alists, VARS-OF of its place giving
     the variables)"
    (when *eg-matching*
      (error "e-graph: a match started while another runs (the unify hook matching on the e-graph?)"))
    (let ((*eg-matching* (list (make-array 16) 0)))
      (eg-answer g (egc-match first len c (if *unify-hook* 1 0)))
      (loop for i below (egc-hits)
            collect (let ((at (egc-hit-pattern i)))
                      (cons at (let ((vars (funcall vars-of at)))
                                 (loop for l = (egc-hit-list i) then (egc-list-rest l) until (= l 0)
                                       collect (eg-binding-alist (egc-list-binding l) vars))))))))

  (defun eg-matches (g pat c vars hook)
    (let* ((key (cons pat vars))
           (p (or (gethash key (egx-matches *eg-compiled*))
                  (setf (gethash key (egx-matches *eg-compiled*)) (eg-pattern pat vars)))))
      (eg-ok)
      (let ((*unify-hook* (and hook *unify-hook*)))
        (cdr (first (eg-hits g p 1 c (lambda (at) (declare (ignore at)) vars)))))))

  (defun ematch (g pat c vars)
    "bindings (alists var -> class) under which PAT matches class C"
    (eg-check g)
    (eg-matches g pat c vars nil))

  (defun tmatch (g pat c vars)
    "as EMATCH, a variable bound to a class or to (:term x); a view of a
     variable that does not match as written is the unify hook's (an
     immediate's view, read on the class's static term)"
    (eg-check g)
    (eg-matches g pat c vars t))

  ;; ---- saturation -------------------------------------------------------------------

  (defun instantiate (rhs b)
    "RHS with each variable as its class"
    (cond ((assoc rhs b) (list :class (cdr (assoc rhs b))))
          ((atom rhs) rhs)
          ((eq (car rhs) 'quote) rhs)
          (t (cons (car rhs) (mapcar (lambda (x) (instantiate x b)) (cdr rhs))))))

  (defvar *eg-match-uwidths* nil
    "while EG-MATCH-AXIOM tests a match: each variable's unsigned width (its constant's, or its class's
     bound), nil where not known")

  (defun rewrite-axiom-when (vars widths)
    "the WHEN of a DEFREWRITE with WIDTHS ((var w) ...), as an axiom: in a match, the widths of the
     classes bound (*EG-MATCH-UWIDTHS*) prove them; outside a match (tests/isel/egraph.lisp's
     instances: constants only), t, the prover reading WIDTHS itself (REWRITE-AXIOM-WIDTHS)"
    (lambda (&rest consts)
      (or (null *eg-match-uwidths*)
          (rewrite-widths-hold-p widths
                                 (lambda (v) (nth (position v vars) consts))
                                 (lambda (v) (nth (position v vars) *eg-match-uwidths*))))))

  (defun rewrite-axioms ()
    "the DEFREWRITE identities of tile.lisp, as axioms (left to right); one with :widths applied where
     the classes' widths prove them"
    (mapcar (lambda (r) (list (first r) (second r) (third r) (fourth r)
                              (and (fifth r) (rewrite-axiom-when (second r) (fifth r)))))
            *rewrites*))

  (defun rewrite-axiom-widths (ax)
    "the :widths ((var w) ...) of axiom AX when it is a DEFREWRITE's"
    (fifth (find (first ax) *rewrites* :key #'first)))

  (defvar *eg-matches* 300 "matches of one axiom applied per round (ucas egraph.c's EG_MATCHES)")

  (defun eg-bound-vars (pat vars)
    "the variables of VARS a match of PAT binds"
    (cond ((member pat vars) (list pat))
          ((or (atom pat) (keywordp (car pat)) (not (symbolp (car pat)))) nil)
          (t (mapcan (lambda (p) (eg-bound-vars p vars)) (cdr pat)))))

  (defun eg-mentions-p (x vars)
    "does INSTANTIATE put a class of VARS in X"
    (cond ((member x vars) t)
          ((or (atom x) (eq (car x) 'quote)) nil)
          (t (some (lambda (y) (eg-mentions-p y vars)) (cdr x)))))

  (defun eg-program-p (rhs bound)
    "can RHS be a program run on the classes of the variables BOUND: none of them inside a form
     that is added as a leaf"
    (cond ((or (member rhs bound) (atom rhs) (eq (car rhs) 'quote)) t)
          ((or (keywordp (car rhs)) (not (symbolp (car rhs)))) (not (eg-mentions-p rhs bound)))
          (t (every (lambda (x) (eg-program-p x bound)) (cdr rhs)))))

  (defun eg-emit-rhs (rhs vars bound)
    "RHS's instructions, a variable of BOUND being its slot (its place in VARS)"
    (cond ((member rhs bound) (egc-instruction +ins-var+ (position rhs vars) 0))
          ((or (atom rhs) (keywordp (car rhs)) (eq (car rhs) 'quote) (not (symbolp (car rhs))))
           (egc-instruction +ins-leaf+ (eg-leaf rhs) 0))
          (t (dolist (y (cdr rhs)) (eg-emit-rhs y vars bound))
             (egc-instruction +ins-node+ (eg-op (car rhs)) (length (cdr rhs))))))

  (defun eg-axiom (ax)
    "axiom AX compiled: (pattern from to program-p), its right side the program FROM .. TO when
     PROGRAM-P, else instantiated by the Lisp at each match"
    (destructuring-bind (name vars lhs rhs when) ax
      (declare (ignore name when))
      (let ((key (list vars lhs rhs)))
        (or (gethash key (egx-axioms *eg-compiled*))
            (setf (gethash key (egx-axioms *eg-compiled*))
                  (let* ((p (eg-pattern lhs vars)) (bound (eg-bound-vars lhs vars)) (from (egc-program)))
                    (if (eg-program-p rhs bound)
                        (progn (eg-emit-rhs rhs vars bound) (eg-ok) (list p from (egc-program) t))
                        (progn (eg-ok) (list p from from nil)))))))))

  (defun eg-bound-uwidths (g b vars)
    "the unsigned width of each of VARS in binding B: a constant's length, a class's bound, else nil
     (a term the unify hook bound, a negative constant)"
    (let ((alist (eg-binding-alist b vars)))
      (loop for v in vars
            for x = (cdr (assoc v alist))
            collect (and (integerp x)
                         (let ((k (eg-const g x)))
                           (cond ((and (integerp k) (>= k 0)) (integer-length k))
                                 ((integerp k) nil)
                                 (t (eg-uwidth g x))))))))

  (defun eg-bound-const (slot b)
    (let ((k (egc-bound-konst slot b))) (if (= k 0) nil (eg-leaf-value (1- k)))))

  (defun eg-match-axiom (g ax cx)
    "a round's matches of axiom AX (compiled CX): each to merge with its right side"
    (destructuring-bind (name vars lhs rhs when) ax
      (declare (ignore name lhs))
      (destructuring-bind (p from to program-p) cx
        (if (and program-p (null when))
            (egc-match-axiom p from to (length vars) *eg-matches*)
            (let ((n 0) (classes (loop for i below (egc-candidates p) collect (egc-found i))))
              (dolist (c classes)
                (when (< n *eg-matches*)
                  (eg-answer g (egc-match p 1 c 0))
                  (when (> (egc-hits) 0)
                    (loop for l = (egc-hit-list 0) then (egc-list-rest l)
                          until (or (= l 0) (>= n *eg-matches*))
                          do (let ((b (egc-list-binding l)))
                               (when (or (null when)
                                         (let ((*eg-match-uwidths* (eg-bound-uwidths g b vars)))
                                           (apply when (loop for i below (length vars) collect (eg-bound-const i b)))))
                                 (incf n)
                                 (if program-p
                                     (egc-todo-match c from to (length vars) l)
                                     (let ((at (egc-program)))
                                       (eg-emit-term (instantiate rhs (eg-binding-alist b vars)))
                                       (egc-todo-term c at)))))))))))
        (eg-ok))))

  (defun eg-saturate (g &key (rounds 5) (limit 1500) (axioms (append *axioms* (rewrite-axioms))))
    "apply AXIOMS to every match until nothing changes, ROUNDS pass or the
     graph has LIMIT nodes; -> the number of rounds run"
    (eg-check g)
    ;; compiled before the first round: a round drops the instructions made in it
    (let ((compiled (mapcar #'eg-axiom axioms)))
      (%eg-rebuild g)
      (dotimes (round rounds rounds)
        (egc-round)
        (loop for ax in axioms for cx in compiled do (eg-match-axiom g ax cx))
        ;; (wrap w c) is c when c fits w bits; a constant class has its leaf
        (egc-todo-wraps)
        (egc-todo-consts)
        (eg-ok)
        (eg-answer g (egc-apply limit))
        (let ((changed (= (egc-changed) 1)))
          (%eg-rebuild g)
          (unless changed (return (1+ round)))))))

  ;; ---- seeding: the pair's spellings ---------------------------------------------------

  (defun eg-seed (g kind &key (passes 3))
    "add the pair's other spellings of each node (*ALTERNATIVES*, the
     rewrites with explicit conditions, SIMP's normal form) to its class:
     recognisers seed the graph, the tiling chooses. Nodes the seeding adds
     are seeded in the next pass, up to PASSES"
    (eg-check g)
    (let ((done (make-hash-table)))
      (dotimes (pass passes)
        (let ((new nil))
          (dolist (c (%eg-classes))
            (dolist (n (eg-node-ids c))
              (unless (or (= (egc-node-op n) 0) (gethash n done))
                (setf (gethash n done) t)
                (let ((term (cons (eg-op-sym (egc-node-op n))
                                  (loop for i below (egc-node-len n) collect (%eg-term g (egc-node-arg n i))))))
                  (dolist (r (append (list (simp term))
                                     (and *alternatives* (funcall *alternatives* term kind))
                                     (mapcar (lambda (r) (simp (explicit-conditions r))) (rewrites-of term))))
                    (unless (equal r term)
                      (when (%eg-union c (%eg-add g r)) (setq new t))))))))
          (%eg-rebuild g)
          (unless new (return g))))
      g))

  ;; ---- tiling over classes ----------------------------------------------------------------

  (defun eg-tile-set (tiles)
    "the groups compiled for tile set TILES ((op . kind) -> group): kept for the last few sets, a set
     EQUAL to one kept being that one"
    (let ((sets (egx-tile-sets *eg-compiled*)))
      (let ((hit (or (assoc tiles sets :test #'eq) (assoc tiles sets :test #'equal))))
        (if hit
            (progn (setf (car hit) tiles
                         (egx-tile-sets *eg-compiled*) (cons hit (remove hit sets :test #'eq)))
                   (cdr hit))
            (let ((new (cons tiles (make-hash-table :test 'equal))))
              (setf (egx-tile-sets *eg-compiled*) (cons new (subseq sets 0 (min (length sets) 7))))
              (cdr new))))))

  (defun eg-tile-batch (tiles limit)
    "Compile a prefix of TILES. Share equal operands with the same variable slots, but give
     each tile its own root in order. Charge both arrays before writing either one."
    (let ((memo (make-hash-table :test 'equal)) (roots nil) (rest tiles) (count 0)
          (nodes (egc-patterns)) (edges (egc-kids)) (limit (min limit +eg-patterns+)))
      (labels ((reserve (kids)
                 (incf nodes)
                 (incf edges (length kids))
                 (when (or (> nodes limit) (> edges limit)) (throw 'batch-full nil)))
               (child (pat vars)
                 (let ((key (cons pat vars)))
                   (or (gethash key memo)
                       (let ((kids (eg-pattern-kids pat vars #'child)))
                         (reserve kids)
                         (setf (gethash key memo) (eg-pattern-node pat vars kids)))))))
        (catch 'batch-full
          ;; Each root can also contribute one entry to the hit array.
          (loop while (and rest (< count +eg-stack+))
                do (let* ((tl (car rest))
                          (kids (eg-pattern-kids (getf tl :body) (getf tl :params) #'child)))
                     (reserve kids)
                     (incf count)
                     (push kids roots)
                     (pop rest)))))
      (let ((first (egc-patterns)) (batch (make-array count)))
        (loop for tl in tiles for kids in (nreverse roots) for i from 0
              do (setf (svref batch i) tl)
                 (eg-pattern-node (getf tl :body) (getf tl :params) kids))
        (eg-ok)
        (values first batch rest))))

  (defun eg-batch-hits (g c first tiles)
    "Materialise the tiles and bindings before a new batch can reuse the pattern numbers."
    (loop for hit in (eg-hits g first (length tiles) c (lambda (i) (getf (svref tiles i) :params)))
          collect (cons (svref tiles (car hit)) (cdr hit))))

  (defun eg-tile-hits (g c op kind &optional (limit +eg-patterns+))
    "Match a group in tile order. Cache only a complete group in one store."
    (let* ((tiles (funcall *tile-source*)) (key (cons op kind)) (groups (eg-tile-set tiles)))
      (multiple-value-bind (group found) (gethash key groups)
        (when found
          (return-from eg-tile-hits (and group (eg-batch-hits g c (first group) (second group))))))
      (let* ((these (remove-if-not (lambda (tl) (let ((b (getf tl :body)))
                                                  (and (consp b) (eq (car b) op)
                                                       (equal (getf tl :rkind) kind))))
                                   tiles))
             (pending these) (hits nil) (used (egc-patterns)))
        (unless these (setf (gethash key groups) nil))
        (loop while pending
              do (multiple-value-bind (first batch rest) (eg-tile-batch pending limit)
                   (when (and rest (eq pending these) (> used 0))
                     ;; Try the whole group in a fresh store before splitting it.
                     (eg-forget)
                     (setq groups (eg-tile-set tiles))
                     (multiple-value-setq (first batch rest) (eg-tile-batch pending limit)))
                   (when (eq pending rest)
                     (error "e-graph: one tile exceeds the pattern store: ~S" (getf (car pending) :op)))
                   (when (and (eq pending these) (null rest))
                     (setf (gethash key groups) (list first batch)))
                   (push (eg-batch-hits g c first batch) hits)
                   (when (or rest (not (eq pending these))) (eg-forget))
                   (setq pending rest)))
        (loop for batch in (nreverse hits) nconc batch))))

  (defun eg-cover (g c kind memo)
    "-> cost and plan of the cheapest cover of class C as an operand of
     KIND: over every member of the class, the tiles whose body matches it,
     with the hooks of COVER (tile.lisp). Plans as COVER's"
    (eg-check g)
    (%eg-cover g c kind memo))

  (defun %eg-cover (g c kind memo)
    (let* ((c (egc-find c)) (key (list c kind)))
      (multiple-value-bind (hit found) (gethash key memo)
        (when found (return-from %eg-cover (values (car hit) (cdr hit)))))
      (setf (gethash key memo) (cons nil nil)) ; cycle guard
      (let ((best nil) (best-plan nil) (term (%eg-term g c)) (nodes (%eg-class-nodes c)))
        ;; leaves: the class's static term, or a leaf member
        (dolist (x (cons term (loop for n in nodes when (eq (car n) :leaf) collect (cdr n))))
          (when (funcall *leaf-p* x kind nil)
            (let* ((lp (list :leaf x))
                   (lc (if *plan-cost*
                           (funcall *plan-cost* lp kind)
                           (if *leaf-cost* (funcall *leaf-cost* x kind) 0))))
              (when (or (null best) (< lc best)) (setq best lc best-plan lp)))))
        (when (and (consp kind) (null best))
          (return-from %eg-cover (values nil nil)))
        ;; a choice made when the instruction is translated
        (when (null best)
          (dolist (n nodes)
            (when (and (eq (car n) 'if) (= (length n) 4) (%eg-static-p (second n)))
              (multiple-value-bind (ca pa) (%eg-cover g (third n) kind memo)
                (multiple-value-bind (cb pb) (%eg-cover g (fourth n) kind memo)
                  (let ((cost (and (or ca cb) (max (or ca 0) (or cb 0)))))
                    (when (and cost (or (null best) (< cost best)))
                      (setq best cost best-plan (list :static (%eg-term g (second n)) pa pb)))))))))
        (unless (eql best 0)
          (dolist (op (remove-duplicates (mapcar #'car nodes)))
            (dolist (hit (let ((*unify-expr* term)) (eg-tile-hits g c op kind)))
              (let* ((tile (car hit))
                     (tc (funcall *tile-cost* (getf tile :op) (getf tile :rkind))))
                (when (or *plan-cost* (null best) (< tc best))
                  (dolist (b (cdr hit))
                    (let ((total tc) (plans nil) (ok t))
                      (loop for p in (getf tile :params) for k in (getf tile :okinds)
                            while (and ok (or *plan-cost* (null best) (< total best)))
                            do (let* ((x (cdr (assoc p b)))
                                      (sub (cond ((null x) nil) ((integerp x) (%eg-term g x)) (t (second x))))
                                      (target (and x (if *bind-target* (funcall *bind-target* tile p k sub) sub))))
                                 (if (or (null x) (eq target :reject))
                                     (setq ok nil)
                                     (multiple-value-bind (cost plan)
                                         (if (and (integerp x) (equal target sub))
                                             (%eg-cover g x k memo)
                                             (%eg-cover g (%eg-add g target) k memo))
                                       (if cost (progn (incf total cost) (push plan plans)) (setq ok nil))))))
                      (when ok
                        (let* ((cand (list* :op (getf tile :op) kind (getf tile :okinds) (nreverse plans)))
                               (cost (if *plan-cost* (funcall *plan-cost* cand kind) total)))
                          (when (or (null best) (< cost best))
                            (setq best cost best-plan cand)))))))))))
        (setf (gethash key memo) (cons best best-plan))
        (values best best-plan)))))

;;; ---- the core algebra ------------------------------------------------------------
;;; Ring and lattice laws of the core primitives; WRAP and SEXT absorption.
;;; Commutativity is written for two operands: guest n-ary sums are split
;;; first (+-split). Distributing a wrap over the logic operations is one
;;; way only (both ways cycle).

(defaxiom +-comm (a b) (+ a b) (+ b a))
(defaxiom *-comm (a b) (* a b) (* b a))
(defaxiom and-comm (a b) (logand a b) (logand b a))
(defaxiom or-comm (a b) (logior a b) (logior b a))
(defaxiom xor-comm (a b) (logxor a b) (logxor b a))
(defaxiom +-split (a b c) (+ a b c) (+ (+ a b) c) :both t)
(defaxiom and-split (a b c) (logand a b c) (logand (logand a b) c) :both t)
(defaxiom or-split (a b c) (logior a b c) (logior (logior a b) c) :both t)
;; four operands: the first three as one (a field of three bits and a fourth, PowerPC's CR)
(defaxiom or-split-4 (a b c d) (logior a b c d) (logior (logior a b c) d))
(defaxiom +-assoc (a b c) (+ (+ a b) c) (+ a (+ b c)) :both t)
(defaxiom and-assoc (a b c) (logand (logand a b) c) (logand a (logand b c)) :both t)
(defaxiom or-assoc (a b c) (logior (logior a b) c) (logior a (logior b c)) :both t)
(defaxiom sub-is-add-neg (a b) (- a b) (+ a (- b)) :both t)
(defaxiom not-is-neg-minus-1 (a) (lognot a) (- (- a) 1))
(defaxiom neg-neg (a) (- (- a)) a)
(defaxiom de-morgan-and (a b) (lognot (logand a b)) (logior (lognot a) (lognot b)) :both t)
(defaxiom de-morgan-or (a b) (lognot (logior a b)) (logand (lognot a) (lognot b)) :both t)
(defaxiom not-not (a) (lognot (lognot a)) a)
(defaxiom and-or-distrib (a b m) (logand (logior a b) m) (logior (logand a m) (logand b m)) :both t)
(defaxiom shl-is-mul (x k) (ash x k) (* x (ash 1 k)) :when (and k (<= 0 k 63)))
(defaxiom shl-shl (x a b) (ash (ash x a) b) (ash x (+ a b)) :when (and a b (>= a 0) (>= b 0)))
;; under (wrap w ...), a wider wrap of an operand changes nothing
(defaxiom wrap-wrap (w v x) (wrap w (wrap v x)) (wrap w x) :when (and w v (<= w v)))
(defaxiom wrap-narrow (w v x) (wrap w (wrap v x)) (wrap v x) :when (and w v (< v w)))
(defaxiom wrap-+-l (w v a b) (wrap w (+ (wrap v a) b)) (wrap w (+ a b)) :when (and w v (<= w v)))
(defaxiom wrap---l (w v a b) (wrap w (- (wrap v a) b)) (wrap w (- a b)) :when (and w v (<= w v)))
(defaxiom wrap---r (w v a b) (wrap w (- a (wrap v b))) (wrap w (- a b)) :when (and w v (<= w v)))
(defaxiom wrap-*-l (w v a b) (wrap w (* (wrap v a) b)) (wrap w (* a b)) :when (and w v (<= w v)))
(defaxiom wrap-and-l (w v a b) (wrap w (logand (wrap v a) b)) (wrap w (logand a b)) :when (and w v (<= w v)))
(defaxiom wrap-or-l (w v a b) (wrap w (logior (wrap v a) b)) (wrap w (logior a b)) :when (and w v (<= w v)))
(defaxiom wrap-xor-l (w v a b) (wrap w (logxor (wrap v a) b)) (wrap w (logxor a b)) :when (and w v (<= w v)))
(defaxiom wrap-not (w v a) (wrap w (lognot (wrap v a))) (wrap w (lognot a)) :when (and w v (<= w v)))
(defaxiom wrap-neg (w v a) (wrap w (- (wrap v a))) (wrap w (- a)) :when (and w v (<= w v)))
(defaxiom wrap-sext (w v a) (wrap w (sext v a)) (wrap w a) :when (and w v (<= w v)))
(defaxiom wrap-shl (w v x k) (wrap w (ash (wrap v x) k)) (wrap w (ash x k)) :when (and w v k (>= k 0) (<= w (+ v k))))
(defaxiom sext-wrap (n m x) (sext n (wrap m x)) (sext n x) :when (and n m (<= n m)))
(defaxiom sext-sext (n m x) (sext n (sext m x)) (sext n x) :when (and n m (<= n m)))
(defaxiom wrap-and (w a b) (wrap w (logand a b)) (logand (wrap w a) (wrap w b)))
(defaxiom wrap-or (w a b) (wrap w (logior a b)) (logior (wrap w a) (wrap w b)))

;;; ---- macro rewrites: several operations and one -----------------------------------
;;; A description writes an operation as one core form or as the operations it is made
;;; of, and a host's tile may be written the other way; these join the two. Each is
;;; proved by tests/isel/egraph.lisp as the algebra above is, and a constant operand
;;; (a width, a count) is tested in WHEN, so a static field's value is not assumed.

;; byte swaps: the swap of the low n bits is the top n bits of a wider swap (the bytes
;; above the n bits land below them and are shifted out). A host with no swap of n bits
;; swaps wider and shifts: a big-endian halfword load on x86-64 is MOVZX, BSWAP and a
;; shift, its sign extension one arithmetic shift of the 64-bit swap (SEXT-OF-SHIFT-DOWN)
(defaxiom bswap-as-32 (n x) (bswap n x) (ash (bswap 32 x) (- n 32)) :when (and n (< 0 n 32) (= (mod n 8) 0)))
(defaxiom bswap-as-64 (n x) (bswap n x) (ash (bswap 64 x) (- n 64)) :when (and n (< 0 n 64) (= (mod n 8) 0)))
;; a halfword's swap as the shifts and masks a description with no swap writes
(defaxiom bswap-16-is-shifts (x) (bswap 16 x) (logior (ash (wrap 8 x) 8) (wrap 8 (ash x -8))) :both t)
;; sign extension after a right shift by -k: bits -k to n - k - 1, the top one copied up,
;; are an arithmetic right shift of the sign extension of n - k bits
(defaxiom sext-of-shift-down (n x k) (sext n (ash x k)) (ash (sext (- n k) x) k) :when (and n k (< k 0)))
;; a rotate by a constant as two shifts and their or (x86's RORX is described so, and a
;; description with no rotate writes it so), and back
(defaxiom rotl-is-shifts (w x k) (rotl w x k) (wrap w (logior (ash x k) (ash (wrap w x) (- k w))))
  :when (and w k (< 0 k w)))
(defaxiom shifts-are-rotl (w x k j) (wrap w (logior (ash x k) (ash (wrap w x) j))) (rotl w x k)
  :when (and w k j (< 0 k w) (= (- k j) w)))
;; the larger, the smaller and the magnitude as a compare and a select: guests' MAX, MIN
;; and ABS and the hosts' forms written as a select (x86's PMAXSD, PMINUD), either way
(defaxiom max-is-select (a b) (max a b) (if (> a b) a b) :both t)
(defaxiom min-is-select (a b) (min a b) (if (< a b) a b) :both t)
(defaxiom abs-is-select (a) (abs a) (if (< a 0) (- a) a) :both t)
;; a three-way compare as a one-hot field, less at bit 3, greater at 2 and neither at 1
;; (PowerPC's CR field, of every compare and every record form): exactly one test holds,
;; so the field is 2 + 2 greater + 6 less: two flags, two products and two sums where the
;; field is three flags, three shifts and two ors
(defaxiom three-way-compare-field (a b)
  (logior (ash (b2i (< a b)) 3) (ash (b2i (> a b)) 2) (ash (b2i (not (if (< a b) (< a b) (> a b)))) 1))
  (+ 2 (* 2 (b2i (> a b))) (* 6 (b2i (< a b)))))

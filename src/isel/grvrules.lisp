;;;; grvrules.lisp - build time: grv's node kinds and two-node fusions on a back end's forms, each plan proved by SAT, written as the back end's tables.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Run when the kit is built (cmake/grvplans.lisp through cmake/isplans.cmake), never at run time
;;;; (docs/meta.md, "Build time pays, run time does not"). For a scalar host table (a GPU back end's
;;;; forms as tiles: :i915-scalar, src/isel/i915.lisp from src/isa/i915/eusem.lisp):
;;;;
;;;;   - each base kind of grv.lisp that has a meaning: its plan, matched by opmatch.lisp's OP-MATCH-ON
;;;;     (the cover, or the cheapest single form, proved equal by SAT);
;;;;   - the fusions: every pattern of two base nodes (an outer kind, one operand an inner kind on distinct
;;;;     values, the other operands leaves: two u32 values, two bools, the constant 0) that a form other
;;;;     than the two kinds' own computes for less than the two plans: candidates first filtered by their values on fixed samples (grv-fold for the
;;;;     pattern, the form's body for the form), then proved by SAT (OP-SAT-FIND-TILE). The kinds that are
;;;;     undefined for some operands (shifts, division) are not fused, nor are the forms that are.
;;;;
;;;; grv.lisp's rules (DEFGRV-RULE) are proved here too, once a build (GRV-PROVE-RULES): a rule's kind's
;;;; meaning with the pattern's constants put in is its result where the meaning is defined; a γ's arm
;;;; rules are its meaning (1 the then arm) and checked to name an arm of a constant 0 or 1.
;;;;
;;;; GRV-DUMP-HOST-PLANS writes them as one form the back end loads, (define-grv-host-plans HOST KINDS
;;;; FUSIONS):
;;;;   KINDS    ((kind cost plan) ...), a plan a form (name operand ...), an operand the kind's operand
;;;;            number, (:const n), or a plan in turn;
;;;;   FUSIONS  ((pattern cost plan) ...), a pattern (kind operand ...) whose operands are a leaf's number
;;;;            (in the order the leaves first appear), (:const n), or (kind leaf ...): one inner node.
;;;; The back end turns them into its switch (DEFINE-GRV-HOST-PLANS, its own file): a node's kind picks
;;;; its form; a fusion's root kind, its inner node's kind and its leaves' equalities are fixed tests.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(grv-host-kind-plans grv-host-fusions grv-dump-host-plans grv-prove-rules))

  (defun grv-prove-rules ()
    "every rule of grv.lisp proved (a float model's checked) -> the count proved; a rule that does not hold is
     named in the error. The rules are independent: each is proved in a worker (ctil --workers, docs/ctil.md)"
    (count t (worker-map #'grv-prove-rule (grv-rule-list) :what "grv-prove-rules")))

  (defun grv-prove-rule (r)
    "rule R of grv.lisp proved, or a float model's checked -> t when proved, nil when checked; a rule that does
     not hold is named in the error"
    (destructuring-bind (kind pat res &optional model) r
      (cond
        ;; a rule of a float model is no equality (FP contraction): its kinds checked, not proved
        (model (grv-rule-check-kinds r))
        ;; a rule of nested patterns: the pattern's meaning and the result's, each kind's body put in
        ((or (some #'consp pat) (and (consp res) (eq (car res) :node)))
         (grv-prove-nested-rule r))
        ((and (consp res) (eq (car res) :arm))
          (unless (and (string= kind "gamma") (member (first pat) '(0 1)) (= (second res) (- 1 (first pat))))
            (error "grvrules: the rule ~S is not a γ's arm" r)))
        (t
          (let* ((params (grv-kind-prop kind :params)) (okinds (grv-kind-prop kind :okinds))
                 (rw (op-kind-width (grv-kind-prop kind :type)))
                 (sym-map nil) (subst nil) (fields nil))
            (loop for v in pat for p in params for k in okinds
                  do (cond ((integerp v) (push (cons p v) subst))
                           ((eq v '_) (push (cons p (op-kind-width k)) fields))
                           ((symbolp v)
                            (let ((prev (assoc v sym-map)))
                              (if prev
                                  (push (cons p (cdr prev)) subst)
                                  (progn (push (cons v p) sym-map)
                                         (push (cons p (op-kind-width k)) fields)))))
                           (t (error "grvrules: bad pattern leaf ~S in ~S" v r))))
            (let* ((body (sublis subst (grv-kind-prop kind :body)))
                   (want (if (integerp res)
                             (let ((rp (nth res params)))
                               (or (cdr (assoc rp subst)) rp))
                             (second res))))
              (multiple-value-bind (def assume) (op-strip-undef body)
                (unless (eq (car (op-prove-plan-eq `(wrap ,rw ,def) want fields assume)) :proved)
                  (error "grvrules: the rule ~S does not hold" r)))))))
      ;; a float model's rules are checked, not counted as proved
      (not model)))

  (defun grv-rule-check-kinds (r)
    "rule R's kinds each named once with their operands' count (a rule not proved: a float model's)"
    (labels ((pat (p) (when (consp p)
                        (unless (= (length (rest p)) (length (grv-kind-prop (first p) :params)))
                          (error "grvrules: ~S in the rule ~S: the kind takes ~D operands" p r
                                 (length (grv-kind-prop (first p) :params))))
                        (mapc #'pat (rest p))))
             (res (x) (when (and (consp x) (eq (car x) :node))
                        (unless (= (length (cddr x)) (length (grv-kind-prop (second x) :params)))
                          (error "grvrules: ~S in the rule ~S: the kind takes ~D operands" x r
                                 (length (grv-kind-prop (second x) :params))))
                        (mapc #'res (cddr x)))))
      (pat (cons (first r) (second r)))
      (res (third r))
      t))

  (defun grv-rule-meaning (p leaves)
    "the meaning of a rule's pattern or result P: kinds' bodies with their operands put in; LEAVES the
     symbols of the leaves"
    (cond ((integerp p) p)
          ((symbolp p) (if (member p leaves) p (error "grvrules: no leaf ~S" p)))
          ((eq (car p) :const) (second p))
          ((eq (car p) :node) (grv-rule-meaning (cons (second p) (cddr p)) leaves))
          (t (sublis (mapcar #'cons (grv-kind-prop (first p) :params)
                             (mapcar (lambda (x) (grv-rule-meaning x leaves)) (rest p)))
                     (grv-kind-prop (first p) :body)))))

  (defun grv-prove-nested-rule (r)
    "rule R of nested patterns or a made result: proved equal (leaves' widths from their kinds' :okinds)"
    (grv-rule-check-kinds r)
    (destructuring-bind (kind pat res &optional model) r
      (declare (ignore model))
      (let* ((fields nil) (rw (op-kind-width (grv-kind-prop kind :type))))
        (labels ((walk (p ok)
                   (cond ((eq p '_)
                          (let ((g (gensym "W")))
                            (push (cons g (op-kind-width ok)) fields)
                            g))
                         ((integerp p) p)
                         ((symbolp p)
                          (let ((w (op-kind-width ok)))
                            (unless (assoc p fields) (push (cons p w) fields)))
                          p)
                         ((consp p)
                          (cons (first p)
                                (loop for q in (rest p) for qk in (grv-kind-prop (first p) :okinds)
                                      collect (walk q qk)))))))
          (let* ((wpat (loop for p in pat for ok in (grv-kind-prop kind :okinds) collect (walk p ok)))
                 (leaves (mapcar #'car fields))
                 (lhs (grv-rule-meaning (cons kind wpat) leaves))
                 (rhs (if (integerp res) (grv-rule-meaning (nth res wpat) leaves) (grv-rule-meaning res leaves))))
            (multiple-value-bind (def assume) (op-strip-undef lhs)
              (unless (eq (car (op-prove-plan-eq `(wrap ,rw ,def) `(wrap ,rw ,rhs) fields assume))
                          :proved)
                (error "grvrules: the rule ~S does not hold" r))))))))

  (defun grv-kind-lambda (name)
    "kind NAME's meaning as (lambda params body)"
    `(lambda ,(grv-kind-prop name :params) ,(grv-kind-prop name :body)))

  (defun grv-rule-kinds (&optional wide64)
    "the kinds the fusions are searched among: the ones folded, not the floats (whose plans are proved
     by their bodies' canonical forms only: no SAT of the IEEE primitives), and not 64-bit unless WIDE64"
    (loop for k in (grv-kind-list)
          when (and (getf (rest k) :fold) (getf (rest k) :params) (not (getf (rest k) :float))
                    (or wide64 (not (grv-kind-wide-p k))))
            collect (first k)))

  (defun grv-plan-kinds (&optional wide64)
    "the kinds that have a meaning on their operands, a plan each: the ones folded (64-bit only when WIDE64)"
    (loop for k in (grv-kind-list)
          when (and (getf (rest k) :fold) (getf (rest k) :params)
                    (or wide64 (not (grv-kind-wide-p k))))
            collect (first k)))

  (defun grv-plan-tile (plan tiles)
    "the tile of form PLAN's name"
    (find (first plan) tiles :key (lambda (tl) (getf tl :op)) :test #'equal))

  (defun grv-plan-ok-p (name plan tiles)
    "true when the written PLAN of kind NAME is one form (the back ends write one) of an exact tile, or of
     an approximate one (:approx: gen 9's MATH) for a kind of :approx-ok under the unsafe float model"
    (and (consp plan) (every (lambda (x) (or (not (consp x)) (eq (car x) :const))) (rest plan))
         (let ((tl (grv-plan-tile plan tiles)))
           (or (not (getf tl :approx))
               (and (eq *grv-float-model* :unsafe) (grv-kind-prop name :approx-ok))))))

  (defun grv-kind-undefined-p (name)
    (labels ((has (f) (or (equal f '(undefined-behavior)) (and (consp f) (some #'has f)))))
      (has (grv-kind-prop name :body))))

  (defun grv-plan-written (plan names)
    "a plan of OP-MATCH-ON (:op form rkind okinds sub ...) with its leaves NAMES -> (form operand ...)"
    (if (eq (car plan) :leaf)
        (let ((p (position (second plan) names)))
          (cond (p p) ((integerp (second plan)) (list :const (second plan)))
                (t (error "grvrules: a leaf ~S of no operand" (second plan)))))
        (cons (second plan) (mapcar (lambda (s) (grv-plan-written s names)) (cddddr plan)))))

  ;; A host whose lanes hold a bool as a mask (the host table's :bool-mask: x86's vector compares give 0 or
  ;; ~0, and its blends read a lane's top bit) has no bool kind: a kind is matched as one on u32 lanes, each
  ;; bool operand a mask (assumed 0 or ~0; read as its bit 0) and a bool result made one (-b).
  (defun grv-mask-lambda (name)
    "kind NAME's meaning on masks -> (values lambda okinds rkind)"
    (let* ((params (grv-kind-prop name :params)) (okinds (grv-kind-prop name :okinds))
           (bools (loop for p in params for k in okinds when (eq k :bool) collect p))
           (body (sublis (mapcar (lambda (p) (cons p `(logand ,p 1))) bools) (grv-kind-prop name :body)))
           (body (if (eq (grv-kind-prop name :type) :bool) `(wrap 32 (- 0 ,body)) body))
           (guard (and bools `(and ,@(mapcar (lambda (p) `(or (= ,p 0) (= ,p #xFFFFFFFF))) bools)))))
      (multiple-value-bind (def assume) (op-strip-undef body)
        ;; a kind's own undefinedness and the masks' assumption, as one guard
        (let ((g (cond ((and guard assume) `(and ,guard ,assume)) (guard guard) (assume assume) (t nil))))
          (values `(lambda ,params ,(if g `(if (not ,g) (undefined-behavior) ,def) def))
                  (mapcar (constantly :u32) okinds) :u32)))))

  (defun grv-host-kind-plan (name host floats)
    "(cost plan) of kind NAME on HOST, or nil; with FLOATS (a back end of float forms: gen 9's) a plan the
     back end writes (GRV-PLAN-OK-P: one form, an approximate one only where the float model allows)"
    (multiple-value-bind (lam okinds rkind)
        (if (getf host :bool-mask)
            (grv-mask-lambda name)
            (values (grv-kind-lambda name) (grv-kind-prop name :okinds) (grv-kind-prop name :type)))
      ;; a host that flushes f32 denormals: a float kind's meaning as it computes it (src/isel/ir3.lisp)
      (when (and (getf host :flush-meaning) (grv-kind-prop name :float))
        (setq lam (funcall (host-entry host :flush-meaning) lam)))
      (multiple-value-bind (c plan status)
          (if (getf host :spellings)
              (grv-host-cheapest name lam rkind okinds host)
              (op-match-on lam rkind okinds host))
        (when (eq status :proved)
          (let ((w (grv-plan-written plan (grv-kind-prop name :params))))
            (when (or (not floats) (grv-plan-ok-p name w (funcall (host-entry host :tiles))))
              (list c w)))))))

  (defvar *grv-host-expand* nil "GRV-HOST-KIND-PLANS's kinds of no plan that grvexp.lisp expands")
  (defvar *grv-host-none* nil "GRV-HOST-KIND-PLANS's kinds of no plan and no expansion: the back end refuses them")

  (defun grv-host-kind-plans (host &optional floats)
    "((kind cost plan) ...) of every kind with a meaning on HOST; a kind not matched is named in the error,
     or, on a host table with :partial, has no plan (cost and plan nil: the back end refuses a graph of it).
     FLOATS (gen 9's back end): the float kinds too, a kind of no plan an expansion (*GRV-HOST-EXPAND*,
     grvexp.lisp) or none (*GRV-HOST-NONE*: refused at run time); a host of :expand t has its integer kinds of no
     plan expanded too (grvexp.lisp's division, popcnt, clz); under the unsafe float model a kind of
     :contract takes its sibling's plan when that is cheaper"
    (setq *grv-host-expand* nil *grv-host-none* nil)
    (let* ((partial (getf host :partial)) (wide64 (getf host :wide64))
           (names (if floats (grv-plan-kinds wide64) (grv-rule-kinds wide64)))
           ;; each kind's search is independent: one kind an item of the workers (ctil --workers, docs/ctil.md)
           (found (mapcar #'cons names
                          (worker-map (lambda (name) (grv-host-kind-plan name host floats)) names
                                      :what "grv-host-kind-plans")))
           (out nil))
      (dolist (e found (nreverse out))
        (let* ((name (car e)) (p (cdr e))
               (sib (and floats (eq *grv-float-model* :unsafe) (grv-kind-prop name :contract)
                         (cdr (assoc (grv-kind-prop name :contract) found :test #'string=)))))
          (when (and sib (or (null p) (< (first sib) (first p))))
            (setq p sib))
          (cond (p (push (cons name p) out))
                ;; a kind the back end writes itself (:own): no plan, not expanded
                ((member name (getf host :own) :test #'string=) (push (list name nil nil) out))
                ((and (or floats (getf host :expand)) (member name (grv-expansion-kinds) :test #'string=))
                 (push name *grv-host-expand*))
                ((and floats (grv-kind-prop name :float)) (push name *grv-host-none*))
                (partial (push (list name nil nil) out))
                (t (error "grvrules: the kind ~A has no plan on this host" name)))))))

  (defun grv-host-cheapest (name lam rkind okinds host)
    "the cheapest proved plan of kind NAME (its meaning LAM) on a host table with :spellings: the cover of
     the meaning, of each other spelling the table gives (each proved equal to the meaning first, under the
     meaning's definedness), and the cheapest single tile -> (values cost plan :proved), or nil"
    (let* ((params (second lam)) (fields (mapcar (lambda (p k) (cons p (op-kind-width k))) params okinds))
           (best nil) (best-plan nil))
      (multiple-value-bind (def assume) (op-strip-undef (third lam))
        (flet ((try (c plan) (when (and plan (or (null best) (< c best))) (setq best c best-plan plan))))
          (multiple-value-bind (c plan status) (op-match-on lam rkind okinds host)
            (when (eq status :proved) (try c plan)))
          (dolist (sp (funcall (host-entry host :spellings) name))
            (when (eq (car (op-prove-plan-eq def sp fields assume)) :proved)
              (multiple-value-bind (c plan status)
                  (op-match-on `(lambda ,params ,(if assume `(if (not ,assume) (undefined-behavior) ,sp) sp)) rkind okinds host)
                (when (eq status :proved) (try c plan)))))
          (multiple-value-bind (c plan)
              (op-sat-find-tile def rkind params okinds assume (funcall (host-entry host :tiles)) (host-entry host :cost))
            (try c plan))))
      (if best-plan (values best best-plan :proved) (values nil nil :unmatched))))

  ;; ---- the fusions

  (defparameter *grv-fuse-leaves* '((:u32 a b 0) (:bool p q)) "the leaves an operand of each kind may be")

  (defparameter *grv-fuse-samples*
    (let ((vs '(0 1 2 3 7 31 32 #x7FFFFFFF #x80000000 #xFFFFFFFF #xFFFFFFFE #x12345678 #x9ABCDEF0 5 100 #x80000001)))
      (loop for i below 48
            collect (list (nth (mod i 16) vs) (nth (mod (+ (* i 7) 3) 16) vs) (mod i 2) (mod (floor i 2) 2))))
    "(a b p q) values")

  (defun grv-fuse-inner (kind)
    "the inner nodes of result KIND: (name leaf ...) of the kinds fused, their leaves distinct values (an
     inner node of a constant or of one value twice is simplified by the rewrites, not fused)"
    (loop for name in (grv-rule-kinds)
          when (and (eq (grv-kind-prop name :type) kind) (not (grv-kind-undefined-p name)))
            append (remove-if-not (lambda (n) (and (notany #'integerp (rest n))
                                                   (= (length (remove-duplicates (rest n))) (length (rest n)))))
                                  (grv-leaf-tuples (grv-kind-prop name :okinds) (list name)))))

  (defun grv-leaf-tuples (okinds prefix)
    "PREFIX with each choice of leaves for OKINDS"
    (if (null okinds)
        (list prefix)
        (loop for l in (rest (assoc (car okinds) *grv-fuse-leaves*))
              append (grv-leaf-tuples (cdr okinds) (append prefix (list l))))))

  (defun grv-fuse-patterns ()
    "every pattern of an outer kind and one inner node, with at least one leaf that is not a constant"
    (let ((out nil))
      (dolist (name (grv-rule-kinds) (nreverse out))
        (unless (grv-kind-undefined-p name)
          (let ((oks (grv-kind-prop name :okinds)))
            (dotimes (i (length oks))
              (dolist (inner (grv-fuse-inner (nth i oks)))
                (dolist (pat (grv-leaf-tuples (append (subseq oks 0 i) (nthcdr (1+ i) oks)) (list name)))
                  (let ((p (append (subseq pat 0 (1+ i)) (list inner) (nthcdr (1+ i) pat))))
                    (unless (every (lambda (x) (eql x 0)) (grv-pattern-leaves p))
                      (push p out)))))))))))

  (defun grv-pattern-leaves (p)
    "P's leaves in order"
    (loop for x in (rest p) append (if (consp x) (rest x) (list x))))

  (defun grv-pattern-vars (p)
    "P's leaves that are not constants, each once, in the order they first appear"
    (let ((out nil))
      (dolist (x (grv-pattern-leaves p) (nreverse out))
        (when (and (symbolp x) (not (member x out))) (push x out)))))

  (defun grv-pattern-body (p)
    "P's meaning: the kinds' bodies with their operands put in"
    (if (consp p)
        (sublis (mapcar #'cons (grv-kind-prop (first p) :params) (mapcar #'grv-pattern-body (rest p)))
                (grv-kind-prop (first p) :body))
        p))

  (defun grv-pattern-value (p sample)
    "P's value on SAMPLE (a b p q) by grv-fold, or nil where undefined"
    (labels ((v (x) (cond ((consp x)
                           (let* ((ops (mapcar #'v (rest x))))
                             (if (member nil ops)
                                 nil
                                 (let ((r (grv-fold (grv-kind-number (first x)) (or (first ops) 0) (or (second ops) 0)
                                                    (or (third ops) 0))))
                                   (if (= r 0) nil (logand r #xFFFFFFFF))))))
                          ((integerp x) x)
                          (t (nth (position x '(a b p q)) sample)))))
      (v p)))

  (defvar *grv-form-fns* nil "(form . its body as a function), made once a build")

  (defun grv-form-fn (tl)
    "the function of tile TL's form, from its body (a form defined everywhere)"
    (let ((e (assoc (getf tl :op) *grv-form-fns* :test #'equal)))
      (if e
          (cdr e)
          (let ((f (eval `(lambda ,(getf tl :params) (wrap 32 ,(getf tl :body))))))
            (push (cons (getf tl :op) f) *grv-form-fns*)
            f))))

  (defun grv-plan-forms (plan)
    "the forms a written plan uses"
    (if (consp plan) (cons (first plan) (loop for x in (rest plan) when (consp x) append (grv-plan-forms x))) nil))

  (defun grv-fuse-candidates (p tiles own)
    "the tiles whose values agree with P's on every sample, for some order of P's leaves; not the forms
     OWN (the two kinds' own: a pattern one of them computes alone is a rewrite, not a fusion)"
    (let* ((vars (grv-pattern-vars p)) (rkind (grv-kind-prop (first p) :type))
           (vals (mapcar (lambda (s) (grv-pattern-value p s)) *grv-fuse-samples*))
           (oks (mapcar (lambda (x) (if (member x '(p q)) :bool :u32)) vars)))
      (remove-if-not
       (lambda (tl)
         ;; a form undefined for some operands (division) is not a fusion's
         (and (eq (getf tl :rkind) rkind) (= (length (getf tl :params)) (length vars))
              (not (member (getf tl :op) own :test #'equal))
              (null (nth-value 1 (tile-defined-body tl)))
              (some (lambda (order)
                      (let ((f (grv-form-fn tl)))
                        (loop for s in *grv-fuse-samples* for pv in vals
                              always (or (null pv)
                                         (eql pv (apply f (mapcar (lambda (x) (nth (position x '(a b p q)) s)) order)))))))
                    (op-operand-orders vars oks (getf tl :okinds)))))
       tiles)))

  (defun grv-host-fusions (host kind-plans)
    "((pattern cost plan) ...): the two-node patterns one form of HOST computes for less than their kinds'
     plans together, each proved"
    (let* ((tiles (funcall (host-entry host :tiles))) (cost (host-entry host :cost)) (out nil)
           ;; each pattern's search is independent: one pattern an item of the workers (ctil --workers,
           ;; docs/ctil.md); the results kept in the patterns' order
           (found (worker-map (lambda (p) (grv-host-fusion p kind-plans tiles cost)) (grv-fuse-patterns)
                              :what "grv-host-fusions")))
      (dolist (f found (nreverse out))
        ;; (ult a b) and (ult b a) are one pattern of leaves 0 and 1: the first kept
        (when (and f (not (member (first f) out :key #'first :test #'equal)))
          (push f out)))))

  (defun grv-host-fusion (p kind-plans tiles cost)
    "(pattern cost plan) of two-node pattern P when one form of TILES computes it for less than its kinds'
     plans together, proved; else nil"
    (let* ((inner (find-if #'consp (rest p)))
           (po (assoc (first p) kind-plans :test #'string=)) (pin (assoc (first inner) kind-plans :test #'string=))
           (cands (grv-fuse-candidates p tiles (append (grv-plan-forms (third po)) (grv-plan-forms (third pin))))))
      ;; both kinds with a plan (a host without one for a kind, SSE2's lanes for a multiply-high, calls it
      ;; out: no fusion of it)
      (when (and cands (second po) (second pin))
        (let* ((vars (grv-pattern-vars p))
               (oks (mapcar (lambda (x) (if (member x '(p q)) :bool :u32)) vars))
               (sum (+ (second po) (second pin))))
          (multiple-value-bind (c plan)
              (op-sat-find-tile (grv-pattern-body p) (grv-kind-prop (first p) :type) vars oks nil cands cost)
            (when (and plan (< c sum))
              (list (grv-pattern-numbered p vars) c (grv-plan-written plan vars))))))))

  (defun grv-pattern-numbered (p vars)
    "P with each leaf its number in VARS, a constant (:const n)"
    (cons (first p) (mapcar (lambda (x) (cond ((consp x) (grv-pattern-numbered x vars))
                                              ((integerp x) (list :const x))
                                              (t (position x vars))))
                            (rest p))))

  (defun grv-dump-host-plans (name host &optional (macro 'define-grv-host-plans))
    "print (MACRO NAME KINDS FUSIONS) of HOST (MACRO: the back end's); DEFINE-GRV-HOST-PLANS (gen 9's) has
     the float kinds' plans too, then the kinds expanded"
    (let* ((floats (or (eq macro 'define-grv-host-plans) (getf host :floats)))
           (rules (grv-prove-rules)) (kinds (grv-host-kind-plans host floats))
           (fusions (grv-host-fusions host (remove-if (lambda (k) (grv-kind-prop (first k) :float)) kinds)))
           (*print-pretty* nil))
      (format t ";;;; the grv plans of ~(~S~), written by src/isel/grvrules.lisp when the kit is built~%" name)
      (if floats
          (progn
            (format t ";;;; grv.lisp's ~D rules proved; the float model ~(~A~)~%" rules *grv-float-model*)
            (format t ";;;; no plan, refused:~{ ~A~}~%" (reverse *grv-host-none*))
            (format t "(in-package :isel)~%(~(~A~) ~S~%  (~{~S~^~%   ~})~%  (~{~S~^~%   ~})~%  (~{~S~^ ~}))~%"
                    macro name kinds fusions (reverse *grv-host-expand*)))
          (progn
            (format t ";;;; grv.lisp's ~D rules proved~%" rules)
            ;; a host that expands integer kinds (:expand t) has them listed after its fusions
            (if *grv-host-expand*
                (format t "(in-package :isel)~%(~(~A~) ~S~%  (~{~S~^~%   ~})~%  (~{~S~^~%   ~})~%  (~{~S~^ ~}))~%"
                        macro name kinds fusions (reverse *grv-host-expand*))
                (format t "(in-package :isel)~%(~(~A~) ~S~%  (~{~S~^~%   ~})~%  (~{~S~^~%   ~}))~%"
                        macro name kinds fusions)))))))

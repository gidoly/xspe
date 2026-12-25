;;;; rules.lisp - identities of the normalized vocabulary: a table of proved rewrites that the selectors share.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (defidentity NAME VARS PATTERN REPLACEMENT [:when (PREDICATE VAR ...)] [:simp T] [:cover T]): PATTERN,
;;;; over the variables VARS, equals REPLACEMENT with each variable's value put in, for every value of them
;;;; where (PREDICATE value ...) holds (each with no WHEN). Each one is proved (prove-same, for every value of
;;;; 64-bit variables and for both truth values of a test: tests/isel/corerules.lisp). Nothing here names an
;;;; ISA or a host. Two readers:
;;;;
;;;;   :simp t    a normal form: the selectors' simplifier (isel's SIMP) puts each match in the replacement's
;;;;              form (IDENTITY-REWRITE), so a rule must take a form one way only, to one no rule takes back;
;;;;   :cover t   one more form a cover may try (isel's *REWRITES*, IDENTITY-COVER-REWRITES), the
;;;;              expression kept as it was too; such a rule has no WHEN.
;;;;
;;;; The normal forms push a NOT down to the tests (De Morgan, a comparison's flip under it): a guard the
;;;; front writes as "raise unless (and A B C)" (isel's address maps, frontmem.lisp) is then an OR of
;;;; flipped comparisons, as a host's compares and flags cover it, where a NOT of a choice has no form. A
;;;; range of a 64-bit value between two constants is one unsigned compare of the value less the low bound.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defvar *identities* nil
    "((name vars pattern replacement when simp cover widths) ...), in the order DEFIDENTITY gave them")

  (defvar *simp-identities-by-head* (make-hash-table :test 'eq)
    "pattern head symbol -> :simp identities whose pattern starts with that head, in DEFIDENTITY order")

  (defun register-identity (entry)
    (let ((name (first entry)))
      (setq *identities* (append (remove name *identities* :key #'first) (list entry)))
      (clrhash *simp-identities-by-head*)
      (dolist (r *identities*)
        (when (and (sixth r) (consp (third r)))
          (push r (gethash (car (third r)) *simp-identities-by-head*))))
      (maphash (lambda (k v) (setf (gethash k *simp-identities-by-head*) (nreverse v)))
               *simp-identities-by-head*)
      name))

  (defmacro defidentity (name vars pattern replacement &key when simp cover widths)
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (register-identity (list ',name ',vars ',pattern ',replacement ',when ,simp ,cover ',widths))))

  (defun identity-match (pattern x vars b)
    "the bindings B extended so that PATTERN (over VARS) is X, else :fail; a variable met twice binds one value"
    (cond ((eq b :fail) :fail)
          ((member pattern vars)
           (let ((e (assoc pattern b)))
             (cond ((null e) (acons pattern x b))
                   ((equal (cdr e) x) b)
                   (t :fail))))
          ((atom pattern) (if (eql pattern x) b :fail))
          ((atom x) :fail)
          ((/= (length pattern) (length x)) :fail)
          (t (loop for p in pattern for y in x
                   do (setq b (identity-match p y vars b))
                   until (eq b :fail)
                   finally (return b)))))

  (defun identity-apply (rule x)
    "RULE's replacement of X, or nil when its pattern or its WHEN does not hold"
    (destructuring-bind (name vars pattern replacement when &rest more) rule
      (declare (ignore name more))
      (let ((b (if (and (consp x) (listp (cdr (last x)))) (identity-match pattern x vars nil) :fail)))
        (and (not (eq b :fail))
             (or (null when) (apply (car when) (mapcar (lambda (v) (cdr (assoc v b))) (cdr when))))
             (sublis b replacement)))))

  (defvar *identity-rewrite-hooks* nil
    "((name heads fn) ...) of solver rewrite hooks registered by later core modules (dioph, lperm)")

  (defvar *identity-rewrite-hooks-by-head* (make-hash-table :test 'eq)
    "head-symbol -> list of hook fns for O(1) dispatch inside IDENTITY-REWRITE")

  (defvar *dioph-rewrite-fn* nil
    "late-bound solver callback populated by src/core/dioph.lisp for DIOPH-TRY-REWRITE")

  (defvar *lperm-fuse-fn* nil
    "late-bound solver callback populated by src/core/lperm.lisp for LPERM-TRY-FUSE")

  (defvar *non2c-rewrite-fn* nil
    "late-bound solver callback populated by src/core/non2c.lisp for NON2C-TRY-REWRITE")

  (defvar *affine-rewrite-fn* nil
    "late-bound solver callback populated by src/core/affine.lisp for AFFINE-TRY-REWRITE")

  (defvar *gf-rewrite-fn* nil
    "late-bound solver callback populated by src/core/gf.lisp for GF-TRY-REWRITE")

  (defun register-identity-rewrite-hook (name heads fn)
    "register (or replace) rewrite hook NAME dispatched only when (car x) is in HEADS.
     Hooks must be O(1)/bounded-cost, domain-exact, and strictly simplifying."
    (setq *identity-rewrite-hooks*
          (append (remove name *identity-rewrite-hooks* :key #'first)
                  (list (list name heads fn))))
    (clrhash *identity-rewrite-hooks-by-head*)
    (dolist (entry *identity-rewrite-hooks*)
      (destructuring-bind (hname hheads hfn) entry
        (declare (ignore hname))
        (dolist (hd hheads)
          (setf (gethash hd *identity-rewrite-hooks-by-head*)
                (append (gethash hd *identity-rewrite-hooks-by-head*) (list hfn))))))
    name)

  (defun identity-rewrite (x)
    "X in the replacement's form of the first :simp identity or registered core rewrite hook
     that takes it, else nil (only X's own node: the simplifier calls it once X's operands are simplified)"
    (and (consp x)
         (or (loop for r in (gethash (car x) *simp-identities-by-head*)
                   do (let ((y (identity-apply r x))) (when y (return y))))
             (let ((hooks (gethash (car x) *identity-rewrite-hooks-by-head*)))
               (when hooks
                 (loop for fn in hooks
                       do (let ((y (funcall fn x))) (when y (return y)))))))))

  (defun dioph-try-rewrite (expr &key (domain :exact) (bit-lower nil) (dioph-domain nil) (ring nil) width)
    "O(1)/bounded-cost algebraic, IEEE 754 float bit-hack, and Diophantine rational-interpolation
     rewrite entry point backed by src/core/dioph.lisp; returns rewritten IR or nil."
    (and *dioph-rewrite-fn*
         (funcall *dioph-rewrite-fn* expr
                  :domain domain :bit-lower bit-lower
                  :dioph-domain dioph-domain :ring ring :width width)))

  (defun lperm-try-fuse (expr)
    "O(1)/bounded-cost vector shuffle-chain cancellation and fusion entry point backed by
     src/core/lperm.lisp; returns simplified/fused IR or nil."
    (and *lperm-fuse-fn*
         (funcall *lperm-fuse-fn* expr)))

  (defstruct (alg-context (:conc-name alg-ctx-))
    (width nil)
    (num-repr :twos-complement)
    (bias nil)
    (neg-zero-canon nil)
    (carry-mode :wrap)
    (borrow-mode :standard)
    (endian :little)
    (stack-align nil)
    (addr-bits nil)
    (var-bounds nil)
    (var-align nil)
    (gf-deg nil)
    (gf-poly nil)
    (has-clmul nil)
    (os-invariants nil))

  (defun alg-ctx-pow2-log (n)
    "exact log2(N) when N is a positive power of 2, else NIL"
    (when (and (integerp n) (> n 0) (= (logand n (1- n)) 0))
      (loop for k from 0
            for v = n then (ash v -1)
            when (= v 1) return k)))

  (defun alg-ctx-coerce (context)
    "coerce CONTEXT (NIL, ALG-CONTEXT struct, or plist) to an ALG-CONTEXT struct or NIL"
    (cond ((null context) nil)
          ((alg-context-p context) context)
          ((consp context)
           (make-alg-context
            :width (getf context :width)
            :num-repr (getf context :num-repr :twos-complement)
            :bias (getf context :bias)
            :neg-zero-canon (getf context :neg-zero-canon)
            :carry-mode (getf context :carry-mode :wrap)
            :borrow-mode (getf context :borrow-mode :standard)
            :endian (getf context :endian :little)
            :stack-align (getf context :stack-align)
            :addr-bits (getf context :addr-bits)
            :var-bounds (getf context :var-bounds)
            :var-align (getf context :var-align)
            :gf-deg (getf context :gf-deg)
            :gf-poly (getf context :gf-poly)
            :has-clmul (getf context :has-clmul)
            :os-invariants (getf context :os-invariants)))
          (t (error "alg-ctx-coerce: unsupported context ~S" context))))

  (defun derive-alg-context (&key isa abi mem model os-desc overrides)
    "derive an arch-neutral ALG-CONTEXT from live Lisp ISA, register-file, ABI, memory,
     model, and OS descriptors (never hardcoding any ISA, host, or OS name).
     Explicit OVERRIDES plist takes precedence over derived defaults."
    (let ((width nil) (num-repr :twos-complement) (bias nil) (neg-zero-canon nil)
          (carry-mode :wrap) (borrow-mode :standard) (endian :little)
          (stack-align nil) (addr-bits nil) (var-bounds nil) (var-align nil)
          (gf-deg nil) (gf-poly nil) (has-clmul nil) (os-invariants nil))
      ;; 0. Unified ahead-of-time solver context (src/core/context.lisp)
      (when (fboundp 'derive-solver-context)
        (let ((sctx (ignore-errors
                      (funcall 'derive-solver-context
                               :isa isa :abi abi
                               :os (and (consp os-desc) (getf os-desc :os))))))
          (when (consp sctx)
            (when (getf sctx :word-bits) (setq width (getf sctx :word-bits)))
            (when (getf sctx :number-rep) (setq num-repr (getf sctx :number-rep)))
            (when (getf sctx :endian) (setq endian (getf sctx :endian)))
            (when (getf sctx :stack-align) (setq stack-align (getf sctx :stack-align)))
            (when (getf sctx :pointer-bytes) (setq addr-bits (* 8 (getf sctx :pointer-bytes))))
            (when (getf sctx :has-red-zone-p)
              (setq os-invariants (append (list :red-zone (getf sctx :red-zone)) os-invariants))))))
      ;; 1. Derive from ISA and its register-file description if present
      (when (and isa (fboundp 'find-isa))
        (let ((info (ignore-errors (funcall 'find-isa isa))))
          (when info
            (when (fboundp 'isa-endian)
              (let ((e (funcall 'isa-endian info)))
                (when e (setq endian e))))
            (when (fboundp 'isa-width)
              (let ((iw (funcall 'isa-width info)))
                (when (and (integerp iw) (> iw 0)) (setq width iw)))))))
      (when (and isa (fboundp 'find-regs) (fboundp 'regs-files))
        (let ((rfs (ignore-errors (funcall 'regs-files isa))))
          (when rfs
            (let ((gpr (or (find :gpr rfs :key (lambda (f) (and (fboundp 'rf-role) (funcall 'rf-role f))))
                           (first rfs))))
              (when (and gpr (fboundp 'rf-width))
                (let ((rw (funcall 'rf-width gpr)))
                  (when (and (integerp rw) (> rw 0)) (setq width rw))))))))
      ;; 2. Derive from ABI description (word width, stack alignment, pointer width, SP alignment)
      (when (and abi (fboundp 'abi))
        (let ((wb (ignore-errors (funcall 'abi abi :word-bits)))
              (sa (ignore-errors (funcall 'abi abi :align)))
              (sp (ignore-errors (funcall 'abi abi :sp)))
              (ae (ignore-errors (funcall 'abi abi :endian)))
              (rz (ignore-errors (funcall 'abi abi :red-zone))))
          (when (and (integerp wb) (> wb 0) (null width)) (setq width wb))
          (when ae (setq endian ae))
          (when (and (integerp sa) (> sa 0))
            (setq stack-align sa)
            (let ((p2 (alg-ctx-pow2-log sa)))
              (when (and p2 sp)
                (push (cons sp p2) var-align))))
          (when rz (setq os-invariants (append (list :red-zone rz) os-invariants)))))
      (when (and abi (fboundp 'abi-c-model))
        (let ((cm (ignore-errors (funcall 'abi-c-model abi))))
          (when (consp cm)
            (let ((pb (or (getf cm :ptr) (getf cm :pointer))))
              (when (and (integerp pb) (> pb 0))
                (setq addr-bits (* 8 pb)))))))
      (when (and abi (fboundp 'abi-fixed-regs))
        (let ((fr (ignore-errors (funcall 'abi-fixed-regs abi))))
          (when fr (setq os-invariants (append (list :fixed-regs fr) os-invariants)))))
      ;; 3. Derive from memory description if present
      (when (and mem (fboundp 'find-mem))
        (let ((minfo (ignore-errors (funcall 'find-mem mem))))
          (when (consp minfo)
            (when (getf minfo :order) (setq endian (getf minfo :order)))
            (when (getf minfo :addr-bits) (setq addr-bits (getf minfo :addr-bits))))))
      ;; 4. Derive from CPU/host model properties if present
      (when (and model (fboundp 'find-model))
        (let ((mprops (ignore-errors (funcall 'find-model model))))
          (when (consp mprops)
            (when (getf mprops :word-bits) (setq width (getf mprops :word-bits)))
            (when (getf mprops :num-repr) (setq num-repr (getf mprops :num-repr)))
            (when (getf mprops :bias) (setq bias (getf mprops :bias)))
            (when (getf mprops :neg-zero-canon) (setq neg-zero-canon (getf mprops :neg-zero-canon)))
            (when (getf mprops :carry-mode) (setq carry-mode (getf mprops :carry-mode)))
            (when (getf mprops :borrow-mode) (setq borrow-mode (getf mprops :borrow-mode)))
            (when (getf mprops :has-clmul) (setq has-clmul (getf mprops :has-clmul))))))
      ;; 5. Derive from OS descriptor plist if supplied
      (when (consp os-desc)
        (when (getf os-desc :word-bits) (setq width (getf os-desc :word-bits)))
        (when (getf os-desc :ptr-bits) (setq addr-bits (getf os-desc :ptr-bits)))
        (when (getf os-desc :endian) (setq endian (getf os-desc :endian)))
        (when (getf os-desc :stack-align) (setq stack-align (getf os-desc :stack-align)))
        (when (getf os-desc :var-bounds) (setq var-bounds (append (getf os-desc :var-bounds) var-bounds)))
        (when (getf os-desc :var-align) (setq var-align (append (getf os-desc :var-align) var-align)))
        (let ((ps (getf os-desc :page-size)))
          (when (and (integerp ps) (alg-ctx-pow2-log ps))
            (dolist (pv (getf os-desc :page-base-vars))
              (push (cons pv (alg-ctx-pow2-log ps)) var-align))))
        (setq os-invariants (append os-desc os-invariants)))
      ;; 6. Apply explicit caller overrides
      (when (consp overrides)
        (when (member :width overrides) (setq width (getf overrides :width)))
        (when (member :num-repr overrides) (setq num-repr (getf overrides :num-repr)))
        (when (member :bias overrides) (setq bias (getf overrides :bias)))
        (when (member :neg-zero-canon overrides) (setq neg-zero-canon (getf overrides :neg-zero-canon)))
        (when (member :carry-mode overrides) (setq carry-mode (getf overrides :carry-mode)))
        (when (member :borrow-mode overrides) (setq borrow-mode (getf overrides :borrow-mode)))
        (when (member :endian overrides) (setq endian (getf overrides :endian)))
        (when (member :stack-align overrides) (setq stack-align (getf overrides :stack-align)))
        (when (member :addr-bits overrides) (setq addr-bits (getf overrides :addr-bits)))
        (when (member :var-bounds overrides) (setq var-bounds (append (getf overrides :var-bounds) var-bounds)))
        (when (member :var-align overrides) (setq var-align (append (getf overrides :var-align) var-align)))
        (when (member :gf-deg overrides) (setq gf-deg (getf overrides :gf-deg)))
        (when (member :gf-poly overrides) (setq gf-poly (getf overrides :gf-poly)))
        (when (member :has-clmul overrides) (setq has-clmul (getf overrides :has-clmul)))
        (when (member :os-invariants overrides) (setq os-invariants (append (getf overrides :os-invariants) os-invariants))))
      (make-alg-context
       :width width :num-repr num-repr :bias bias :neg-zero-canon neg-zero-canon
       :carry-mode carry-mode :borrow-mode borrow-mode :endian endian
       :stack-align stack-align :addr-bits (or addr-bits width)
       :var-bounds var-bounds :var-align var-align
       :gf-deg gf-deg :gf-poly gf-poly :has-clmul has-clmul
       :os-invariants os-invariants)))

  (defun non2c-try-rewrite (expr &key (lower nil) context)
    "O(1)/bounded-cost non-two's-complement algebraic rewrite and lowering entry point backed by
     src/core/non2c.lisp; accepts optional ALG-CONTEXT CONTEXT."
    (and *non2c-rewrite-fn*
         (funcall *non2c-rewrite-fn* expr :lower lower :context (alg-ctx-coerce context))))

  (defun affine-try-rewrite (expr &key context)
    "O(1)/bounded-cost integer/modular affine fusion and alignment elimination entry point backed
     by src/core/affine.lisp; accepts optional ALG-CONTEXT CONTEXT."
    (and *affine-rewrite-fn*
         (funcall *affine-rewrite-fn* expr :context (alg-ctx-coerce context))))

  (defun gf-try-rewrite (expr &key context)
    "O(1)/bounded-cost finite-field and GF(2) affine rewrite entry point backed by
     src/core/gf.lisp; accepts optional ALG-CONTEXT CONTEXT."
    (and *gf-rewrite-fn*
         (funcall *gf-rewrite-fn* expr :context (alg-ctx-coerce context))))

  (defun core-cas-simplify (expr &key (domain :exact) (bit-lower nil) (dioph-domain nil) (ring nil) width (non2c-lower nil) context)
    "bottom-up fixed-point arch-neutral simplifier combining IDENTITY-REWRITE, DIOPH-TRY-REWRITE,
     NON2C-TRY-REWRITE, AFFINE-TRY-REWRITE, GF-TRY-REWRITE, and LPERM-TRY-FUSE over core's IR,
     optionally guided by structured contextual facts CONTEXT (ALG-CONTEXT or plist)."
    (let* ((ctx (alg-ctx-coerce context))
           (eff-width (or width (and ctx (alg-ctx-width ctx))))
           (eff-dioph (or dioph-domain (and ctx (alg-ctx-var-bounds ctx)))))
      (labels ((step-node (x depth)
                 (if (or (not (consp x)) (eq (car x) 'quote) (> depth 16))
                     x
                     (let* ((args (mapcar (lambda (a) (step-node a 0)) (cdr x)))
                            (cur (cons (car x) args))
                            (next (or (and ctx
                                           (or (non2c-try-rewrite cur :lower non2c-lower :context ctx)
                                               (affine-try-rewrite cur :context ctx)
                                               (gf-try-rewrite cur :context ctx)))
                                      (identity-rewrite cur)
                                      (and (not ctx)
                                           (or (non2c-try-rewrite cur :lower non2c-lower)
                                               (affine-try-rewrite cur)
                                               (gf-try-rewrite cur)))
                                      (dioph-try-rewrite cur :domain domain :bit-lower bit-lower
                                                             :dioph-domain eff-dioph
                                                             :ring ring :width eff-width)
                                      (lperm-try-fuse cur))))
                       (if (and next (not (equal next cur)))
                           (step-node next (1+ depth))
                           cur)))))
        (step-node expr 0))))

  (defun identity-cover-rewrites ()
    "the :cover identities as isel's rewrites ((name vars pattern replacement [widths]) ...)"
    (loop for r in *identities*
          when (seventh r)
            collect (if (eighth r)
                        (list (first r) (second r) (third r) (fourth r) (eighth r))
                        (list (first r) (second r) (third r) (fourth r)))))

  (defun rewrite-widths-hold-p (widths value-of width-of)
    "do WIDTHS ((var w) ...) hold: VALUE-OF (var) -> the variable's integer, or nil; WIDTH-OF (var) -> its
     value's unsigned width, or nil (not known)"
    (every (lambda (g)
             (let ((w (if (integerp (second g)) (second g) (funcall value-of (second g))))
                   (u (funcall width-of (first g))))
               (and (integerp w) u (<= u w))))
           widths))

  (defvar *own-rewrites* nil
    "((set . rewrite) ...): the rewrites that only who names their set tries, each as IDENTITY-COVER-REWRITES gives them")

  (defvar *own-rewrites-memo* nil
    "((rewrites own sets . result) ...): what REWRITES-WITH-SETS made of OWN, *OWN-REWRITES* then, so that an index of a list
     meets the same list again")

  (defun rewrites-with-sets (rewrites sets)
    "REWRITES with those of *OWN-REWRITES* that are of SETS and without the other own ones; REWRITES itself where
     that changes nothing"
    (dolist (s sets)
      (unless (assoc s *own-rewrites*)
        (error "no rewrite is of the set ~S: the sets are ~S" s (remove-duplicates (mapcar #'car *own-rewrites*)))))
    (flet ((own-p (r) (rassoc r *own-rewrites* :test #'eq)))
      (if (and (null sets) (notany #'own-p rewrites))
          rewrites
          (let ((hit (find-if (lambda (m) (and (eq (first m) rewrites) (eq (second m) *own-rewrites*) (equal (third m) sets)))
                            *own-rewrites-memo*)))
            (unless hit
              (setq hit (list* rewrites *own-rewrites* sets
                               (append (remove-if #'own-p rewrites)
                                       (loop for (s . r) in *own-rewrites* when (member s sets) collect r))))
              (push hit *own-rewrites-memo*))
            (cdddr hit)))))

  (defun identity-mask-within-p (w m)
    "is M a non-negative integer whose bits all lie below bit W (0 <= M < 2^W)?"
    (and (integerp w) (> w 0) (integerp m) (>= m 0) (< m (ash 1 w))))

  (defun identity-range-p (lo hi a)
    "are LO and HI integers of 64 bits, and A a value of 64 bits at most (a WRAP of 64 or fewer)?"
    (and (integerp lo) (integerp hi) (<= 0 lo) (< lo (ash 1 64)) (<= 0 hi) (< hi (ash 1 64))
         (consp a) (eq (car a) 'wrap) (integerp (second a)) (<= (second a) 64))))

;;; ---- a 0/1 value tested (once isel's rewrites, tile.lisp: tried by the cover beside the form) ----

;; a test of a 0/1 value against 1 is the test itself
(defidentity b2i-is-one (tt) (b2i (= (b2i tt) 1)) (b2i tt) :cover t)
;; 1 - a is 1 exactly when a is 0
(defidentity one-minus-is-one (a) (b2i (= (- 1 a) 1)) (b2i (= a 0)) :cover t)
;; a 0/1 value is 0 exactly when its test fails (one way: no identity makes (= (b2i x) 0))
(defidentity b2i-is-zero (tt) (b2i (= (b2i tt) 0)) (b2i (not tt)) :cover t)
(defidentity not-equal (a b) (b2i (not (= a b))) (b2i (/= a b)) :cover t)
;; a conjunction or disjunction of tests (as AND / OR expand to choices, or written directly)
(defidentity b2i-of-and-choice (a b) (b2i (if a b nil)) (logand (b2i a) (b2i b)) :cover t)
(defidentity b2i-of-or-choice (a b) (b2i (if a t b)) (logior (b2i a) (b2i b)) :cover t)
(defidentity b2i-of-and (a b) (b2i (and a b)) (logand (b2i a) (b2i b)) :cover t)
(defidentity b2i-of-or (a b) (b2i (or a b)) (logior (b2i a) (b2i b)) :cover t)

;;; ---- NOT pushed down to the tests (normal forms) ----

(defidentity not-not (a) (not (not a)) a :simp t)
;; an AND and an OR as the choices AND and OR expand to
(defidentity not-of-and-choice (a b) (not (if a b nil)) (or (not a) (not b)) :simp t)
(defidentity not-of-or-choice (a b) (not (if a a b)) (and (not a) (not b)) :simp t)
(defidentity not-of-or-choice-t (a b) (not (if a t b)) (and (not a) (not b)) :simp t)
(defidentity not-of-and (a b) (not (and a b)) (or (not a) (not b)) :simp t)
(defidentity not-of-or (a b) (not (or a b)) (and (not a) (not b)) :simp t)
(defidentity not-less (a b) (not (< a b)) (>= a b) :simp t)
(defidentity not-less-equal (a b) (not (<= a b)) (> a b) :simp t)
(defidentity not-greater (a b) (not (> a b)) (<= a b) :simp t)
(defidentity not-greater-equal (a b) (not (>= a b)) (< a b) :simp t)
(defidentity not-equal-test (a b) (not (= a b)) (/= a b) :simp t)
(defidentity not-unequal (a b) (not (/= a b)) (= a b) :simp t)

;;; ---- a range between constants: one unsigned compare (normal forms) ----

;; LO <= A <= HI is A - LO, wrapped, below HI - LO + 1 (none when LO > HI: below a number not above 0)
(defidentity range-as-unsigned-below (a lo hi) (if (<= lo a) (<= a hi) nil)
  (< (wrap 64 (- a lo)) (- (+ hi 1) lo)) :when (identity-range-p lo hi a) :simp t)
(defidentity range-as-unsigned-below-and (a lo hi) (and (<= lo a) (<= a hi))
  (< (wrap 64 (- a lo)) (- (+ hi 1) lo)) :when (identity-range-p lo hi a) :simp t)
;; and outside it (the NOT of either, pushed down)
(defidentity outside-range-as-unsigned-at-least (a lo hi) (or (> lo a) (> a hi))
  (>= (wrap 64 (- a lo)) (- (+ hi 1) lo)) :when (identity-range-p lo hi a) :simp t)

;;; ---- redundant wraps on bitwise operations ----

;; a shift count masked by M (< 2^W) makes (wrap W X) redundant on the count
(defidentity ash-logand-wrap-mask (v w x m)
  (ash v (logand (wrap w x) m)) (ash v (logand x m))
  :when (identity-mask-within-p w m) :simp t)
(defidentity ash-neg-logand-wrap-mask (v w x m)
  (ash v (- (logand (wrap w x) m))) (ash v (- (logand x m)))
  :when (identity-mask-within-p w m) :simp t)

;; bitwise ops with wrapped sign-extended operands: when A fits in W unsigned bits,
;; (wrap W (sext K B)) is redundant under LOGAND and hoists outside LOGIOR/LOGXOR
(defidentity logand-wrap-sext-r (w k a b) (logand a (wrap w (sext k b))) (logand a (sext k b))
  :widths ((a w)) :cover t)
(defidentity logior-wrap-sext-r (w k a b) (logior a (wrap w (sext k b))) (wrap w (logior a (sext k b)))
  :widths ((a w)) :cover t)
(defidentity logxor-wrap-sext-r (w k a b) (logxor a (wrap w (sext k b))) (wrap w (logxor a (sext k b)))
  :widths ((a w)) :cover t)
(defidentity logior-wrap-sext-both (w k a b) (logior (wrap w a) (wrap w (sext k b))) (wrap w (logior a (sext k b)))
  :cover t)
(defidentity logxor-wrap-sext-both (w k a b) (logxor (wrap w a) (wrap w (sext k b))) (wrap w (logxor a (sext k b)))
  :cover t)

;;; ---- modular 3-term add / subtract-of-sum regrouping ----

;; modular addition and subtraction: wrap the inner pair at width W so narrow-width
;; immediate forms (e.g. 32-bit unsigned imm32) match directly without a wider load
(defidentity wrap-add-wrap-l (w a b c) (wrap w (+ (+ a b) c)) (wrap w (+ (wrap w (+ a b)) c)) :cover t)
(defidentity sub-three-is-sub-sum (a b c) (- a b c) (- a (+ b c)) :cover t)
(defidentity wrap-sub-add-r (w a b c) (wrap w (- a (+ b c))) (wrap w (- (wrap w (- a b)) c)) :cover t)
(defidentity wrap-sub-add-rc (w a b c) (wrap w (- a (+ b c))) (wrap w (- (wrap w (- a c)) b)) :cover t)

;;; ---- compound two-flag conditional selects (1-bit boolean algebra) ----

;; Two 1-bit flag tests combined in a choice collapse to a single test against 1
;; (matching explicit-conditions's (= cond 1) form directly for both CPU and GPU hosts).
(defidentity if-and-both-zero (a b x y) (if (if (= a 0) (= b 0) nil) x y) (if (= (logior a b) 1) y x)
  :widths ((a 1) (b 1)) :cover t)
(defidentity if-or-both-one (a b x y) (if (if (= a 1) (= a 1) (= b 1)) x y) (if (= (logior a b) 1) x y)
  :widths ((a 1) (b 1)) :cover t)
(defidentity if-and-both-one (a b x y) (if (if (= a 1) (= b 1) nil) x y) (if (= (logand a b) 1) x y)
  :widths ((a 1) (b 1)) :cover t)
(defidentity if-or-both-zero (a b x y) (if (if (= a 0) (= a 0) (= b 0)) x y) (if (= (logand a b) 1) y x)
  :widths ((a 1) (b 1)) :cover t)
(defidentity if-and-one-zero (a b x y) (if (if (= a 1) (= b 0) nil) x y) (if (= (- a b) 1) x y)
  :widths ((a 1) (b 1)) :cover t)
(defidentity if-and-zero-one (a b x y) (if (if (= a 0) (= b 1) nil) x y) (if (= (- b a) 1) x y)
  :widths ((a 1) (b 1)) :cover t)
(defidentity if-or-zero-one (a b x y) (if (if (= a 0) (= a 0) (= b 1)) x y) (if (= (- a b) 1) y x)
  :widths ((a 1) (b 1)) :cover t)
(defidentity if-or-one-zero (a b x y) (if (if (= a 1) (= a 1) (= b 0)) x y) (if (= (- b a) 1) y x)
  :widths ((a 1) (b 1)) :cover t)

;;; ---- IEEE 754 subnormal, sign and denormal-flush identities ----

(defidentity fsubnormal-p-32-bits (x a b)
  (if (fsubnormal-p :f32 x) a b)
  (if (if (/= (logand x #x7FFFFFFF) 0) (< (logand x #x7FFFFFFF) #x00800000) nil) a b)
  :cover t)
(defidentity fsubnormal-p-64-bits (x a b)
  (if (fsubnormal-p :f64 x) a b)
  (if (if (/= (logand x #x7FFFFFFFFFFFFFFF) 0) (< (logand x #x7FFFFFFFFFFFFFFF) #x0010000000000000) nil) a b)
  :cover t)
(defidentity b2i-fsubnormal-p-32-bits (x)
  (b2i (fsubnormal-p :f32 x))
  (b2i (if (/= (logand x #x7FFFFFFF) 0) (< (logand x #x7FFFFFFF) #x00800000) nil))
  :cover t)
(defidentity b2i-fsubnormal-p-64-bits (x)
  (b2i (fsubnormal-p :f64 x))
  (b2i (if (/= (logand x #x7FFFFFFFFFFFFFFF) 0) (< (logand x #x7FFFFFFFFFFFFFFF) #x0010000000000000) nil))
  :cover t)
(defidentity fsign-32-is-bit-31 (x) (fsign :f32 x) (bit-at x 31) :cover t)
(defidentity fsign-64-is-bit-63 (x) (fsign :f64 x) (bit-at x 63) :cover t)

;;; ---- universal boolean, ring, and modular bitvector algebraic identities ----

;; Boolean / bitwise lattice normal forms (:simp t)
(defidentity lognot-lognot (a) (lognot (lognot a)) a :simp t)
(defidentity logand-self (a) (logand a a) a :simp t)
(defidentity logior-self (a) (logior a a) a :simp t)
(defidentity logand-complement (a) (logand a (lognot a)) 0 :simp t)
(defidentity logior-complement (a) (logior a (lognot a)) -1 :simp t)
(defidentity logxor-complement (a) (logxor a (lognot a)) -1 :simp t)
(defidentity logior-absorb-and (a b) (logior a (logand a b)) a :simp t)
(defidentity logand-absorb-ior (a b) (logand a (logior a b)) a :simp t)

;; Ring & shift normal forms (:simp t)
(defidentity neg-neg (a) (- (- a)) a :simp t)
(defidentity mul-zero-r (a) (* a 0) 0 :simp t)
(defidentity mul-zero-l (a) (* 0 a) 0 :simp t)
(defidentity mul-one-r (a) (* a 1) a :simp t)
(defidentity mul-one-l (a) (* 1 a) a :simp t)
(defidentity ash-zero-count (a) (ash a 0) a :simp t)

;; Modular wrap idempotence and inner-wrap elimination (:simp t)
(defidentity wrap-wrap-same (w a) (wrap w (wrap w a)) (wrap w a) :simp t)
(defidentity wrap-neg-wrap (w a) (wrap w (- (wrap w a))) (wrap w (- a)) :simp t)
(defidentity wrap-lognot-wrap (w a) (wrap w (lognot (wrap w a))) (wrap w (lognot a)) :simp t)
(defidentity wrap-logand-wrap-r (w a b) (wrap w (logand a (wrap w b))) (wrap w (logand a b)) :simp t)
(defidentity wrap-logior-wrap-r (w a b) (wrap w (logior a (wrap w b))) (wrap w (logior a b)) :simp t)
(defidentity wrap-logxor-wrap-r (w a b) (wrap w (logxor a (wrap w b))) (wrap w (logxor a b)) :simp t)

;; Compound, non-cyclic bitwise & modular equivalences (:cover t)
(defidentity de-morgan-lognot-and (a b) (lognot (logand a b)) (logior (lognot a) (lognot b)) :cover t)
(defidentity de-morgan-lognot-ior (a b) (lognot (logior a b)) (logand (lognot a) (lognot b)) :cover t)
(defidentity wrap-add-wrap-r-drop (w a b) (wrap w (+ a (wrap w b))) (wrap w (+ a b)) :cover t)
(defidentity wrap-sub-wrap-r-drop (w a b) (wrap w (- a (wrap w b))) (wrap w (- a b)) :cover t)
(defidentity wrap-sub-wrap-l-drop (w a b) (wrap w (- (wrap w a) b)) (wrap w (- a b)) :cover t)
(defidentity add-sub-swap (a b c) (- (+ a b) c) (+ a (- b c)) :cover t)

;; Opt-in expansive ring/boolean/complement bridge rewrites (in *OWN-REWRITES* under :alg-bridge
;; so generic covers never suffer exponential expansion on bare +, -, logxor, logior)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (entry '((:alg-bridge xor-as-ior-minus-and (a b) (logxor a b) (- (logior a b) (logand a b)))
                   (:alg-bridge logior-as-xor-plus-and (a b) (logior a b) (+ (logxor a b) (logand a b)))
                   (:alg-bridge add-as-xor-plus-carry (a b) (+ a b) (+ (logxor a b) (ash (logand a b) 1)))
                   (:alg-bridge neg-as-lognot-plus-one (a) (- a) (+ (lognot a) 1))
                   (:alg-bridge sub-as-add-lognot-one (a b) (- a b) (+ a (lognot b) 1))
                   (:alg-bridge lognot-as-sub-neg1 (w a) (wrap w (lognot a)) (wrap w (- -1 a)))))
    (setq *own-rewrites*
          (append (remove (second entry) *own-rewrites* :key (lambda (e) (first (cdr e))))
                  (list (cons (first entry) (cdr entry)))))))

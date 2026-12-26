;;;; fpflags.lisp - an IEEE operation's flags word: what the prover knows of it, and its spelling from a host's flag tiles.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A guest that keeps IEEE 754's cumulative flags (A64's FPSR: IOC DZC OFC UFC IXC at bits 0-4) writes
;;;; them as (logior FLAGS (fflags OP FMT RM . ARGS)): core's word of the five flags an operation raises
;;;; (src/core/float.lisp, FFLAGS: invalid 1, divide by zero 2, overflow 4, underflow 8, inexact 16), its
;;;; underflow detected before or after rounding as the guest says (:tiny). A host whose float unit keeps
;;;; the same flags in a status word of its own (x86's MXCSR) gives them by its flag tiles (x86flags.lisp):
;;;; a tile's body is that status word after the operation, read from the host's description, with the
;;;; flags at the host's places (its float mode's :exceptions :sticky, src/core/fmode.lisp).
;;;;
;;;; The prover has no IEEE circuits (prove.lisp, "floats"): it reads a flags word (BLAST-FFLAGS) as a
;;;; function of the operation and its operands' bits, one application per operation, mode and operands
;;;; (equal operands give equal flags), with what IEEE 754-2019 says of tininess (7.5): it decides only
;;;; whether the underflow flag is raised. Invalid (7.2), division by zero (7.3), overflow (7.4) and
;;;; inexact (7.6) are the same whether tininess is detected before or after rounding, so the two
;;;; readings of one operation share those four flags and differ at most in underflow. An operation of a
;;;; NaN operand signals invalid where one is signaling, and nothing else (6.2). Where the guest
;;;; detects tininess before rounding, its underflow flag is FEXACT-FLAG-TEST's spelling (fexact.lisp: the
;;;; result inexact and one of its two directed results below the least normal), sampled in the run that
;;;; trusts it; else it is the application's own.
;;;;
;;;; The cover reads a guest's flags word (FP-FLAG-WORD-ALTERNATIVES) as the host's flag tile of the same
;;;; operation, mode and operands, its flags moved from the host's places to core's (a shift and a mask
;;;; for each distance between them); where the guest and the host detect tininess otherwise, the
;;;; underflow flag is the guest's own test, (if (/= (logand FLAGS 8) 0) 8 0), which the cover takes from
;;;; the host's directed results (fexact.lisp's FP-FLAG-ALTERNATIVES) or, on a host with no directed
;;;; rounding, from the result, its flag tile's inexact flag and a residual from a fused multiply-add
;;;; (FP-FLAG-RESIDUAL-ALTERNATIVES, fexact.lisp's FEXACT-RESIDUAL-UNDERFLOW). The cost picks where a host
;;;; has both. The prover spells the guest's flag from its directed results; where the plan has none, it
;;;; also takes the residual spelling as a fact of the flag (FFLAGS-RESIDUAL-FACTS), sampled in the run.
;;;; A guest's test of its invalid, overflow or inexact flag is read through the flag's exact spelling
;;;; (fexact.lisp); where the plan reads the same flag from a flags word of the same operation (a host's flag
;;;; tile), the two are tied (FFLAGS-NOTE-SPELLING), and the flags of a sum, a product and a fused
;;;; multiply-add's factors are those of the operands in either order, as their results (FFLAGS-SWAPPED).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defvar *prove-fflags* nil
    "((key operands . bits) ...): the flags words the prover read in this question (BLAST-FFLAGS), KEY
     (OP FMT RM) or (fcvt TO FROM RM) with the tininess for the underflow bit's own application")

  (defvar *prove-directed* nil
    "((KEY FORM ENV RESULT W) ...): the guest's results in a directed mode this question read (prove.lisp's
     BLAST-FLOAT), not yet tied to their spelling from the result to nearest (FFLAGS-RESIDUAL-FACTS)")

  (defvar *prove-uf-before* nil
    "((KEY FORM UF ENV HOST) ...): the underflow flags with tininess before rounding this question read
     (BLAST-FFLAGS), not yet tied to their residual spelling (FFLAGS-RESIDUAL-FACTS)")

  (defvar *prove-flag-spellings* nil
    "((KEY OPERANDS BIT FLAG) ...): the invalid, overflow and inexact flags this question read through their
     exact spelling (prove.lisp's BLAST-BOOL: FEXACT-FLAG-TEST, FEXACT-INEXACT-TEST), FLAG the literal, BIT
     its place in BLAST-FFLAGS' four-bit application; not yet tied to the applications of KEY that a flags
     word read (FFLAGS-RESIDUAL-FACTS)")

  (defun fflags-application (key operands width)
    "the WIDTH bits of the flags application KEY of OPERANDS (vectors): the one this question has for
     equal operands' literals (or swapped ones, FFLAGS-SWAPPED), else fresh, equal to each other one of
     KEY where the operands are, in either order where it commutes (*PROVE-FLOAT-FACTS*)"
    (let* ((swapped (fflags-swapped key operands))
           (same (find-if (lambda (a) (and (equal (first a) key)
                                           (or (every #'lits-equal (second a) operands)
                                               (and swapped (every #'lits-equal (second a) swapped)))))
                          *prove-fflags*)))
      (if same
          (cddr same)
          (let ((bits (bv-input width)))
            (dolist (a *prove-fflags*)
              (when (equal (first a) key)
                (let ((e (float-operands-equal (second a) operands)))
                  (when swapped (setq e (aig-or e (float-operands-equal (second a) swapped))))
                  (push (aig-or (logxor 1 e) (bv-eq (cddr a) bits)) *prove-float-facts*))))
            (push (list* key operands bits) *prove-fflags*)
            bits))))

  (defun run-fflags (x env)
    "(fflags ...) of constant operands (a counterexample run): core's flags word"
    (destructuring-bind (op key args w tiny) (fflags-parts x)
      (declare (ignore op))
      (let ((vals (mapcar (lambda (a)
                            (let ((k (bv-constant (blast a env nil))))
                              (unless k (throw 'prove-run "a float operand that is no constant"))
                              (ldb (byte w 0) k)))
                          args)))
        (bv-const (eval `(fflags ,@key ,@vals :tiny ,tiny))))))

  (defun blast-fflags (x env)
    "the flags word X, (fflags ...) (FFLAGS-PARTS), as the prover reads it (the header): invalid, divide
     by zero, overflow and inexact one application of the operation's, mode's and operands', the same
     for either tininess; underflow FEXACT-FLAG-TEST's spelling where the guest detects tininess before
     rounding and one exists, else an application of its own"
    (when *prove-run* (return-from blast-fflags (run-fflags x env)))
    (destructuring-bind (op key args w tiny) (fflags-parts x)
      (let* ((operands (mapcar (lambda (a) (bv-low (blast a env w) w)) args))
             (fcvt-p (and (eq op 'fcvt) (member (second key) '(:f32 :f64)) (member (third key) '(:f32 :f64))))
             (four-key (if fcvt-p (list 'fcvt (second key) (third key) :rne) key))
             (four (fflags-application four-key operands 4))
             (fcvt-of (and fcvt-p (fp-fcvt-overflow-test (second key) (third key) (fourth key) (first args))))
             (of-bit (if fcvt-p (if fcvt-of (blast-bool fcvt-of env) 0) (bv-bit four 2)))
             (fcvt-tiny (and fcvt-p (eq tiny :before) (fp-fcvt-tiny-before-test (second key) (third key) (first args))))
             (spelled (and (not fcvt-p) (eq tiny :before) (fexact-flag-test `(/= (logand ,x 8) 0))))
             (uf (cond ((and fcvt-p (eq tiny :before))
                        (if fcvt-tiny (aig-and (blast-bool fcvt-tiny env) (bv-bit four 3)) 0))
                       (spelled
                        (pushnew (second spelled) *prove-exact* :test #'string=)
                        (blast-bool (first spelled) env))
                       (t (bv-bit (fflags-application (append key (list tiny)) operands 1) 0)))))
        ;; its other spelling, from the result and a residual: tied to it once the plan is blasted
        ;; (FFLAGS-RESIDUAL-FACTS)
        (when (and (eq tiny :before) (not (eq op 'fcvt)) (fexact-residual-underflow (append key args)))
          (push (list key (append key args) uf env *prove-host*) *prove-uf-before*))
        ;; IEEE 754-2019 6.2: an operation of a NaN operand signals invalid for a signaling one, and
        ;; nothing else (core's primitives: IEEE-SNAN-FLAGS)
        (when (member w '(32 64))
          (let ((nan 0) (snan 0) (q (if (= w 64) 51 22)))
            (dolist (v operands)
              (setq nan (aig-or nan (bv-fnan v w))
                    snan (aig-or snan (aig-and (bv-fnan v w) (logxor 1 (bv-bit v q))))))
            (push (aig-or (logxor 1 nan)
                          (aig-and (logxor 1 (aig-xor (bv-bit four 0) snan))
                                   (aig-and (logxor 1 (aig-or (bv-bit four 1) of-bit))
                                            (logxor 1 (aig-or (bv-bit four 3) uf)))))
                  *prove-float-facts*)))
        (bv-make 6 (lambda (i)
                     (case i
                       (0 (bv-bit four 0))
                       (1 (if fcvt-p 0 (bv-bit four 1)))
                       (2 of-bit)
                       (3 uf)
                       (4 (bv-bit four 3))
                       (t 0)))))))

  (defun fflags-note-underflow (test lit env)
    "TEST, (/= (logand (fflags OP . ARGS :tiny :before) 8) 0) or its negation, blasted to the literal LIT
     (prove.lisp's BLAST-BOOL): its flag noted for FFLAGS-RESIDUAL-FACTS, as BLAST-FFLAGS notes a word's"
    (let ((parts (fexact-flag-parts test)))
      (when parts
        (destructuring-bind (k op tiny negated) parts
          (when (and (eql k 8) (eq tiny :before) (fexact-residual-underflow op))
            (push (list (subseq op 0 3) op (if negated (logxor 1 lit) lit) env *prove-host*) *prove-uf-before*))))))

  (defun fflags-note-spelling (test lit env)
    "TEST, (/= (logand (fflags OP . ARGS) K) 0) or its negation, K the invalid, overflow or inexact flag,
     blasted to the literal LIT through its exact spelling (prove.lisp's BLAST-BOOL): the flag noted for
     FFLAGS-RESIDUAL-FACTS, which ties it to the same flag of a flags word (a host's flag tile) that reads
     the same operation"
    (let ((parts (fexact-flag-parts test)))
      (when parts
        (destructuring-bind (k op tiny negated) parts
          (let ((bit (case k (1 0) (4 2) (16 3) (t nil)))
                (fp (fflags-parts `(fflags ,@op :tiny ,tiny))))
            (when (and bit fp)
              (destructuring-bind (o key args w tn) fp
                (declare (ignore o tn))
                (push (list key (mapcar (lambda (a) (bv-low (blast a env w) w)) args) bit
                            (if negated (logxor 1 lit) lit))
                      *prove-flag-spellings*))))))))

  (defun fflags-residual-facts ()
    "each guest result in a directed mode that this question read, equal to its spelling from the result to
     nearest (fexact.lisp's FEXACT-DIRECTED-FROM-NEAREST), where the plan has no result of that operation
     and mode: such a plan takes it from the tiles to nearest (HOST-DIRECTED-INST). And
     each underflow flag with tininess before rounding that this question read, equal to its spelling from
     the result, inexact and a residual (fexact.lisp's FEXACT-RESIDUAL-UNDERFLOW), an IEEE fact sampled in
     the run, where the plan has no result of its operation in both directed modes: such a plan (from a
     host's round-to-nearest tiles, FP-FLAG-RESIDUAL-ALTERNATIVES) reads the flag that way. A plan with
     the directed results reads it as BLAST-FFLAGS spells it, and needs no more. Called by MITER, once the
     plan is blasted"
    ;; a flag the guest reads through its exact spelling, equal to the same flag of each application of its
    ;; operation on equal operands (swapped where it commutes, FFLAGS-SWAPPED) that a flags word read: the
    ;; spelling is that flag (IEEE 754-2019 7.2, 7.4, 7.6), its exact case sampled in the run. Without it a
    ;; plan that reads the flags word of a host's flag tile (x86flags.lisp) has a flag free of the guest's
    (loop while *prove-flag-spellings*
          do (destructuring-bind (key operands bit flag) (pop *prove-flag-spellings*)
               (let ((swapped (fflags-swapped key operands)))
                 (dolist (a *prove-fflags*)
                   (when (equal (first a) key)
                     (let ((e (float-operands-equal (second a) operands)))
                       (when swapped (setq e (aig-or e (float-operands-equal (second a) swapped))))
                       (push (aig-or (logxor 1 e) (logxor 1 (aig-xor (bv-bit (cddr a) bit) flag)))
                             *prove-float-facts*)))))))
    (loop while *prove-uf-before*
          do (destructuring-bind (key form uf env host) (pop *prove-uf-before*)
               (flet ((planned (rm)
                        ;; a sum's or a difference's (one spells the other with an operand negated)
                        (flet ((op (k) (if (member (car k) '(fadd fsub)) 'fadd (car k))))
                          (find-if (lambda (a) (and (fourth a) (eq (third (first a)) rm)
                                                    (eq (op (first a)) (op key)) (eq (second (first a)) (second key))))
                                   *prove-floats*))))
                 (unless (and (planned :rup) (planned :rdn))
                   (pushnew *fexact-underflow-residual-case* *prove-exact* :test #'string=)
                   (let ((v (let ((*prove-host* host)) (blast-bool (fexact-residual-underflow form) env))))
                     (push (logxor 1 (aig-xor uf v)) *prove-float-facts*))))))
    ;; a guest's directed result where the plan has no directed result of that operation: its spelling from the
    ;; result to nearest (fexact.lisp's FEXACT-DIRECTED-FROM-NEAREST), sampled in the run
    (loop while *prove-directed*
          do (destructuring-bind (key form env result w) (pop *prove-directed*)
               ;; a plan from the tiles to nearest has the host's result to nearest of the operation and no
               ;; directed one (a plan with a directed result has the host's directed tiles)
               (when (flet ((host-in (modes)
                              (find-if (lambda (a) (and (fourth a) (eq (car (first a)) (car key))
                                                        (eq (second (first a)) (second key)) (member (third (first a)) modes)))
                                       *prove-floats*)))
                       (and (host-in '(:rne)) (not (host-in '(:rtz :rup :rdn)))))
                 (let* ((fused (eq (car form) 'fcvt))
                        (sp (if fused (fp-fused-single form #'simp) (fexact-directed-from-nearest form))))
                   (when sp
                     (pushnew (if fused *fexact-fused-odd-case* *fexact-directed-case*) *prove-exact* :test #'string=)
                     (push (bv-eq (bv-low result w) (let ((*prove-host* nil)) (bv-low (blast sp env w) w)))
                           *prove-float-facts*)))))))

  ;; ---- the cover: a guest's NaN case of its flags, the operation's own ------------------------------------

  (defun fp-flag-nan-arm-alternatives (expr)
    "EXPR, a guest's flags register after an operation or quiet comparison:
      1. (if NAN (if (fsnan-p FMT S) (logior F 1) F) (logior F FLAGS)) (or with F 0 for a lane delta):
         its NaN case raises IOC only where an operand is signaling, as FLAGS does -> (out-tail);
      2. trailing (fflags ffma FMT RM A B C ...) whose NaN arm also raises IOC for a quiet NaN addend C
         with inf * 0(A, B) -> (logior out-tail <addend qNaN inf*0 IOC bit>);
      3. quiet comparison (if NAN-OR (if SNAN-OR (logior P 1) P) P) (or 1/0 on 0) with no fflags in tail
         -> (b2i SN-EXPR) or (logior tail (b2i SN-EXPR))"
    (when (and (consp expr) (eq (car expr) 'if) (= (length expr) 4))
      (destructuring-bind (test nan-arm tail) (cdr expr)
        (let* ((alone (fflags-parts tail))
               (parts (or alone
                          (and (consp tail) (eq (car tail) 'logior) (= (length tail) 3) (fflags-parts (third tail))))))
          (cond
            ((and parts (not (member (first parts) '(fcvt-to-int int-to-f)))
                  (consp nan-arm) (eq (car nan-arm) 'if) (= (length nan-arm) 4))
             (let* ((f (if alone 0 (second tail)))
                    (ops (third parts))
                    (fmt (if (eq (first parts) 'fcvt) (third (second parts)) (second (second parts))))
                    (out-tail (if (and (not alone) (eql f 0)) (third tail) tail)))
               (labels ((of-ops (x)
                          ;; X reads FLAGS' operands only, through NaN tests and choices
                          (let ((y (sublis (mapcar (lambda (o) (cons o :operand)) ops) x :test #'equal)))
                            (labels ((ok (z) (cond ((member z '(:operand nil t)) t)
                                                   ((keywordp z) t)
                                                   ((and (consp z) (member (car z) '(if or fnan-p fsnan-p)))
                                                    (every #'ok (cdr z)))
                                                   (t nil))))
                              (ok y))))
                        (raise-1-p (branch)
                          (or (equal branch `(logior ,f 1)) (and (eql f 0) (eql branch 1))))
                        (simple-snan-arm-p (arm)
                          (and (consp arm) (eq (car arm) 'if) (= (length arm) 4)
                               (consp (second arm)) (eq (car (second arm)) 'fsnan-p)
                               (eq (second (second arm)) fmt)
                               (raise-1-p (third arm))
                               (equal (fourth arm) f)
                               (of-ops (third (second arm))))))
                 (cond ((and (simple-snan-arm-p nan-arm) (of-ops test))
                        (list out-tail))
                       ((and (eq (first parts) 'ffma) (= (length ops) 3)
                             (raise-1-p (third nan-arm))
                             (fp-fma-qnan-addend-inf0-p (second nan-arm) fmt (first ops) (second ops) (third ops))
                             (simple-snan-arm-p (fourth nan-arm))
                             (of-ops test))
                        (destructuring-bind (a b c) ops
                          (list `(logior ,out-tail
                                         (if (fnan-p ,fmt ,c)
                                             (if (fsnan-p ,fmt ,c)
                                                 0
                                                 (b2i (or (and (finf-p ,fmt ,a) (fzero-p ,fmt ,b))
                                                          (and (fzero-p ,fmt ,a) (finf-p ,fmt ,b)))))
                                             0)))))))))
            ((and (null parts) (consp tail) (eq (car tail) 'if) (= (length tail) 4)
                  (consp nan-arm) (eq (car nan-arm) 'if) (= (length nan-arm) 4)
                  (consp (second nan-arm)) (eq (car (second nan-arm)) 'fsnan-p))
             ;; Guarded non-NaN flag tail (e.g. inf*0 or finite-operand arms): spell class tests as bit ops
             (multiple-value-bind (nops nfmt) (fp-nan-disjunction-ops test 'fnan-p)
               (when (and nops (= (length nops) 2) (eq (second (second nan-arm)) nfmt))
                 (let ((sn `(or (fsnan-p ,nfmt ,(first nops)) (fsnan-p ,nfmt ,(second nops))))
                       (base (fourth nan-arm)))
                   (when (or (equal (third nan-arm) `(logior ,base 1))
                             (and (eql base 0) (eql (third nan-arm) 1)))
                     (list (simp (fp-bit-class-rewrite
                                  `(if ,test ,(if (eql base 0) `(b2i ,sn) `(logior ,base (b2i ,sn))) ,tail)
                                  nfmt nil))))))))
            ((and (null parts) (not (mentions-p tail '(fflags)))
                  (consp nan-arm) (eq (car nan-arm) 'if) (= (length nan-arm) 4)
                  (or (equal (third nan-arm) `(logior ,tail 1))
                      (and (eql tail 0) (eql (third nan-arm) 1)))
                  (equal (fourth nan-arm) tail))
             (multiple-value-bind (nan-ops nan-fmt) (fp-nan-disjunction-ops test 'fnan-p)
               (multiple-value-bind (sn-ops sn-fmt) (fp-nan-disjunction-ops (second nan-arm) 'fsnan-p)
                 (when (and nan-ops sn-ops (eq nan-fmt sn-fmt))
                   (destructuring-bind (mag inf quiet) (fp-fmt-bits sn-fmt)
                     (declare (ignore quiet))
                     (flet ((non-nan-const-p (x) (and (integerp x) (<= (logand x mag) inf))))
                       (let ((active-sn (remove-if #'non-nan-const-p sn-ops)))
                         (when (every (lambda (o) (member o nan-ops :test #'equal)) active-sn)
                           (if (null active-sn)
                               (list tail)
                               (let ((sn-expr (if (= (length active-sn) (length sn-ops))
                                                  (second nan-arm)
                                                  (if (cdr active-sn)
                                                      `(or ,@(mapcar (lambda (o) `(fsnan-p ,sn-fmt ,o)) active-sn))
                                                      `(fsnan-p ,sn-fmt ,(first active-sn))))))
                                 (list (if (eql tail 0) `(b2i ,sn-expr) `(logior ,tail (b2i ,sn-expr)))))))))))))))))))

  ;; ---- the cover: a flags word from a host's flag tile -------------------------------------------------

  (defvar *host-flag-tiles-cache* nil "(tiles . flag tiles): HOST-FLAG-TILES' answer for *TILE-SOURCE*'s tiles")

  (defun host-flag-tiles ()
    "the flag tiles of *TILE-SOURCE* (a tile with :flags-of: x86flags.lisp's header)"
    (let ((tiles (funcall *tile-source*)))
      (unless (eq (car *host-flag-tiles-cache*) tiles)
        (setq *host-flag-tiles-cache* (cons tiles (remove-if-not (lambda (tl) (getf tl :flags-of)) tiles))))
      (cdr *host-flag-tiles-cache*)))

  (defun flag-arg-bind (p a)
    "the binding (param . value) that makes the flag tile's operand P, a param, its (wrap k param) or its
     (sext k param), the guest's operand A; nil where none does. A (sext k param) takes A's own (sext k X)
     as X, and an A of fewer than k bits (its sign bit clear) as it is"
    (cond ((symbolp p) (cons p a))
          ((and (consp p) (eq (car p) 'wrap)) (cons (third p) a))
          ((and (consp p) (eq (car p) 'sext) (integerp (second p)))
           (cond ((and (consp a) (eq (car a) 'sext) (eql (second a) (second p))) (cons (third p) (third a)))
                 ((let ((u (uwidth a))) (and u (< u (second p)))) (cons (third p) a))
                 (t nil)))
          (t nil)))

  (defun host-flag-word (tl args)
    "the flag tile TL's body on the operands ARGS (its :flag-args bound to them, FLAG-ARG-BIND): the host's
     status word; nil where an operand does not bind"
    (let ((binds (loop for p in (getf tl :flag-args) for a in args collect (flag-arg-bind p a))))
      (unless (member nil binds)
        ;; an operand under the tile's (sext k param) is bound after the word is simplified: its sext of a
        ;; narrower value stays, the tile's own form for the cover to match
        (let ((late (loop for p in (getf tl :flag-args) for b in binds
                          when (and (consp p) (eq (car p) 'sext)) collect b)))
          (sublis late (simp (sublis (set-difference binds late) (getf tl :body))))))))

  (defun fp-vec-flag-word-alternatives (expr)
    "replace full-width 128-bit lane (fflags ...) terms inside (logior ...) with one packed :v128 flag tile"
    (when (and (consp expr) (eq (car expr) 'logior))
      (let ((terms nil))
        (labels ((flat (x)
                   (cond ((and (consp x) (eq (car x) 'logior)) (mapc #'flat (cdr x)))
                         ((and (consp x) (eq (car x) 'wrap) (eql (second x) 32)
                               (consp (third x)) (eq (car (third x)) 'logior)
                               (let ((u (uwidth (third x)))) (and u (<= u 32))))
                          (flat (third x)))
                         ((and (consp x) (eq (car x) 'if))
                          (let ((un (first (fp-flag-nan-arm-alternatives x)))) (if un (flat un) (push x terms))))
                         (t (push x terms)))))
          (flat expr))
        (multiple-value-bind (key nlanes tiny bases same)
            (vec-fflags-lanes (remove-if-not #'fflags-parts terms) #'fflags-parts)
          (when key
            (let ((tl (find-if (lambda (tl)
                                 (and (equal (getf tl :flags-of) (list :vec nlanes key))
                                      (= (length (getf tl :flag-args)) (length bases))))
                               (host-flag-tiles))))
              (when tl
                (let* ((h (host-flag-word tl bases))
                       (same-tiny (eq tiny (getf tl :tininess)))
                       (bits (loop for (name . b) in *fflag-bits*
                                   unless (and (eq name :underflow) (not same-tiny)) collect b))
                       (moved (and h (fflags-moved h (getf tl :flag-layout) bits)))
                       (uf-terms (unless same-tiny (mapcar (lambda (x) `(if (/= (logand ,x 8) 0) 8 0)) same)))
                       (rest (remove-if (lambda (x) (member x same :test #'equal)) (nreverse terms)))
                       (all (append rest (when moved (list moved)) uf-terms)))
                  (when moved (list (reduce (lambda (a b) `(logior ,a ,b)) all)))))))))))

  (defun fp-flag-word-alternatives (expr)
    "a guest's flags word EXPR, (fflags OP FMT :RM . ARGS) (FFLAGS-PARTS), or a full-width packed
     128-bit (logior ...) of lane flags, as the host's flag tile"
    (let ((vec (fp-vec-flag-word-alternatives expr)))
      (when vec (return-from fp-flag-word-alternatives vec)))
    (let ((parts (fflags-parts expr)))
      (when parts
        (destructuring-bind (op key args w tiny) parts
          (declare (ignore op w))
          (let* ((find-tl (lambda (k)
                            (find-if (lambda (tl) (and (equal (getf tl :flags-of) k) (= (length (getf tl :flag-args)) (length args))
                                                       (host-flag-word tl args)))
                                     (host-flag-tiles))))
                 (tl (funcall find-tl key))
                 (rne-tl (and (null tl) (eq (car key) 'fcvt) (not (eq (fourth key) :rne))
                              (funcall find-tl (list 'fcvt (second key) (third key) :rne)))))
            (cond (tl
                   (let* ((h (host-flag-word tl args))
                          (fcvt-tiny (and (eq (car key) 'fcvt) (eq tiny :before)
                                          (fp-fcvt-tiny-before-test (second key) (third key) (first args))))
                          ;; a conversion to/from int or widening fcvt is never tiny: its underflow flag is 0
                          (same (or (eq tiny (getf tl :tininess)) (member (car key) '(fcvt-to-int int-to-f))
                                    (and (eq (car key) 'fcvt) (null fcvt-tiny))))
                          (bits (loop for (name . b) in *fflag-bits*
                                      unless (and (eq name :underflow) (not same)) collect b))
                          (moved (fflags-moved h (getf tl :flag-layout) bits)))
                     (list (cond (same moved)
                                 (fcvt-tiny `(logior ,moved (if (if ,fcvt-tiny (/= (logand ,moved 16) 0) nil) 8 0)))
                                 (t `(logior ,moved (if (/= (logand ,expr 8) 0) 8 0)))))))
                  (rne-tl
                   (let* ((h (host-flag-word rne-tl args))
                          (of-test (fp-fcvt-overflow-test (second key) (third key) (fourth key) (first args)))
                          (tiny-test (and (eq tiny :before)
                                          (fp-fcvt-tiny-before-test (second key) (third key) (first args))))
                          (moved (fflags-moved h (getf rne-tl :flag-layout) '(0 4)))
                          (res (if of-test `(logior ,moved (if ,of-test 4 0)) moved)))
                     (list (if tiny-test
                               `(logior ,res (if (if ,tiny-test (/= (logand ,moved 16) 0) nil) 8 0))
                               res))))))))))

  ;; ---- the cover: a conversion's flags from its values -------------------------------------------------

  (defun fp-cvt-flag-alternatives (expr)
    "EXPR, the flags of a FMT value converted to an integer in a mode RM and saturated to [LO, HI],
     (fflags fcvt-to-int FMT RM A LO HI) (core's IEEE-TO-INT: invalid for a NaN or a value out of range,
     else inexact where A has a fraction), as 1 where it is invalid, else INEXACT, from the host's tiles:
     - INEXACT, 16 where A has a fraction, is the inexact flag of A converted toward zero to the signed
       64-bit range in any mode: a value with a fraction is below 2^53 in magnitude, in that range
       (the host's flag tile of that conversion, FP-FLAG-WORD-ALTERNATIVES);
     - INVALID of a range strictly inside the signed 64-bit one (A64's FCVT*S to a W register, FCVT*U):
       A a NaN, or its conversion in RM saturated to the 64-bit range below LO or above HI (that
       saturation keeps every value the test tells apart);
     - INVALID of the signed or the unsigned 64-bit range: the host's conversion tile of that range in
       RM (TRUNCATING-CVT-TILE-INFO) gives its indefinite value, which no value in range gives but the
       signed bound -2^63, A's own pattern then.
     Nil for another form, and for the toward-zero conversion to the signed 64-bit range itself (its flag
     tile's own)"
    (when (and (consp expr) (eq (car expr) 'fflags) (eq (second expr) 'fcvt-to-int))
      (let ((parts (fflags-parts expr)))
        (when parts
          (destructuring-bind (fmt rm lo hi) (cdr (second parts))
            (let* ((a (first (third parts)))
                   (w (float-width fmt))
                   (min64 (- (ash 1 63))) (max64 (1- (ash 1 63)))
                   (bits (simp `(wrap ,w ,a)))
                   (nan `(> (logand ,bits ,(1- (ash 1 (1- w)))) ,(if (= w 64) #x7FF0000000000000 #x7F800000)))
                   (rtz64 (and (eq rm :rtz) (eql lo min64) (eql hi max64)))
                   (inexact `(logand (fflags fcvt-to-int ,fmt :rtz ,a ,min64 ,max64) 16))
                   (pat (lambda (k) (ldb (byte 64 0) k)))
                   (alts
                     (cond ((and (< min64 lo) (<= lo hi) (< hi max64))
                            (let ((v `(wrap 64 (fcvt-to-int ,fmt ,rm ,a ,min64 ,max64))))
                              (list `(if ,nan 1 (if (< (sext 64 ,v) (sext 64 ,(funcall pat lo))) 1
                                                    (if (> (sext 64 ,v) (sext 64 ,(funcall pat hi))) 1 ,inexact))))))
                           ((or (and (eql lo min64) (eql hi max64)) (and (eql lo 0) (eql hi (1- (ash 1 64)))))
                            (if (eq rm :rna)
                                (list `(if (/= (logand (fflags fcvt-to-int ,fmt :rtz (fround-int ,fmt :rna ,a) ,lo ,hi) 1) 0)
                                           1 ,inexact))
                                (let ((signed (eql lo min64)))
                                  (loop for entry in (host-truncating-cvt-tiles)
                                        when (and (eq (first entry) fmt) (eq (second entry) (if signed :signed :unsigned))
                                                  (eq (sixth entry) rm) (eql (seventh entry) 64))
                                          collect (destructuring-bind (efmt esign param aw body emode ew) entry
                                                    (declare (ignore efmt esign emode ew))
                                                    (let* ((reg (simp (if (and aw (consp a) (eq (car a) 'wrap) (eql (second a) aw))
                                                                          (third a) a)))
                                                           (v (sublis (list (cons param reg)) body)))
                                                      (if signed
                                                          `(if (= ,v ,(ash 1 63))
                                                               (if (= ,bits ,(if (= w 64) #xC3E0000000000000 #xDF000000)) ,inexact 1)
                                                               ,inexact)
                                                          `(if (= ,v ,(1- (ash 1 64))) 1 ,inexact))))))))
                           (t nil))))
              (unless rtz64 alts)))))))

  (defun fp-int-cvt-flag-alternatives (expr)
    "rewrite (fflags int-to-f FMT RM I) to :rne and handle unsigned 64-bit I via signed conversion"
    (when (and (consp expr) (eq (car expr) 'fflags) (eq (second expr) 'int-to-f))
      (let ((parts (fflags-parts expr)))
        (when parts
          (destructuring-bind (fmt rm) (cdr (second parts))
            (let* ((i (first (third parts)))
                   (u (uwidth i))
                   (out nil))
              (unless (eq rm :rne)
                (push `(fflags int-to-f ,fmt :rne ,i) out))
              (when (and (eql u 64) (not (and (consp i) (eq (car i) 'sext))))
                (push `(if (< (sext 64 ,i) 0)
                           (fflags int-to-f ,fmt :rne (logior (ash ,i -1) (logand ,i 1)))
                           (fflags int-to-f ,fmt :rne (sext 64 ,i)))
                      out))
              out))))))

  ;; ---- the cover: a directed result from a host's round-to-nearest tiles ------------------------------

  (defun host-directed-inst (form)
    "cover directed-rounding FORM (:rtz/:rup/:rdn) from host :rne tiles via FEXACT-DIRECTED-FROM-NEAREST"
    (when (fexact-directed-op-p form)
      (let ((fmt (second form)))
        (fexact-directed-from-nearest
         form
         :nearest (lambda (op x y) (values (host-exact-fmt-inst (if y (list op fmt :rne x y) (list op fmt :rne x)))))
         :widen (if (eq fmt :f32) (lambda (x) (host-exact-fcvt-inst :f64 :f32 :rne x)) #'identity)
         :fma (lambda (x y z) (values (host-exact-fp-inst (list 'ffma :f64 :rne x y z) :rne)))))))

  ;; ---- the cover: underflow before rounding from a host's round-to-nearest tiles -----------------------

  (defun fp-flag-residual-alternatives (expr &key (edge t))
    "EXPR, a choice on a guest's underflow flag with tininess before rounding, (if (/= (logand FLAGS 8) 0)
     YES NO) or its negation, FLAGS (fflags OP FMT RM . ARGS :tiny :before) of a sum, difference, product,
     quotient or root in binary32 or binary64 -> that choice from the host's tiles with no directed
     rounding (fexact.lisp's FEXACT-RESIDUAL-UNDERFLOW): OP's exact tile in RM, the inexact flag of its
     flag tile, and for a product or a quotient the residual from the binary64 fused multiply-add to
     nearest (its operands widened by the conversion tile in binary32). Nil without these tiles. The
     cover prices it against FP-FLAG-ALTERNATIVES' choice from the directed results, where the host has
     both. EDGE nil: without the clause at the least normal (a wrong plan, for tests/isel/fpflags.lisp)"
    (when (and (consp expr) (eq (car expr) 'if) (= (length expr) 4))
      (let ((parts (fexact-flag-parts (second expr))))
        (when parts
          (destructuring-bind (k op tiny negated) parts
            (when (and (eql k 8) (eq tiny :before) (consp op) (member (car op) '(fadd fsub fmul fdiv fsqrt))
                       (member (second op) '(:f32 :f64)) (keywordp (third op)))
              (let* ((key (subseq op 0 3)) (args (cdddr op))
                     (tl (find-if (lambda (tl) (and (equal (getf tl :flags-of) key)
                                                    (= (length (getf tl :flag-args)) (length args))))
                                  (host-flag-tiles)))
                     (r (and tl (host-exact-fmt-inst op))))
                (when r
                  (let ((sp (fexact-residual-underflow
                             op :result r
                                ;; inexact from the flag tile's word, the node the word's other flags
                                ;; read (FP-FLAG-WORD-ALTERNATIVES), so that the plan has one status word
                                :inexact `(/= ,(fflags-moved (host-flag-word tl args) (getf tl :flag-layout) '(4)) 0)
                                :widen (if (eq (second op) :f32)
                                           (lambda (x) (host-exact-fcvt-inst :f64 :f32 :rne x))
                                           #'identity)
                                :fma (lambda (a b c) (host-exact-fp-inst (list 'ffma :f64 :rne a b c) :rne))
                                :yes (if negated (fourth expr) (third expr))
                                :no (if negated (third expr) (fourth expr))
                                :edge edge)))
                    (and sp (list sp))))))))))))

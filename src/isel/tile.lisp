;;;; tile.lisp - covering a guest operation with several host operations, cheapest first.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Method: costed tree tiling [BURS88], dynamic programming [AGT89], rewrites as
;;;; equality axioms [DENALI02]; see docs/refs.md.
;;;;
;;;; MATCH.LISP finds a single host operation with the same meaning. Most guest
;;;; operations need several ("compare, then select all-ones or zero", "not,
;;;; then and"). COVER covers the body of a guest operation with host
;;;; operation tiles, which a pair's front-end (src/isel/<guest><host>.lisp)
;;;; supplies:
;;;;
;;;;  - a tile is one host operation instance: its body (an expression over
;;;;    its operands, in the core vocabulary), a kind for its result and for
;;;;    each operand (a lane kind such as :u32 or :bool, a register kind such
;;;;    as :i64, an immediate's range);
;;;;  - a pattern variable may bind any subtree, which is then covered in turn
;;;;    with the operand's kind;
;;;;  - the guest's registers and immediates are free leaves (an immediate
;;;;    becomes a constant operand);
;;;;  - the cheapest cover wins (*TILE-COST*: the build-time cost model of the
;;;;    host, docs/cost.md, in cost units), memoised per subtree.
;;;;
;;;; Rewrites (DEFREWRITE) are identities of the core vocabulary that let a
;;;; guest form be covered by operations of a different shape, such as
;;;; (carry-out w a b) = (b2i (< (wrap w (+ a b)) a)) for w-bit a and b. Each is
;;;; checked on sample values by tests/isel (ECL and ctil), so a wrong rule
;;;; cannot hide: COVER tries a node as written, then each rewrite of it.
;;;;
;;;; One rewrite makes conditions explicit: a guest (if TEST a b) is read as
;;;; (if (= (b2i TEST) 1) a b), the shape of a select on a boolean lane, so
;;;; that TEST is covered by a comparison returning a boolean lane.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defvar *tile-cost* (lambda (op kind) (declare (ignore op kind)) 1)
    "the cost of one host operation of result KIND (a pair binds its host's
     cost model)")

  (defvar *plan-cost* nil
    "nil, or a function (plan) -> integer cost of a whole host plan (block MCA):
     replaces additive tile+child sums in COVER and EG-COVER when bound")

  (defvar *plan-cost-scope* nil
    "what a host's memos of whole-plan prices (*PLAN-COST*'s) hold their prices for: SEARCH-VARIANTS makes
     a new one for each instruction, so those memos keep every candidate of one instruction's search, priced
     many times over, and let them go at the next; nil outside a search")

  (defvar *rewrites* nil "((name pattern-vars pattern replacement) ...)")

  (defmacro defrewrite (name vars pattern replacement)
    "PATTERN (over VARS) may be replaced by REPLACEMENT: an identity"
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (setq *rewrites* (append (remove ',name *rewrites* :key #'first)
                                (list (list ',name ',vars ',pattern ',replacement))))
       ',name))

  (defun rewrites-of (expr)
    "the forms EXPR rewrites to"
    (loop for (name vars pattern replacement) in *rewrites*
          for b = (unify pattern expr vars nil)
          unless (eq b :fail)
            collect (sublis b replacement)))

  (defun rewrite-normal (expr names)
    "EXPR with the rewrites NAMES applied bottom-up wherever they match (the
     first that matches at each node): a normal form for an expression whose
     parts the cover sees only under views it cannot see through"
    (if (or (atom expr) (eq (car expr) 'quote))
        expr
        (let ((x (cons (car expr) (mapcar (lambda (y) (rewrite-normal y names)) (cdr expr)))))
          (loop for (name vars pattern replacement) in *rewrites*
                when (member name names)
                  do (let ((b (unify pattern x vars nil)))
                       (unless (eq b :fail) (return-from rewrite-normal (rewrite-normal (sublis b replacement) names)))))
          x)))

  (defun explicit-conditions (form)
    "(if TEST a b) as (if (= (b2i TEST) 1) a b), recursively"
    (cond ((atom form) form)
          ((eq (car form) 'quote) form)
          ((and (eq (car form) 'if) (= (length form) 4)
                (not (and (consp (second form)) (eq (car (second form)) '=)
                          (eql (third (second form)) 1))))
           (list 'if (list '= (list 'b2i (explicit-conditions (second form))) 1)
                 (explicit-conditions (third form)) (explicit-conditions (fourth form))))
          (t (mapcar #'explicit-conditions form))))

  (defvar *tile-source* (lambda () nil) "a function returning the tile set (a pair binds its own)")
  (defvar *bind-target* nil
    "a function (tile var kind subtree) -> the expression to cover for an
     operand bound to SUBTREE, or :reject; nil: the subtree itself")
  (defvar *leaf-p* nil
    "a function (expr kind leaves) -> true when EXPR is a free operand of
     KIND; nil: lane leaves and immediates of kind :u32")
  (defvar *alternatives* 'vocabulary-alternatives
    "a function (expr kind) -> other spellings of EXPR with the same value as
     an operand of KIND (a 64-bit value is its own (wrap 64 ...)): the core's
     identities (VOCABULARY-ALTERNATIVES); nil: none")

  (defvar *cover-retry-cycles* nil
    "true for a host whose tiles turn a lane of one kind into the same lane of another (a
     bitcast: a tile whose body is its operand): there a cover can meet the expression it is
     covering (the cycle guard), and a failure met that way is not the expression's for good, so
     it is not kept. Other hosts keep every failure, which is cheaper")

  (defvar *cover-cycle* nil
    "set when a cover met an expression whose own cover was under way")

  (defvar *cover-scratch* nil
    "((memo . table) ...), an entry for each memo table that has a cover from
     the top (COVER) under way: the covers that met a cycle during it (TABLE
     is nil until the first is kept). Such a cover left out the ways through
     an expression whose cover was under way, so it is true only there. The
     memo table keeps only the other covers, so a cover from the top gives the
     same plan whatever was covered before. A cover with another memo table
     (a lane's body, with its own operands) is a cover from the top of its
     own: it does not read these")

  (defun cover-keep (memo key cost plan)
    "keep the cover of KEY: in MEMO when it met no cycle, else in MEMO's table
     of *COVER-SCRATCH* (a failure met that way not at all when
     *COVER-RETRY-CYCLES*)"
    (cond ((not *cover-cycle*)
           (setf (gethash key memo) (cons cost plan)))
          (t
           (remhash key memo)
           (unless (and (null cost) *cover-retry-cycles*)
             (let ((entry (assoc memo *cover-scratch* :test #'eq)))
               (setf (gethash key (or (cdr entry) (setf (cdr entry) (make-hash-table :test 'equal))))
                     (cons cost plan)))))))

  (defvar *static-p* nil
    "a function (expr) -> true when EXPR is known when a guest instruction is
     translated (built of its fields); nil: nothing is. A (if TEST a b) whose
     TEST is static is covered as (:static TEST plan-a plan-b): the emitter
     decides, and a branch with no cover (nil) makes the instruction not
     native when it is the one taken")

  (defvar *leaf-cost* nil
    "a function (expr kind) -> what using leaf EXPR as an operand of KIND
     costs (a constant in a register must be loaded); nil: leaves are free")

  (defvar *tile-index* nil "(tiles . table): the tiles of *tile-source* by the head of their body")

  ;; ---- host tables ---------------------------------------------------------------
  ;; A host ISA declares once, as a table, what every pair onto it uses
  ;; (Liz's choices 1 and 10); the cover's hooks above are bound from it
  ;; (WITH-ISEL-HOST). The keys, each a function or a symbol naming one:
  ;;
  ;;   :tiles         () -> the tiles the cover chooses from
  ;;   :search-tiles  () -> every tile a plan may hold (the search's and the
  ;;                  prover's: x86's forms the recompiler cannot emit yet);
  ;;                  :tiles when absent
  ;;   :lane-cover    (expr kind leaves memo) -> cost and plan of EXPR, a
  ;;                  VMAP or a whole-register logic form, covered lane by
  ;;                  lane with the tiles' lane bodies
  ;;                  (*LANE-COVER*); absent: a vmap is matched whole only
  ;;   :leaf-p :cost :leaf-cost :unify-hook :bind-target
  ;;                  *LEAF-P*, *TILE-COST*, *LEAF-COST*, *UNIFY-HOOK*,
  ;;                  *BIND-TARGET*
  ;;   :operand       (kind expr) -> the operand as a tile sees it (PLAN-EXPR)
  ;;   :memory        (:order o :read r :write w :address-width n): the host's
  ;;                  accesses to guest memory, (r n a) and (w n a v), in byte
  ;;                  order O, at addresses of N bits (HOST-MEMORY-MODEL)
  ;;   :write-kind    (target) -> the cover's kind of a write to TARGET
  ;;                  (WRITE-KIND); absent: the kind from the target's form
  ;;   :trap-tiles    () -> tiles that trap themselves (their :traps: x86's
  ;;                  DIV), offered only to an instruction with trap
  ;;                  conditions (front.lisp, *TRAP-GUESTS*); absent: none
  ;;   :trap-extend   (trap effects) -> TRAP, an instruction's trap conditions,
  ;;                  with the host's own where it leaves the instruction to
  ;;                  the interpreter (x86: -2^63 by -1); absent: TRAP
  ;;   :emitter       what writes a plan as host code (x86: the recompiler's
  ;;                  GEN-EMITTER; SPIR-V: one SSA step's instruction)
  ;;   :fenv :policy  a SPIR-V host's float environment and policy (spv.lisp),
  ;;                  read by the run-time translator
  ;;
  ;; A function loaded after isel (the recompiler's) is named (package name).

  (defvar *isel-hosts* nil "((name . table) ...): the hosts DEFINE-ISEL-HOST declared")

  (defmacro define-isel-host (name &rest table)
    "declare host NAME's table (the keys above)"
    `(eval-when (:compile-toplevel :load-toplevel :execute)
       (setq *isel-hosts* (cons (cons ',name (list ,@(loop for (k v) on table by #'cddr
                                                          append (list k (if (keywordp k) `',v v)))))
                                (remove ',name *isel-hosts* :key #'car)))
       ',name))

  (defun isel-host (name)
    "the table of host NAME (DEFINE-ISEL-HOST)"
    (or (cdr (assoc name *isel-hosts*))
        (error "no host table ~S: the hosts are ~S" name (mapcar #'car *isel-hosts*))))

  (defun host-entry (host key &optional (default nil default-p))
    "HOST's (a table) entry KEY as a function, DEFAULT when it has none"
    (let ((v (getf host key :absent)))
      (cond ((and (consp v) (= (length v) 2) (stringp (second v)))
             (let ((s (and (find-package (first v)) (find-symbol (second v) (first v)))))
               (unless (and s (fboundp s))
                 (error "the host table's ~S is ~A::~A, which is not loaded" key (first v) (second v)))
               (symbol-function s)))
            ((not (eq v :absent)) (if (and v (symbolp v)) (symbol-function v) v))
            (default-p default)
            (t (error "the host table has no ~S: its keys are ~S" key
                      (loop for k in host by #'cddr collect k))))))

  (defvar *isel-host* nil "the host table WITH-ISEL-HOST bound")

  (defvar *lane-cover* nil
    "a function (expr kind leaves memo) -> cost and plan of a VMAP covered lane
     by lane (a host table's :lane-cover); nil: none")

  (defmacro with-isel-host ((host) &body body)
    "BODY with the cover's hooks bound from HOST, a table (*ISEL-HOST*)"
    (let ((h (gensym "HOST")))
      `(let* ((,h ,host) (*isel-host* ,h)
              (*tile-source* (host-entry ,h :tiles))
              (*leaf-p* (host-entry ,h :leaf-p nil))
              (*tile-cost* (host-entry ,h :cost *tile-cost*))
              (*plan-cost* (host-entry ,h :plan-cost nil))
              (*leaf-cost* (host-entry ,h :leaf-cost nil))
              (*unify-hook* (host-entry ,h :unify-hook nil))
              (*bind-target* (host-entry ,h :bind-target nil))
              (*lane-cover* (host-entry ,h :lane-cover nil))
              (*alternatives* (host-entry ,h :alternatives *alternatives*)))
         ,@body)))

  (defun host-memory-model (x host &optional guest)
    "X, an expression of the ISA GUEST, with its accesses to memory
     (MEM-READ, MEM-WRITE in flat memory; WMEM-READ, WMEM-WRITE and
     SMEM-READ, SMEM-WRITE in a declared secondary space DEFMEM :space)
     written as HOST's (its table's :memory): at the address wrapped to the
     space's width, swapped when the orders differ"
    (destructuring-bind (&key ((:order horder)) read write address-width space-read space-write) (getf host :memory)
      (let ((gspace (and guest (let ((m (core::find-mem guest nil))) (and m (getf m :space))))))
        (labels ((order (o default) (if o (let ((core::*isa-context* guest)) (core::mem-order-key o nil)) default))
                 (swap (n o default v) (if (or (= n 8) (eq (order o default) horder)) v `(bswap ,n ,v)))
                 (walk (y)
                   (cond ((atom y) y)
                         ((eq (car y) 'quote) y)
                         ((and (eq (car y) 'mem-read) (integerp (second y)))
                          (swap (second y) (fourth y) :be
                                `(,read ,(second y) (wrap ,address-width ,(walk (third y))))))
                         ((and (eq (car y) 'mem-write) (integerp (second y)))
                          (let ((n (second y)))
                            `(,write ,n (wrap ,address-width ,(walk (third y)))
                                     ,(if (= n 8) `(wrap 8 ,(walk (fourth y))) (swap n (fifth y) :be (walk (fourth y)))))))
                         ((and space-read (eq (car y) 'wmem-read) (integerp (second y)))
                          (let ((a (walk (third y))))
                            (swap (second y) (fourth y) :le
                                  `(,space-read ,(second y) ,(if gspace `(wrap ,gspace ,a) `(wrap 64 ,a)) :wide))))
                         ((and space-write (eq (car y) 'wmem-write) (integerp (second y)))
                          (let ((n (second y)) (a (walk (third y))))
                            `(,space-write ,n ,(if gspace `(wrap ,gspace ,a) `(wrap 64 ,a))
                                           ,(if (= n 8) `(wrap 8 ,(walk (fourth y))) (swap n (fifth y) :le (walk (fourth y))))
                                           :wide)))
                         ((and space-read (eq (car y) 'smem-read) (integerp (second y)) (integerp (fourth y)))
                          (let ((n (second y)) (bits (fourth y)))
                            (swap n (fifth y) :le
                                  `(,space-read ,n (wrap ,bits ,(walk (third y))) ,bits))))
                         ((and space-write (eq (car y) 'smem-write) (integerp (second y)) (integerp (fifth y)))
                          (let ((n (second y)) (bits (fifth y)))
                            `(,space-write ,n (wrap ,bits ,(walk (third y)))
                                           ,(if (= n 8) `(wrap 8 ,(walk (fourth y))) (swap n (sixth y) :le (walk (fourth y))))
                                           ,bits)))
                         (t (cons (car y) (mapcar #'walk (cdr y)))))))
          (walk x)))))

  (defun tile-key (b)
    "a body's shape for the index: its head, and the head of its first
     operand, or of the second after a constant width ((b2i (< ...)) ->
     (b2i . <), (wrap 64 (rotl ...)) -> (wrap . rotl)); :any for an
     operand"
    (cond ((not (consp b)) :any)
          ((not (consp (cdr b))) (cons (car b) :any))
          (t (let ((sub (if (and (integerp (second b)) (consp (cddr b))) (third b) (second b))))
               (cons (car b)
                     ;; a view of an operand ((wrap 5 v), (sext 32 v)) may
                     ;; match a constant of another shape (the unify hook)
                     (if (and (consp sub) (symbolp (car sub)) (not (keywordp (car sub)))
                              (not (member (car sub) '(wrap sext logand))))
                         (car sub)
                         :any))))))

  ;; A host operation undefined for some operands, (if GUARD (undefined w) DEFINED), still covers a guest
  ;; form whose operands are provably outside GUARD: DEFINED is the pattern, and the guard under the
  ;; binding must be false for every value of the bound operands (a shift by (logand b 31) is below the
  ;; width). Otherwise it never matches (match.lisp: a defined guest result is never made undefined).
  (defun tile-defined-body (tile)
    "-> the body a tile matches with, and the guard under which it is undefined (nil: none)"
    (let ((b (getf tile :body)))
      (if (and (consp b) (eq (car b) 'if) (= (length b) 4) (consp (third b))
               (member (car (third b)) '(undefined undefined-behavior)))
          (values (fourth b) (second b))
          (values b nil))))

  (defvar *branch-facts* nil
    "((expr lo lo-strict hi hi-strict) ...): finite binary32 float intervals
     known along the current runtime IF branch (COVER-1 -> GUARD-FALSE-P)")

  (defun f32-bits-real (u)
    "monotonic signed integer order of finite binary32 pattern U (-0 and +0 both 0), or nil for Inf/NaN"
    (when (and (integerp u) (<= 0 u #xFFFFFFFF) (< (ldb (byte 31 0) u) #x7F800000))
      (let ((mag (ldb (byte 31 0) u)))
        (if (logbitp 31 u) (- mag) mag))))

  (defun f32-bits-const (x)
    "exact rational value if X is a finite binary32 constant (or FDAZ of one), else nil"
    (cond ((integerp x) (f32-bits-real x))
          ((and (consp x) (eq (car x) 'fdaz) (eq (second x) :f32) (= (length x) 3) (integerp (third x)))
           (let ((c (third x)))
             (and (<= 0 c #xFFFFFFFF)
                  (f32-bits-real (if (< 0 (ldb (byte 31 0) c) #x00800000) (logand c #x80000000) c)))))
          (t nil)))

  (defun strip-invariant-fdaz (x)
    "strip outer FDAZ layers whose operand is already flushed or integral (never subnormal)"
    (if (and (consp x) (eq (car x) 'fdaz) (eq (second x) :f32) (= (length x) 3)
             (consp (third x)) (member (car (third x)) '(fround-int fdaz fftz))
             (eq (second (third x)) :f32))
        (strip-invariant-fdaz (third x))
        x))

  (defun interval-intersect (f1 f2)
    (destructuring-bind (lo1 ls1 hi1 hs1) f1
      (destructuring-bind (lo2 ls2 hi2 hs2) f2
        (let ((lo lo1) (ls ls1) (hi hi1) (hs hs1))
          (when lo2
            (cond ((null lo) (setq lo lo2 ls ls2))
                  ((> lo2 lo) (setq lo lo2 ls ls2))
                  ((and (= lo2 lo) ls2) (setq ls t))))
          (when hi2
            (cond ((null hi) (setq hi hi2 hs hs2))
                  ((< hi2 hi) (setq hi hi2 hs hs2))
                  ((and (= hi2 hi) hs2) (setq hs t))))
          (list lo ls hi hs)))))

  (defun interval-hull (a b)
    (destructuring-bind (lo1 ls1 hi1 hs1) a
      (destructuring-bind (lo2 ls2 hi2 hs2) b
        (let ((lo (and lo1 lo2 (cond ((< lo1 lo2) lo1) ((> lo1 lo2) lo2) (t lo1))))
              (ls (and lo1 lo2 (cond ((< lo1 lo2) ls1) ((> lo1 lo2) ls2) (t (and ls1 ls2)))))
              (hi (and hi1 hi2 (cond ((> hi1 hi2) hi1) ((< hi1 hi2) hi2) (t hi1))))
              (hs (and hi1 hi2 (cond ((> hi1 hi2) hs1) ((< hi1 hi2) hs2) (t (and hs1 hs2))))))
          (values lo ls hi hs)))))

  (defun float-branch-facts (test truth)
    "finite float interval facts implied when TEST evaluates to TRUTH (only T: an
     ordered compare false can still be a NaN)"
    (when (and truth (consp test))
      (let ((c (if (and (eq (car test) '=) (= (length test) 3) (eql (third test) 1)) (second test) test)))
        (when (and (consp c) (eq (car c) 'b2i) (= (length c) 2)) (setq c (second c)))
        (cond ((and (consp c) (member (car c) '(and logand)))
               (loop for sub in (cdr c) append (float-branch-facts sub t)))
              ((and (consp c) (member (car c) '(flt fle)) (eq (second c) :f32) (= (length c) 4))
               (let* ((strict (eq (car c) 'flt))
                      (a (third c)) (b (fourth c))
                      (ra (f32-bits-const a)) (rb (f32-bits-const b)))
                 (cond ((and rb (not ra)) (list (list (strip-invariant-fdaz a) nil nil rb strict)))
                       ((and ra (not rb)) (list (list (strip-invariant-fdaz b) ra strict nil nil)))
                       (t nil))))
              (t nil)))))

  (defun float-interval-of (x)
    "-> (values lo lo-strict hi hi-strict) for binary32 form X, from *BRANCH-FACTS*,
     constants, safe (if cond a b) selects, or FDAZ preserving an interval containing 0"
    (let ((cval (f32-bits-const x)))
      (when cval
        (return-from float-interval-of (values cval nil cval nil))))
    (let ((k (strip-invariant-fdaz x)))
      (when (and (consp k) (eq (car k) 'fdaz) (eq (second k) :f32) (= (length k) 3))
        (when (and (consp (third k)) (eq (car (third k)) 'if) (= (length (third k)) 4))
          (return-from float-interval-of
            (float-interval-of `(if ,(second (third k))
                                    (fdaz :f32 ,(third (third k)))
                                    (fdaz :f32 ,(fourth (third k)))))))
        (multiple-value-bind (lo ls hi hs) (float-interval-of (third k))
          (when (and lo hi (or (< lo 0) (and (= lo 0) (not ls)))
                     (or (> hi 0) (and (= hi 0) (not hs))))
            (return-from float-interval-of (values lo ls hi hs)))))
      (when (and (consp k) (eq (car k) 'if) (= (length k) 4))
        (let ((facts (float-branch-facts (second k) t)))
          (when facts
            (multiple-value-bind (lo1 ls1 hi1 hs1)
                (let ((*branch-facts* (append facts *branch-facts*)))
                  (float-interval-of (third k)))
              (multiple-value-bind (lo2 ls2 hi2 hs2) (float-interval-of (fourth k))
                (multiple-value-bind (lo ls hi hs)
                    (interval-hull (list lo1 ls1 hi1 hs1) (list lo2 ls2 hi2 hs2))
                  (when (or lo hi)
                    (return-from float-interval-of (values lo ls hi hs)))))))))
      (let ((cur (list nil nil nil nil)))
        (dolist (f *branch-facts* (values (first cur) (second cur) (third cur) (fourth cur)))
          (when (equal (first f) k)
            (setq cur (interval-intersect cur (cdr f))))))))

  (defun guard-true-p (g)
    "is guard expression G provably true under *BRANCH-FACTS*?"
    (cond ((not (consp g)) nil)
          ((eq (car g) 'not) (guard-false-p (second g)))
          ((eq (car g) 'and) (every #'guard-true-p (cdr g)))
          ((eq (car g) 'or) (some #'guard-true-p (cdr g)))
          ((and (eq (car g) '=) (= (length g) 3) (eql (third g) 1)
                (consp (second g)) (member (car (second g)) '(flt fle))
                (eq (second (second g)) :f32) (= (length (second g)) 4))
           (let* ((cmp (second g)) (strict (eq (car cmp) 'flt))
                  (ra (f32-bits-const (third cmp))) (rb (f32-bits-const (fourth cmp))))
             (cond ((and ra rb) (if strict (< ra rb) (<= ra rb)))
                   ((and ra (not rb))
                    (multiple-value-bind (lo ls hi hs) (float-interval-of (fourth cmp))
                      (declare (ignore hi hs))
                      (and lo (or (> lo ra) (and (= lo ra) (or (not strict) ls))))))
                   ((and rb (not ra))
                    (multiple-value-bind (lo ls hi hs) (float-interval-of (third cmp))
                      (declare (ignore lo ls))
                      (and hi (or (< hi rb) (and (= hi rb) (or (not strict) hs))))))
                   (t nil))))
          (t nil)))

  (defun guard-false-p (g)
    "G (a guard with the operands bound) is false for every value: (>= x n)
     with x provably below n, (> x n) with x provably n or below (SPIR-V's
     OpBitFieldUExtract at a static offset and count); (= x k) for unequal
     integer constants (including (ones w)), float bounds from *BRANCH-FACTS*,
     and (not ...)/(and ...)/(or ...) composed from them"
    (flet ((const-int (x)
             (let ((s (simp x)))
               (cond ((integerp s) s)
                     ((and (consp s) (eq (car s) 'ones) (integerp (second s)))
                      (1- (ash 1 (second s))))
                     (t nil)))))
      (cond ((not (consp g)) nil)
            ((eq (car g) 'not) (guard-true-p (second g)))
            ((eq (car g) 'or) (every #'guard-false-p (cdr g)))
            ((eq (car g) 'and) (some #'guard-false-p (cdr g)))
            ((and (eq (car g) 'fnan-p) (eq (second g) :f32) (= (length g) 3))
             (multiple-value-bind (lo ls hi hs) (float-interval-of (third g))
               (declare (ignore ls hs))
               (or lo hi)))
            ((and (eq (car g) 'finf-p) (eq (second g) :f32) (= (length g) 3))
             (multiple-value-bind (lo ls hi hs) (float-interval-of (third g))
               (declare (ignore ls hs))
               (and lo hi)))
            ((and (eq (car g) '=) (= (length g) 3))
             (let ((a (const-int (second g))) (b (const-int (third g))))
               (and a b (/= a b))))
            ((and (member (car g) '(>= >)) (integerp (third g)))
             (let ((x (simp (second g))) (n (third g)) (strict (eq (car g) '>)))
               (if (integerp x)
                   (if strict (<= x n) (< x n))
                   (or (let ((w (uwidth x))) (and w (if strict (<= (1- (ash 1 w)) n) (<= (ash 1 w) n))))
                       (multiple-value-bind (lo hi) (const-range x)
                         (declare (ignore lo))
                         (and hi (if strict (<= hi n) (< hi n))))))))
            (t nil))))

  (defun tiles-for (expr)
    "the tiles whose body could match EXPR: those of its shape, those whose
     first operand is an operand (any shape below the head), and bare
     operands. A tile whose body is an operand's view matches more than its
     shape (the unify hook): those are kept with every head they can match"
    (let ((tiles (funcall *tile-source*)))
      (unless (and *tile-index* (eq (car *tile-index*) tiles))
        (let ((table (make-hash-table :test 'equal)) (any nil))
          (dolist (tl (reverse tiles))
            (let ((k (tile-key (tile-defined-body tl))))
              (if (eq k :any) (push tl any) (push tl (gethash k table)))))
          (setq *tile-index* (list tiles table any))))
      (let ((k (tile-key expr)) (table (second *tile-index*)))
        (if (eq k :any)
            (third *tile-index*)
            (append (gethash k table)
                    (and (not (eq (cdr k) :any)) (gethash (cons (car k) :any) table))
                    (third *tile-index*))))))

  (defun cover (expr kind leaves memo)
    "-> cost and plan of the cheapest cover of EXPR as a lane of KIND; LEAVES
     are the free operands. A plan is (:leaf x) or (:op name kind plan...)."
    (if (assoc memo *cover-scratch* :test #'eq)
        (cover-1 expr kind leaves memo)
        (let ((*cover-scratch* (cons (cons memo nil) *cover-scratch*)))
          (cover-1 expr kind leaves memo))))

  (defun cover-branch (x test truth kind leaves memo)
    "COVER of X, a branch of a choice on the static TEST taken when TEST is TRUTH: under what the test
     says of the ranges of what it compares (TEST-RANGES, *RANGE-FACTS*: a shift count below 32 there is
     its five low bits, UNIFY), in a memo of its own when it says something, as a cover made under it is
     true only in that branch"
    (let ((facts (test-ranges test truth)))
      (if facts
          (let ((*range-facts* (append facts *range-facts*)))
            (cover x kind leaves (make-hash-table :test 'equal)))
          (cover x kind leaves memo))))

  (defun cover-1 (expr kind leaves memo)
    (let ((key (list expr kind)))
      (multiple-value-bind (hit found) (gethash key memo)
        (when found
          (when (eq hit :pending)
            (setq *cover-cycle* t)
            (return-from cover-1 (values nil nil)))
          (return-from cover-1 (values (car hit) (cdr hit)))))
      (let ((scratch (cdr (assoc memo *cover-scratch* :test #'eq))))
        (when scratch
          (multiple-value-bind (hit found) (gethash key scratch)
            (when found
              (setq *cover-cycle* t)    ; true only under the cover under way
              (return-from cover-1 (values (car hit) (cdr hit)))))))
      (setf (gethash key memo) :pending) ; cycle guard
      (let ((best nil) (best-plan nil) (outer *cover-cycle*))
        (setq *cover-cycle* nil)
        (when (if *leaf-p*
                  (funcall *leaf-p* expr kind leaves)
                  (and (eq kind :u32)
                       (or (member expr leaves) (integerp expr)
                           (and (consp expr) (not (mentions-p expr leaves))
                                (not (mentions-p expr '(if)))))))
          (let ((lp (list :leaf expr)))
            (setq best (if *plan-cost*
                           (funcall *plan-cost* lp kind)
                           (if *leaf-cost* (funcall *leaf-cost* expr kind) 0))
                  best-plan lp)))
        ;; an immediate that does not fit; a register of an operand file (a kind (:rf F w), host.lisp) is
        ;; covered by tiles as a GPR is
        (when (and (consp kind) (not (eq (car kind) :rf)) (null best))
          (setf (gethash key memo) (cons nil nil) *cover-cycle* outer)
          (return-from cover-1 (values nil nil)))
        ;; a choice made when the instruction is translated
        (when (and (null best) *static-p* (consp expr) (eq (car expr) 'if) (= (length expr) 4)
                   (funcall *static-p* (second expr)))
          (multiple-value-bind (ca pa) (cover-branch (third expr) (second expr) t kind leaves memo)
            (multiple-value-bind (cb pb) (cover-branch (fourth expr) (second expr) nil kind leaves memo)
              (let ((c (and (or ca cb) (max (or ca 0) (or cb 0)))))
                (cover-keep memo key c (and c (list :static (second expr) pa pb)))
                (setq *cover-cycle* (or outer *cover-cycle*))
                (return-from cover-1 (values c (and c (list :static (second expr) pa pb))))))))
        ;; a 0/1 flag as a lane: select 1 or 0 on the condition
        (when (and (eq kind :u32) (consp expr) (eq (car expr) 'b2i))
          (multiple-value-bind (c plan) (cover `(if (= ,expr 1) 1 0) kind leaves memo)
            (when (and c (or (null best) (< c best)))
              (setq best c best-plan plan))))
        ;; a lane map (or a whole-register logic form), lane by lane with the
        ;; tiles' lane bodies
        (when (and *lane-cover* (consp expr) (member (car expr) '(vmap vsplat logand logior logxor wrap bswap dpb ash ldb bit-field rotl)))
          (multiple-value-bind (c plan) (funcall *lane-cover* expr kind leaves memo)
            ;; priced as the tiles' plans below are, by the host's plan cost when it has one
            (let ((c (if (and c *plan-cost*) (funcall *plan-cost* plan kind) c)))
              (when (and c (or (null best) (< c best)))
                (setq best c best-plan plan)))))
        (when *alternatives*
          (dolist (r (funcall *alternatives* expr kind))
            (multiple-value-bind (c plan) (cover r kind leaves memo)
              (when (and c (or (null best) (< c best)))
                (setq best c best-plan plan)))))
        (dolist (r (rewrites-of expr))
          (multiple-value-bind (c plan) (cover (simp (explicit-conditions r)) kind leaves memo)
            (when (and c (or (null best) (< c best)))
              (setq best c best-plan plan))))
        (unless (eql best 0)
          (dolist (tile (tiles-for expr))
            (when (equal (getf tile :rkind) kind)
              (let ((b (multiple-value-bind (body guard) (tile-defined-body tile)
                         (let ((b (unify body expr (getf tile :params) nil)))
                           (if (or (eq b :fail) (null guard) (guard-false-p (sublis b guard))) b :fail)))))
                (unless (eq b :fail)
                  (let ((total (funcall *tile-cost* (getf tile :op) (getf tile :rkind))) (plans nil) (ok t))
                    (loop for p in (getf tile :params) for k in (getf tile :okinds)
                          while ok
                          do (let* ((sub (assoc p b))
                                    (target (and sub (if *bind-target*
                                                         (funcall *bind-target* tile p k (cdr sub))
                                                         (cdr sub)))))
                               (if (or (null sub) (eq target :reject))
                                   (setq ok nil)
                                   (multiple-value-bind (c plan) (cover target k leaves memo)
                                     (if c (progn (incf total c) (push plan plans)) (setq ok nil))))))
                    (when ok
                      (let* ((cand (list* :op (getf tile :op) kind (getf tile :okinds) (nreverse plans)))
                             (cost (if *plan-cost* (funcall *plan-cost* cand kind) total)))
                        (when (or (null best) (< cost best))
                          (setq best cost best-plan cand))))))))))
        (cover-keep memo key best best-plan)
        (setq *cover-cycle* (or outer *cover-cycle*))
        (values best best-plan))))
  (defun plan-children (plan)
    "the sub-plans of PLAN: a form's operands, a static choice's branches"
    (case (car plan)
      (:leaf nil)
      (:static (remove nil (cddr plan)))
      (t (cddddr plan))))

  ;; ---- subplans a variant computes once -----------------------------------------
  ;; The tree cover plans each write as a tree, so a value two forms read (a
  ;; compare's operands under each of its bits, a mask under each blend) is
  ;; in it twice. Whoever walks a variant's plans (its cost, its listing, the
  ;; recompiler's emitters) takes a repeated subplan once: WALK-SHARED says
  ;; which occurrence is the first. Only a value held in a register is
  ;; shared (an operand of kind :i64 or :v128, leaves too: a guest register
  ;; or a constant loaded once), and only where the first occurrence is
  ;; always computed before: not from inside a static choice's branch to
  ;; outside it.

  (defun write-order (writes)
    "WRITES as they are computed: the stores last"
    (append (remove-if (lambda (w) (member (caar w) '(:store :sstore))) writes)
            (remove-if-not (lambda (w) (member (caar w) '(:store :sstore))) writes)))

  (defvar *walk-static* 0 "inside WALK-SHARED: how many static choices' branches the node being walked is in")

  (defvar *walk-order* nil
    "the order WALK-SHARED and PLAN-OPS take a form's operands in: nil, the tile's; else a function of
     the form -> its operands' indices in the order they are computed (the emitter's: src/rec/gen.lisp)")

  (defun ordered-operands (p)
    "form P's operands as (index operand kind), in the order *WALK-ORDER* computes them"
    (let ((ops (loop for c in (cddddr p) for k in (fourth p) for i from 0 collect (list i c k))))
      (if *walk-order* (mapcar (lambda (i) (nth i ops)) (funcall *walk-order* p)) ops)))

  (defun plan-id-table (plans)
    "eq hash table mapping every subplan node in PLANS to a canonical integer ID
     so structurally EQUAL subplans share the same ID in O(DAG) time"
    (let ((ids (make-hash-table :test 'eq))
          (interned (make-hash-table :test 'equal))
          (next 0))
      (labels ((id-of (p)
                 (cond ((null p) 0)
                       ((gethash p ids))
                       ;; a call is one value, as WALK-SHARED walks it: no operands to number
                       ((member (car p) '(:leaf :call))
                        (setf (gethash p ids)
                              (or (gethash p interned) (setf (gethash p interned) (incf next)))))
                       ((eq (car p) :static)
                        (let ((key (list :static (second p) (id-of (third p)) (id-of (fourth p)))))
                          (setf (gethash p ids)
                                (or (gethash key interned) (setf (gethash key interned) (incf next))))))
                       (t
                        (let ((key (list* (second p) (third p) (fourth p)
                                          (mapcar #'id-of (cddddr p)))))
                          (setf (gethash p ids)
                                (or (gethash key interned) (setf (gethash key interned) (incf next)))))))))
        (dolist (p plans ids) (id-of p)))))

  (defun walk-shared (writes kind-of fn &optional start enter)
    "walk the plans of WRITES ((target . plan) ...) in the order they are
     computed, calling (FN node kind first args) at each form and leaf after
     its operands: KIND the kind it is a value of (KIND-OF gives a target's),
     FIRST nil when the same value was computed before on every path here
     (its operands are then not walked), ARGS what FN returned for each
     operand. A static choice calls (FN node kind :static (a b)), and its
     branches are walked with *WALK-STATIC* one more. START,
     when given, is called with each write before its plan, ENTER with a
     form and its kind before its operands are walked. -> FN's result
     for each write's root"
    (let ((seen (make-hash-table :test 'equal))
          (ids (plan-id-table (mapcar #'cdr writes))))
      (labels ((before-p (def path) (loop for x on path thereis (eq x def)))
               (key-of (kind p) (cons kind (gethash p ids)))
               (known (key path)
                 (some (lambda (def) (or (null def) (before-p def path))) (gethash key seen)))
               (operands (p path)
                 "FN's results for form P's operands, walked in the order they are computed, in their own order"
                 (let ((out (make-list (length (cddddr p)))))
                   (loop for (i c k) in (ordered-operands p) do (setf (nth i out) (walk c k path)))
                   out))
               (walk (p kind path)
                 (cond ((null p) nil)
                       ((eq (car p) :static)
                        (funcall fn p kind :static
                                 (let ((*walk-static* (1+ *walk-static*)))
                                   (list (walk (third p) kind (cons (list p 1) path))
                                         (walk (fourth p) kind (cons (list p 2) path))))))
                       ((not (member kind '(:i64 :v128)))
                        (when (and enter (not (member (car p) '(:leaf :call)))) (funcall enter p kind))
                        (funcall fn p kind t (and (not (member (car p) '(:leaf :call))) (operands p path))))
                       ((known (key-of kind p) path) (funcall fn p kind nil nil))
                       (t
                        (when (and enter (not (member (car p) '(:leaf :call)))) (funcall enter p kind))
                        (let ((args (and (not (member (car p) '(:leaf :call))) (operands p path))))
                          (push path (gethash (key-of kind p) seen))
                          (funcall fn p kind t args))))))
        (loop for w in (write-order writes)
              collect (progn (when start (funcall start w))
                             (walk (cdr w) (funcall kind-of (car w)) nil))))))

  (defun writes-tree-cost (writes kind-of)
    "the cost of WRITES' plans as trees under the host's cost model
     (*TILE-COST*, *LEAF-COST*); a static choice costs its dearer branch"
    (labels ((cost (p kind)
               (cond ((null p) 0)
                     ((eq (car p) :leaf) (if *leaf-cost* (funcall *leaf-cost* (second p) kind) 0))
                     ((eq (car p) :call) (if *tile-cost* (funcall *tile-cost* (list :call (second p)) kind) 0))
                     ((eq (car p) :static) (max (cost (third p) kind) (cost (fourth p) kind)))
                     (t (+ (funcall *tile-cost* (second p) (third p))
                           (loop for c in (cddddr p) for k in (fourth p) sum (cost c k)))))))
      (loop for w in writes sum (cost (cdr w) (funcall kind-of (car w))))))

  (defun writes-share-saving (writes kind-of)
    "what computing WRITES' repeated subplans once saves, at least 0: the
     host's measure (:share-saving, a host that prices a plan as a block),
     else the tile costs of the repeated work"
    (let ((f (and *isel-host* (host-entry *isel-host* :share-saving nil))))
      (max 0 (if f
                 (funcall f writes kind-of)
                 (- (writes-tree-cost writes kind-of) (writes-shared-cost writes kind-of))))))

  (defun writes-shared-cost (writes kind-of)
    "the cost of WRITES' plans under the host's cost model (*TILE-COST*,
     *LEAF-COST*), a repeated subplan counted once; a static choice costs
     its dearer branch"
    (let ((total 0))
      (dolist (c (walk-shared writes kind-of
                              (lambda (p kind first args)
                                (cond ((eq first :static) (list :max (first args) (second args)))
                                      ((null first) 0)
                                      ((eq (car p) :leaf) (if *leaf-cost* (funcall *leaf-cost* (second p) kind) 0))
                                      ((eq (car p) :call) (if *tile-cost* (funcall *tile-cost* (list :call (second p)) kind) 0))
                                      (t (cons (funcall *tile-cost* (second p) (third p)) args)))))
                 total)
        (labels ((sum (x)
                   (cond ((null x) 0)
                         ((numberp x) x)
                         ((eq (car x) :max) (max (sum (second x)) (sum (third x))))
                         (t (reduce #'+ (mapcar #'sum x))))))
          (incf total (sum c))))))

  (defun writes-ssa (writes kind-of)
    "WRITES' plans as SSA, one list a write in the order given: ((%n op
     operand...) ...), operands %m or leaves, a static choice (%n :static
     test %a %b); a subplan computed before is its %m, in any later write
     too (WALK-SHARED)"
    (let ((n 0) (names nil) (lists nil))
      (walk-shared writes kind-of
                   (lambda (p kind first args)
                     (flet ((name () (intern (format nil "%~D" (incf n)) :isel)))
                       (cond ((eq first :static)
                              (let ((v (name)))
                                (push (list v :static (second p) (first args) (second args)) (cdr (first lists)))
                                v))
                             ((eq (car p) :leaf) (second p))
                             ((eq (car p) :call)
                              (let ((v (list :call (second p))))
                                (push v (cdr (first lists)))
                                v))
                             ((null first) (cdr (assoc (cons kind p) names :test #'equal)))
                             (t (let ((v (name)))
                                  (push (list* v (second p) args) (cdr (first lists)))
                                  (push (cons (cons kind p) v) names)
                                  v)))))
                   (lambda (w) (push (list w) lists)))
      (mapcar (lambda (w) (reverse (cdr (assoc w lists :test #'eq)))) writes)))

  (defun plan-ssa (plan)
    "one plan as SSA (WRITES-SSA of it alone, a value in a general register)"
    (first (writes-ssa (list (cons '(:gpr nil) plan)) (lambda (target) (declare (ignore target)) :i64))))

  (defun writes-ops (writes kind-of)
    "the host operations WRITES' plans compute, in order, a repeated subplan's once"
    (let ((out nil))
      (walk-shared writes kind-of
                   (lambda (p kind first args)
                     (declare (ignore kind args))
                     (when (and first (not (eq first :static)) (not (member (car p) '(:leaf :call))))
                       (push (second p) out))
                     nil))
      (nreverse out)))

  (defun plan-ops (plan)
    "the host operations of PLAN, in post order (both branches of a static choice)"
    (cond ((null plan) nil)
          ((member (car plan) '(:leaf :call)) nil)
          ((eq (car plan) :static) (append (plan-ops (third plan)) (plan-ops (fourth plan))))
          (t (append (mapcan (lambda (o) (plan-ops (second o))) (ordered-operands plan)) (list (second plan))))))

  (defun plan-static-guards (plan)
    "the conditions under which PLAN has a cover: for each static choice with
     a missing branch, along the choices that lead to it"
    (let ((out nil))
      (labels ((walk (p path)
                 (when (and p (eq (car p) :static))
                   (let ((c (second p)))
                     (cond ((null (third p)) (push (if path `(or (not (and ,@path)) (not ,c)) `(not ,c)) out))
                           ((null (fourth p)) (push (if path `(or (not (and ,@path)) ,c) c) out)))
                     (walk (third p) (cons c path))
                     (walk (fourth p) (cons `(not ,c) path))))
                 (when (and p (not (member (car p) '(:leaf :call :static))))
                   (dolist (q (cddddr p)) (walk q path)))))
        (walk plan nil))
      (nreverse out)))

  (defun sublis-leaves (alist plan)
    (cond ((null plan) nil)
          ((eq (car plan) :leaf) (list :leaf (sublis alist (second plan))))
          ((eq (car plan) :call) plan)
          ((eq (car plan) :static)
           (list :static (sublis alist (second plan)) (sublis-leaves alist (third plan))
                 (sublis-leaves alist (fourth plan))))
          (t (list* (first plan) (second plan) (third plan) (fourth plan)
                    (mapcar (lambda (p) (sublis-leaves alist p)) (cddddr plan))))))

  ;; ---- verification: run the guest instruction and the plan on samples ----

  (defvar *seed* 12345)
  (defun rnd (bits)
    "a deterministic pseudo-random integer of BITS bits (ECL and ctil agree)"
    (let ((r 0))
      (loop for i below (ceiling bits 31)
            do (setq *seed* (mod (+ (* *seed* 1103515245) 12345) 2147483648)
                     r (logior (ash r 31) *seed*)))
      (ldb (byte bits 0) r))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *pure-fns* nil "functions whose calls are values (a front-end's state readers, symexec.lisp)")

  ;; ---- constants and their ranges ------------------------------------------

  (defvar *field-widths* nil
    "alist: PPU field -> width, for CONST-RANGE; PC (the instruction's
     address, known when it is translated) too")

  (defvar *range-leaf* nil
    "a function (x) -> n when the symbol leaf X lies in [0, 2^n) for CONST-RANGE (a lane
     cover's lane variables and the scalars it lifted), or nil")

  (defvar *const-range-memo* nil
    "hash table caching CONST-RANGE-1 results when *RANGE-FACTS* is nil")

  (defun const-range (x)
    "-> lo, hi of the expression X (a constant's, a field's, a sum's of them ...), or nil when
     unknown; within what *RANGE-FACTS* say of X where a choice's test bounds it"
    (let ((fact (and *range-facts* (consp x) (cdr (assoc x *range-facts* :test #'equal)))))
      (if (null fact)
          (if (and *const-range-memo* (consp x) (null *range-facts*))
              (let ((m (gethash x *const-range-memo*)))
                (if (and m (eq (first m) *uwidth-leaf*) (eq (second m) *field-widths*) (eq (third m) *range-leaf*))
                    (values (fourth m) (fifth m))
                    (multiple-value-bind (lo hi) (const-range-1 x)
                      (memo-keep *const-range-memo* x (list *uwidth-leaf* *field-widths* *range-leaf* lo hi))
                      (values lo hi))))
              (const-range-1 x))
          (multiple-value-bind (lo hi) (const-range-1 x)
            (let ((lo (if (and lo (car fact)) (max lo (car fact)) (or lo (car fact))))
                  (hi (if (and hi (cdr fact)) (min hi (cdr fact)) (or hi (cdr fact)))))
              (and lo hi (values lo hi)))))))

  (defun test-ranges (test truth)
    "-> ((expr lo . hi) ...): what TEST being true (TRUTH) or false says of each expression it
     compares with a constant, through AND, OR and NOT (symexec writes (and p q) as (if p q nil)
     and (or p q) as (if p t q) or (if p p q))"
    (cond ((atom test) nil)
          ((and (eq (car test) 'if) (= (length test) 4))
           (destructuring-bind (p q r) (cdr test)
             (cond ((and (null r) truth) (append (test-ranges p t) (test-ranges q t)))
                   ((and (or (eq q t) (equal q p)) (not truth)) (append (test-ranges p nil) (test-ranges r nil)))
                   (t nil))))
          ((eq (car test) 'and) (and truth (loop for c in (cdr test) append (test-ranges c t))))
          ((eq (car test) 'or) (and (not truth) (loop for c in (cdr test) append (test-ranges c nil))))
          ((eq (car test) 'not) (test-ranges (second test) (not truth)))
          ((and (member (car test) '(> < >= <= =)) (= (length test) 3))
           (destructuring-bind (op a b) test
             ;; the constant on the right; with it on the left the comparison reads the other way
             (when (and (integerp a) (not (integerp b)))
               (psetq a b b a op (case op (> '<) (< '>) (>= '<=) (<= '>=) (t op))))
             (let ((eff (if truth op (case op (> '<=) (< '>=) (>= '<) (<= '>) (t nil)))))
               (cond ((and (integerp b) (consp a))
                      (case eff
                        (> (list (list* a (1+ b) nil)))
                        (>= (list (list* a b nil)))
                        (< (list (list* a nil (1- b))))
                        (<= (list (list* a nil b)))
                        (= (list (list* a b b)))
                        (t nil)))
                     ((and (member eff '(< <=))
                           (consp b) (eq (car b) '-) (= (length b) 3) (integerp (second b)))
                      (let* ((n (second b)) (x (third b))
                             (hi (if (eq eff '<) (1- n) n)))
                        (list (list* (list '+ x a) nil hi)
                              (list* (list '+ a x) nil hi))))
                     (t nil)))))
          (t nil)))

  (defun range-assume (x)
    "X with each sum or difference in it that is never negative where it stands, by the tests
     of the choices of X around it (TEST-RANGES), and whose width is not known without them,
     written (wrap w ...), w the width of its largest value there. The same value for every
     input: the wrap changes nothing in the branch it stands in, and the other branch does not
     read it. So a cover that reads one expression at a time knows the width a path gives"
    (cond ((or (atom x) (eq (car x) 'quote)) x)
          ((and (eq (car x) 'if) (= (length x) 4))
           ;; the test stands in the branch around this choice: read under that branch's facts
           (list 'if (range-assume (second x))
                 (let ((*range-facts* (append (test-ranges (second x) t) *range-facts*))) (range-assume (third x)))
                 (let ((*range-facts* (append (test-ranges (second x) nil) *range-facts*))) (range-assume (fourth x)))))
          ;; a sum already written with a width keeps it (the form this function makes)
          ((and (eq (car x) 'wrap) (integerp (second x)) (consp (third x)) (member (car (third x)) '(+ -)))
           (list 'wrap (second x) (cons (car (third x)) (mapcar #'range-assume (cdr (third x))))))
          (t (let ((y (cons (car x) (mapcar #'range-assume (cdr x)))))
               (if (and *range-facts* (member (car x) '(+ -)) (not (let ((*range-facts* nil)) (uwidth x))))
                   (multiple-value-bind (lo hi) (const-range x)
                     (if (and lo (>= lo 0)) (list 'wrap (max 1 (integer-length hi)) y) y))
                   y)))))

  (defun const-range-1 (x)
    "CONST-RANGE without the facts of the choices around X"
    (cond ((integerp x) (values x x))
          ((symbolp x)
           (let ((w (cdr (assoc x *field-widths*))))
             (cond (w (values 0 (1- (ash 1 w))))
                   ((and (not (keywordp x)) (constantp x) (integerp (symbol-value x)))
                    (values (symbol-value x) (symbol-value x)))
                   (t (let ((u (and *range-leaf* (funcall *range-leaf* x))))
                        (and u (values 0 (1- (ash 1 u)))))))))
          ((not (consp x)) nil)
          ((and (member (car x) '(:reg :rf :slot aref)) *uwidth-leaf* (funcall *uwidth-leaf* x))
           (let ((u (funcall *uwidth-leaf* x)))
             (values 0 (1- (ash 1 u)))))
          ((and (eq (car x) 'sext) (integerp (second x)))
           (values (- (ash 1 (1- (second x)))) (1- (ash 1 (1- (second x))))))
          ((and (eq (car x) 'wrap) (integerp (second x)))
           (multiple-value-bind (lo hi) (const-range (third x))
             (if (and lo (>= lo 0) (< hi (ash 1 (second x))))
                 (values lo hi)
                 (values 0 (1- (ash 1 (second x)))))))
          ;; a bit, a test as an integer, and a float sign or comparison (0 or 1)
          ((or (member (car x) '(bit-at b2i))
               (and (member (car x) '(fsign flt fle feq funord)) (keywordp (second x))))
           (values 0 1))
          ((and (member (car x) '(bit-field)) (integerp (fourth x)))
           (values 0 (1- (ash 1 (fourth x)))))
          ;; a count of leading zeros of an n-bit value: at most n, at least n less the value's width
          ((and (eq (car x) 'clz) (integerp (second x)))
           (let ((w (uwidth (third x))))
             (values (if (and w (< w (second x))) (- (second x) w) 0) (second x))))
          ((and (eq (car x) 'ash) (integerp (third x)) (>= (third x) 0))
           (multiple-value-bind (lo hi) (const-range (second x))
             (and lo (values (ash lo (third x)) (ash hi (third x))))))
          ;; a nonnegative value shifted left by a count known in a range (a field's: a CR field's
          ;; place): from the least shifted least to the most shifted most
          ((and (eq (car x) 'ash) (not (integerp (third x))))
           (multiple-value-bind (lo hi) (const-range (second x))
             (multiple-value-bind (klo khi) (const-range (third x))
               (and lo klo (>= lo 0) (>= klo 0) (<= khi 64)
                    (values (ash lo klo) (ash hi khi))))))
          ((eq (car x) '+)
           (labels ((clamp-diff-p (term a)
                      ;; a + min(w, n - a) <= n whenever 0 <= a <= n and w >= 0 (BFE/BFI bounds)
                      (and (consp term) (eq (car term) 'if) (= (length term) 4)
                           (consp (second term)) (eq (car (second term)) '<) (= (length (second term)) 3)
                           (let* ((w (second (second term)))
                                  (lim (third (second term))))
                             (and (consp lim) (eq (car lim) '-) (= (length lim) 3)
                                  (integerp (second lim)) (equal (third lim) a)
                                  (equal (third term) w) (equal (fourth term) lim)
                                  (multiple-value-bind (la ha) (const-range a)
                                    (multiple-value-bind (lw hw) (const-range w)
                                      (declare (ignore hw))
                                      (and la lw (>= la 0) (>= lw 0) (<= ha (second lim))
                                           (values la (second lim)))))))))
                    (comp-sum-p (a b)
                      ;; a + (n - a) = n whenever 0 <= a <= n
                      (and (consp b) (eq (car b) '-) (= (length b) 3)
                           (integerp (second b)) (equal (third b) a)
                           (multiple-value-bind (la ha) (const-range a)
                             (and la (>= la 0) (<= ha (second b))
                                  (values (second b) (second b))))))
                    (sum-pair (a b)
                      (or (multiple-value-bind (lc hc) (clamp-diff-p b a)
                            (and lc (return-from sum-pair (values lc hc))))
                          (multiple-value-bind (lc hc) (clamp-diff-p a b)
                            (and lc (return-from sum-pair (values lc hc))))
                          (multiple-value-bind (lc hc) (comp-sum-p a b)
                            (and lc (return-from sum-pair (values lc hc))))
                          (multiple-value-bind (lc hc) (comp-sum-p b a)
                            (and lc (return-from sum-pair (values lc hc))))
                          (when (and (consp b) (eq (car b) 'if) (= (length b) 4))
                            (multiple-value-bind (l1 h1) (sum-pair a (third b))
                              (multiple-value-bind (l2 h2) (sum-pair a (fourth b))
                                (when (and l1 l2) (return-from sum-pair (values (min l1 l2) (max h1 h2)))))))
                          (multiple-value-bind (la ha) (const-range a)
                            (multiple-value-bind (lb hb) (const-range b)
                              (and la lb (values (+ la lb) (+ ha hb))))))))
             (if (= (length (cdr x)) 2)
                 (sum-pair (second x) (third x))
                 (let ((lo 0) (hi 0))
                   (dolist (a (cdr x) (values lo hi))
                     (multiple-value-bind (l h) (const-range a)
                       (unless l (return nil))
                       (incf lo l) (incf hi h)))))))
          ((and (eq (car x) '-) (= (length x) 2))
           (multiple-value-bind (l h) (const-range (second x)) (and l (values (- h) (- l)))))
          ;; a complement: -x - 1 (a mask of alignment, (lognot 15))
          ((and (eq (car x) 'lognot) (= (length x) 2))
           (multiple-value-bind (l h) (const-range (second x)) (and l (values (- -1 h) (- -1 l)))))
          ;; one less or one more: a mask of a field's width, (1- (ash 1 n))
          ((and (member (car x) '(1- 1+)) (= (length x) 2))
           (let ((d (if (eq (car x) '1-) -1 1)))
             (multiple-value-bind (l h) (const-range (second x)) (and l (values (+ l d) (+ h d))))))
          ((eq (car x) '-)
           (multiple-value-bind (lo hi) (const-range (second x))
             (and lo
                  (dolist (a (cddr x) (values lo hi))
                    (multiple-value-bind (l h) (const-range a)
                      (unless l (return nil))
                      (decf lo h) (decf hi l))))))
          ((and (eq (car x) '*) (= (length x) 3))
           (multiple-value-bind (l1 h1) (const-range (second x))
             (multiple-value-bind (l2 h2) (const-range (third x))
               (and l1 l2
                    (let ((c (list (* l1 l2) (* l1 h2) (* h1 l2) (* h1 h2))))
                      (values (reduce #'min c) (reduce #'max c)))))))
          ((member (car x) '(logior logxor))
           (let ((his (loop for a in (cdr x)
                            for (l h) = (multiple-value-list (const-range a))
                            collect (and l (>= l 0) h))))
             (and (every #'identity his)
                  (values 0 (1- (ash 1 (reduce #'max (mapcar #'integer-length his))))))))
          ((eq (car x) 'logand)
           ;; below any operand known to be nonnegative
           (let ((his (loop for a in (cdr x)
                            for (l h) = (multiple-value-list (const-range a))
                            when (and l (>= l 0)) collect h)))
             (and his (values 0 (reduce #'min his)))))
          ((and (eq (car x) 'if) (= (length x) 4))
           (multiple-value-bind (l1 h1) (const-range (third x))
             (multiple-value-bind (l2 h2) (const-range (fourth x))
               (when (and l1 l2)
                 ;; (if (< a b) a b) and (if (> a b) b a) compute min(a, b);
                 ;; (if (< a b) b a) and (if (> a b) a b) compute max(a, b).
                 (let ((c (second x)))
                   (cond ((and (consp c) (= (length c) 3)
                               (or (and (member (car c) '(< <=))
                                        (equal (second c) (third x)) (equal (third c) (fourth x)))
                                   (and (member (car c) '(> >=))
                                        (equal (second c) (fourth x)) (equal (third c) (third x)))))
                          (values (min l1 l2) (min h1 h2)))
                         ((and (consp c) (= (length c) 3)
                               (or (and (member (car c) '(< <=))
                                        (equal (second c) (fourth x)) (equal (third c) (third x)))
                                   (and (member (car c) '(> >=))
                                        (equal (second c) (third x)) (equal (third c) (fourth x)))))
                          (values (max l1 l2) (max h1 h2)))
                         (t (values (min l1 l2) (max h1 h2)))))))))
          (t nil)))

  (defun regs-in-p (x)
    (cond ((and (consp x) (eq (car x) :reg)) t)
          ((consp x) (some #'regs-in-p x))
          (t nil)))

  (defparameter *never-static*
    '(mem-read mem-write wmem-read wmem-write smem-read smem-write le-mem le-store x86-smem x86-sstore)
    "forms whose value is not known when an instruction is translated")

  (defvar *static-leaves* nil
    "forms other than the fields that a pair knows when it translates one instruction word (a decoded
     operand's type, which the word alone gives): STATIC-P counts each one (EQUAL) as static")

  (defvar *static-memo* nil
    "STATIC-P's answers for the forms of the instruction being searched (an EQ hash table, or nil: none
     kept), each with the *FIELD-WIDTHS*, *PURE-FNS*, *NEVER-STATIC* and *STATIC-LEAVES* it was found under")

  (defun static-p (x)
    "is X known when the instruction is translated: built of its fields
     (*FIELD-WIDTHS*, with PC), constants and pure functions of them?"
    (if (and *static-memo* (consp x))
        (let ((m (gethash x *static-memo*)))
          (if (and m (eq (first m) *field-widths*) (eq (second m) *pure-fns*) (eq (third m) *never-static*)
                   (eq (fifth m) *static-leaves*))
              (fourth m)
              (let ((v (static-p-1 x)))
                (memo-keep *static-memo* x (list *field-widths* *pure-fns* *never-static* v *static-leaves*))
                v)))
        (static-p-1 x)))

  (defun static-p-1 (x)
    "STATIC-P, without the memo"
    (cond ((integerp x) t)
          ((member x '(t nil)) t)
          ((symbolp x) (or (and (assoc x *field-widths*) t)
                           (and (not (keywordp x)) (constantp x) (integerp (symbol-value x)))))
          ((atom x) nil)
          ((eq (car x) 'quote) t)
          ((and *static-leaves* (member x *static-leaves* :test #'equal)) t)
          ((or (not (symbolp (car x))) (keywordp (car x))) nil)
          ((member (car x) *never-static*) nil)
          ((member (car x) *pure-fns*) nil)
          ((and (eq (car x) 'byte) (= (length x) 3)) (and (static-p (second x)) (static-p (third x))))
          ;; a choice of static values on a static test (CL's OR and AND expand to it)
          ((and (eq (car x) 'if) (<= 3 (length x) 4)) (every #'static-p (cdr x)))
          (t (and (fboundp (car x)) (every #'static-p (cdr x))))))

  ;; ---- decisions made at translation ----------------------------------------
  ;; A guest instruction's fields are known when it is translated, so every
  ;; test on them is decided then. STATIC-SPLIT lifts the static tests of an
  ;; expression to its top, as a tree of choices, and simplifies each
  ;; branch knowing the test's outcome (a bit of a field compared with
  ;; something else counts as a test of its value): bc's BO bits pick one
  ;; of its shapes, each covered on its own.

  (defun static-decided (x)
    "t, nil, or :unknown: the value of the static test X from the ranges of
     its operands"
    (if (and (consp x) (member (car x) '(< <= > >= = /=)) (= (length x) 3)
             (static-p (second x)) (static-p (third x)))
        (multiple-value-bind (l1 h1) (const-range (second x))
          (multiple-value-bind (l2 h2) (const-range (third x))
            (if (and l1 l2)
                (case (car x)
                  (< (cond ((< h1 l2) t) ((>= l1 h2) nil) (t :unknown)))
                  (<= (cond ((<= h1 l2) t) ((> l1 h2) nil) (t :unknown)))
                  (> (cond ((> l1 h2) t) ((<= h1 l2) nil) (t :unknown)))
                  (>= (cond ((>= l1 h2) t) ((< h1 l2) nil) (t :unknown)))
                  (= (cond ((and (= l1 h1 l2 h2)) t) ((or (< h1 l2) (> l1 h2)) nil) (t :unknown)))
                  (/= (cond ((and (= l1 h1 l2 h2)) nil) ((or (< h1 l2) (> l1 h2)) t) (t :unknown))))
                :unknown)))
        :unknown))

  (defun static-fold (x)
    "X with its choices on constant tests made and static tests the ranges
     decide replaced by their value"
    (cond ((atom x) x)
          ((eq (car x) 'quote) x)
          (t (let ((x (cons (car x) (mapcar #'static-fold (cdr x)))))
               (cond ((and (eq (car x) 'if) (= (length x) 4) (member (second x) '(t nil)))
                      (if (second x) (third x) (fourth x)))
                     ((and (eq (car x) 'not) (member (second x) '(t nil))) (not (second x)))
                     ((and (member (car x) '(< <= > >= = /=)) (= (length x) 3)
                           (integerp (second x)) (integerp (third x)))
                      (and (funcall (car x) (second x) (third x)) t))
                     ((and (eq (car x) 'b2i) (member (second x) '(t nil))) (if (second x) 1 0))
                     ((not (eq (static-decided x) :unknown)) (static-decided x))
                     (t (simp x)))))))

  (defun static-test-of (x)
    "the first static test X decides on: an (if test ...)'s, or (= bit 1)
     for a static bit compared with what is not static; nil when none"
    (cond ((atom x) nil)
          ((eq (car x) 'quote) nil)
          ((and (eq (car x) 'if) (= (length x) 4) (not (member (second x) '(t nil))) (static-p (second x)))
           (second x))
          ((and (member (car x) '(= /=)) (= (length x) 3))
           (flet ((bit-p (y) (and (static-p y) (not (integerp y))
                                  (multiple-value-bind (lo hi) (const-range y) (and lo (= lo 0) (= hi 1))))))
             (cond ((and (bit-p (third x)) (not (static-p (second x)))) `(= ,(third x) 1))
                   ((and (bit-p (second x)) (not (static-p (third x)))) `(= ,(second x) 1))
                   (t (some #'static-test-of (cdr x))))))
          (t (some #'static-test-of (cdr x)))))

  (defun static-assume (x test value)
    "X with TEST known to be VALUE (t or nil); for a test (= b 1), b itself
     is 1 when the test holds, and 0 when it does not only for a bit b (its
     range 0 to 1): a wider b (a shift type of 0 to 4) is then any value but 1"
    (let ((bit (and (consp test) (eq (car test) '=) (eql (third test) 1)
                    (or value
                        (multiple-value-bind (lo hi) (const-range (second test)) (and lo (= lo 0) (= hi 1))))
                    (second test))))
      (labels ((walk (y)
                 (cond ((equal y test) value)
                       ((and bit (equal y bit)) (if value 1 0))
                       ((atom y) y)
                       ((eq (car y) 'quote) y)
                       (t (cons (car y) (mapcar #'walk (cdr y)))))))
        (walk x))))

  (defun saturation-flags-differ (v)
    "V a lane map of saturation flags, (vmap w (lambda (p...) (wrap w (satu-p k x))) a...) or SATS-P's (the wrap
     simplified away or not), k <= w,
     -> the exclusive or of the lanes clamped, (wrap w (satu k x)), and the lanes wrapped, (wrap w x), which is
     nonzero exactly where V is: x out of the clamp's range [lo, hi] is not lo or hi modulo 2^w where x's own
     range (its lanes w-bit numbers, CONST-RANGE) stays within (lo - 2^w, hi + 2^w); nil otherwise"
    (let ((p (vmap-parts v)))
      (when p
        (destructuring-bind (w params body args) p
          (let ((flag (if (and (consp body) (eq (car body) 'wrap) (eql (second body) w)) (third body) body)))
            (when (and (consp flag) (member (car flag) '(satu-p sats-p)) (= (length flag) 3) (integerp (second flag))
                       (<= (second flag) w))
              (let* ((k (second flag)) (x (third flag))
                     (lo (if (eq (car flag) 'satu-p) 0 (- (ash 1 (1- k)))))
                     (hi (if (eq (car flag) 'satu-p) (1- (ash 1 k)) (1- (ash 1 (1- k))))))
                (multiple-value-bind (xl xh)
                    (let ((*field-widths* (append (mapcar (lambda (q) (cons q w)) params) *field-widths*))
                          (*range-facts* nil))
                      (const-range x))
                  (when (and xl (> xl (- lo (ash 1 w))) (< xh (+ hi (ash 1 w))))
                    `(logxor (vmap ,w (lambda ,params (wrap ,w (,(if (eq (car flag) 'satu-p) 'satu 'sats) ,k ,x))) ,@args)
                             (vmap ,w (lambda ,params (wrap ,w ,x)) ,@args)))))))))))

  ;; ---- fields of one value, moved and summed ---------------------------------------------
  ;; A description that assembles a value field by field (a float's sign, exponent and fraction, each
  ;; read off another value, moved and or'ed in) reads the same bits a cover could take in one go: two
  ;; fields of one value, adjacent there and moved by the same count, are one field moved; a constant
  ;; added to a field before it is moved is a constant added after; an or of values that share no bit
  ;; is their sum. FIELD-SUM-ALTERNATIVES spells such a sum with its fields merged, and
  ;; FIELD-MOVE-ALTERNATIVES a field moved as one mask and one shift. Both are identities on integers.

  (defun field-of (x)
    "X as a field (source position size): (bit-field v p s), (bit-at v p), (ldb (byte s p) v), (wrap s v);
     nil when it is none"
    (cond ((atom x) nil)
          ((and (eq (car x) 'bit-field) (= (length x) 4) (integerp (third x)) (integerp (fourth x))
                (>= (third x) 0) (> (fourth x) 0))
           (list (second x) (third x) (fourth x)))
          ((and (eq (car x) 'bit-at) (= (length x) 3) (integerp (third x)) (>= (third x) 0))
           (list (second x) (third x) 1))
          ((and (eq (car x) 'ldb) (= (length x) 3) (consp (second x)) (eq (car (second x)) 'byte)
                (integerp (second (second x))) (integerp (third (second x))) (> (second (second x)) 0)
                (>= (third (second x)) 0))
           (list (third x) (third (second x)) (second (second x))))
          ((and (eq (car x) 'wrap) (= (length x) 3) (integerp (second x)) (> (second x) 0))
           (list (third x) 0 (second x)))
          (t nil)))

  (defun field-low-zeros (x)
    "how many low bits of X are 0 whatever its operands' values (at most 4096)"
    (cond ((integerp x) (if (zerop x) 4096 (1- (integer-length (logand x (- x))))))
          ((atom x) 0)
          ((and (eq (car x) 'ash) (= (length x) 3) (integerp (third x)) (>= (third x) 0))
           (min 4096 (+ (field-low-zeros (second x)) (third x))))
          ((and (member (car x) '(+ - logior logxor)) (cdr x)) (reduce #'min (mapcar #'field-low-zeros (cdr x))))
          ((and (eq (car x) 'logand) (cdr x)) (reduce #'max (mapcar #'field-low-zeros (cdr x))))
          ((and (eq (car x) 'if) (= (length x) 4)) (min (field-low-zeros (third x)) (field-low-zeros (fourth x))))
          (t 0)))

  (defun bits-below-p (q p)
    "is Q a value of no more bits than P has 0 at its bottom (so that Q or'ed with P is their sum)?"
    (let ((u (or (uwidth q) (multiple-value-bind (lo hi) (const-range q) (and lo (>= lo 0) (integer-length hi))))))
      (and u (<= u (field-low-zeros p)))))

  (defun disjoint-bits-p (p q)
    (or (bits-below-p q p) (bits-below-p p q)))

  (defun field-sum-terms (x shift)
    "X moved left by SHIFT as a sum: -> its terms ((form . shift) ...) and its constant"
    (let ((terms nil) (k 0))
      (labels ((walk (x s)
                 (cond ((integerp x) (incf k (ash x s)))
                       ((and (consp x) (eq (car x) '+) (cdr x)) (dolist (y (cdr x)) (walk y s)))
                       ((and (consp x) (eq (car x) '-) (= (length x) 3) (integerp (third x)))
                        (walk (second x) s) (decf k (ash (third x) s)))
                       ((and (consp x) (eq (car x) 'ash) (= (length x) 3) (integerp (third x)) (>= (third x) 0))
                        (walk (second x) (+ s (third x))))
                       ((and (consp x) (eq (car x) 'logior) (cddr x)
                             (loop for (a . rest) on (cdr x) always (every (lambda (b) (disjoint-bits-p a b)) rest)))
                        (dolist (y (cdr x)) (walk y s)))
                       (t (push (cons x s) terms)))))
        (walk x shift))
      (values (nreverse terms) k)))

  (defun field-merge (terms)
    "TERMS ((form . shift) ...) with each two fields of one value that lie next to each other there, and are
     moved by the same count, one field -> the terms, and whether two were merged"
    (let ((merged nil))
      (loop
        (let ((hit nil))
          (loop for a in terms until hit
                do (let ((fa (field-of (car a))))
                     (when fa
                       (loop for b in terms until hit
                             do (let ((fb (field-of (car b))))
                                  (when (and fb (not (eq a b)) (equal (first fa) (first fb))
                                             (= (second fb) (+ (second fa) (third fa)))
                                             (= (cdr b) (+ (cdr a) (third fa))))
                                    (setq hit (list a b (cons `(bit-field ,(first fa) ,(second fa) ,(+ (third fa) (third fb)))
                                                              (cdr a))))))))))
          (if hit
              (setq merged t terms (substitute (third hit) (first hit) (remove (second hit) terms :test #'eq) :test #'eq))
              (return (values terms merged)))))))

  (defun field-sum-alternatives (expr)
    "EXPR, a sum or an or of moved values, with the fields of one value it moves next to each other merged
     (FIELD-MERGE): the merged fields, the other terms and the constant summed; an or whose operands share
     bits keeps them out of the sum, an or of what is left. Nil when no two fields merge"
    (when (and (consp expr) (member (car expr) '(+ logior ash -)))
      (flet ((spell (terms k)
               (let ((parts (append (mapcar (lambda (tm) (if (eql (cdr tm) 0) (car tm) `(ash ,(car tm) ,(cdr tm)))) terms)
                                    (if (zerop k) nil (list k)))))
                 (cond ((null parts) 0)
                       ((null (cdr parts)) (car parts))
                       (t (reduce (lambda (a b) (list '+ a b)) parts))))))
        (let ((out nil))
          (multiple-value-bind (terms k) (field-sum-terms expr 0)
            (multiple-value-bind (m merged) (field-merge terms)
              (when merged (push (spell m k) out))))
          ;; an or of more than two operands, some of which share bits: a group of them that share none
          ;; summed, or'ed with the rest
          (when (and (eq (car expr) 'logior) (cdddr expr) (null out))
            (let ((ops (cdr expr)))
              (dolist (a ops)
                (let ((group (list a)))
                  (dolist (b ops)
                    (when (and (not (eq a b)) (every (lambda (c) (disjoint-bits-p b c)) group))
                      (setq group (append group (list b)))))
                  (when (and (cdr group) (< (length group) (length ops)) (null out))
                    (multiple-value-bind (terms k) (field-sum-terms (cons '+ group) 0)
                      (multiple-value-bind (m merged) (field-merge terms)
                        (when merged
                          (push (reduce (lambda (x y) (list 'logior x y))
                                        (append (remove-if (lambda (c) (member c group :test #'eq)) ops)
                                                (list (spell m k))))
                                out)))))))))
          out))))

  (defun field-move-alternatives (expr)
    "(ash F n), F a field of size s at p of V and n >= 0: V masked where the field is, then moved by n - p;
     or V moved by n - p, then masked where the field lands"
    (when (and (consp expr) (eq (car expr) 'ash) (= (length expr) 3) (integerp (third expr)) (>= (third expr) 0))
      (let ((f (field-of (second expr))) (n (third expr)))
        (when (and f (not (eq (car (second expr)) 'wrap)))
          (destructuring-bind (v p s) f
            (let ((mask (1- (ash 1 s))))
              (list (cond ((= n p) `(logand ,v ,(ash mask p)))
                          ((> n p) `(ash (logand ,v ,(ash mask p)) ,(- n p)))
                          (t `(logand (ash ,v ,(- n p)) ,(ash mask n)))))))))))

  (defun choice-common-alternatives (expr)
    "(if c A B) where A and B are sums, ors or exclusive ors with an operand in common (or one of them that
     operand): the operation of that operand and the choice of the rest, 0 for an arm it is all of"
    (when (and (consp expr) (eq (car expr) 'if) (= (length expr) 4))
      (destructuring-bind (c a0 b0) (cdr expr)
        ;; an arm cut to n bits (a lane's body), the other one too or of n bits at most: the choice of the
        ;; arms as they are, cut
        (let* ((n (some (lambda (x) (and (consp x) (eq (car x) 'wrap) (integerp (second x)) (second x))) (list a0 b0)))
               (ok (or (null n)
                       (every (lambda (x) (if (and (consp x) (eq (car x) 'wrap) (integerp (second x)))
                                              (eql (second x) n)
                                              (let ((u (uwidth x))) (and u (<= u n)))))
                              (list a0 b0))))
               (a (if (and n (consp a0) (eq (car a0) 'wrap)) (third a0) a0))
               (b (if (and n (consp b0) (eq (car b0) 'wrap)) (third b0) b0)))
        (when ok
        (labels ((ops-of (x op) (if (and (consp x) (eq (car x) op) (cdr x))
                                    (mapcan (lambda (y) (ops-of y op)) (cdr x))
                                    (list x)))
                 (rest-of (ops x op)
                   (let ((r (remove x ops :test #'equal :count 1)))
                     (cond ((null r) 0) ((null (cdr r)) (car r)) (t (reduce (lambda (p q) (list op p q)) r))))))
          (let ((out nil))
            (dolist (op '(+ logior logxor) out)
              (let ((as (ops-of a op)) (bs (ops-of b op)))
                (when (or (cdr as) (cdr bs))
                  (let ((x (find-if (lambda (y) (member y bs :test #'equal)) as)))
                    (when x
                      (push (let ((y (list op x (list 'if c (rest-of as x op) (rest-of bs x op)))))
                              (if n (list 'wrap n y) y))
                            out)))))))))))))

  (defun vocabulary-alternatives (expr kind)
    "other spellings of EXPR as a 64-bit register operand (KIND :i64) or a
     128-bit vector operand (KIND :v128), identities of the core vocabulary
     true on any host (a pair's *ALTERNATIVES*)"
    (cond
      ((and (eq kind :v128) (consp expr))
       (let ((out nil))
         (when (and (not (member (car expr) '(wrap :reg :rf :slot))) (uwidth expr) (<= (uwidth expr) 128))
           (push `(wrap 128 ,expr) out))
         (when (and (member (car expr) '(logand logior logxor)) (= (length expr) 3))
           (push (list (car expr) (third expr) (second expr)) out))
         ;; a complement of the register is an exclusive or with all ones (VMX's vnor)
         (when (and (eq (car expr) 'wrap) (eql (second expr) 128) (consp (third expr))
                    (eq (car (third expr)) 'lognot) (= (length (third expr)) 2))
           (push `(logxor ,(second (third expr)) ,(1- (ash 1 128))) out))
         ;; a lane map that only moves whole lanes (each lane a register's lane at an index its own index
         ;; computes, chosen by tests of that index: VMX's merges) moves bytes: byte j of element l (the
         ;; index vector numbers elements from the top, as big-endian lanes) is byte j of the lane it
         ;; reads, that lane's little-endian byte n - 1 - j, so the map at 8 bits is a byte gather (PSHUFB).
         ;; A lane may be the low bits of a wider lane (VMX's packs modulo), the lane of the map's width at
         ;; the index scaled; that index is read modulo the wider lanes' count, so that it stays in the
         ;; register in the lanes the other branch takes (it is in range where it is read)
         (let ((p (vmap-parts expr)))
           (when (and p (member (first p) '(8 16 32 64)) (= (length (second p)) 1) (= (length (fourth p)) 1)
                      (eql (first (fourth p)) (let ((k (floor 128 (first p))))
                                                (loop for i below k sum (ash (- k 1 i) (* (first p) i))))))
             (let* ((w (first p)) (n (floor w 8)) (l (first (second p)))
                    (lane (if (= n 1) l `(ash ,l ,(- (1- (integer-length n)))))) (ok t) (wider nil))
               (labels ((leaf (x)
                          ;; (wrap w (lane-le W R E)), W a multiple of w; (lane-le w R E) too
                          (let ((y (if (and (consp x) (eq (car x) 'wrap) (eql (second x) w)) (third x) x)))
                            (and (consp y) (eq (car y) 'lane-le) (integerp (second y)) (= (length y) 4)
                                 (= (mod (second y) w) 0) (or (eql (second y) w) (not (eq y x)))
                                 (not (mentions-p (third y) (list l))) y)))
                        (walk (x)
                          (cond ((leaf x)
                                 (let* ((y (leaf x)) (big (second y)) (e (subst lane l (fourth y)))
                                        (ew (if (= big w) e
                                                (progn (setq wider t)
                                                       `(* ,(floor big w) (logand ,e ,(1- (floor 128 big))))))))
                                   `(wrap 8 (lane-le 8 ,(third y)
                                                     ,(if (= n 1) ew `(+ (* ,n ,ew) (- ,(1- n) (logand ,l ,(1- n)))))))))
                                ((and (consp x) (eq (car x) 'if) (= (length x) 4))
                                 (list 'if (subst lane l (second x)) (walk (third x)) (walk (fourth x))))
                                (t (setq ok nil) x))))
                 (let ((body (walk (third p))))
                   ;; a map of bytes that reads only bytes is already that gather
                   (when (and ok (or (> w 8) wider))
                     (push (simp `(vmap 8 (lambda (,l) ,body) ,(loop for i below 16 sum (ash (- 15 i) (* 8 i)))))
                           out)))))))
         ;; a lane map of narrower lanes sign-extended (VMX's unpacks) is the map of bytes that puts each
         ;; narrow lane at the top of its lane, then each lane shifted down arithmetically by the difference
         ;; (PSHUFB, then PSRAW or PSRAD): byte j < nv of element l (big-endian numbering, as the index
         ;; vector's) is the narrow element's byte j, its lane's little-endian byte nv - 1 - j; the rest 0
         ;; (the index read modulo nv there, so that it stays in the register in every lane)
         (let ((p (vmap-parts expr)))
           (when (and p (member (first p) '(16 32)) (= (length (second p)) 1) (= (length (fourth p)) 1)
                      (eql (first (fourth p)) (let ((k (floor 128 (first p))))
                                                (loop for i below k sum (ash (- k 1 i) (* (first p) i))))))
             (let* ((w (first p)) (l (first (second p))) (body (third p))
                    (inner (if (and (consp body) (eq (car body) 'wrap) (eql (second body) w)) (third body) body)))
               (when (and (consp inner) (eq (car inner) 'sext) (integerp (second inner)) (< (second inner) w)
                          (member (second inner) '(8 16))
                          (consp (third inner)) (eq (car (third inner)) 'lane-le)
                          (eql (second (third inner)) (second inner)) (= (length (third inner)) 4)
                          (not (mentions-p (third (third inner)) (list l))))
                 (let* ((v (second inner)) (r (third (third inner))) (e (fourth (third inner)))
                        (n (floor w 8)) (nv (floor v 8))
                        (elem `(ash ,l ,(- (1- (integer-length n))))) (j `(logand ,l ,(1- n)))
                        (bytes `(vmap 8 (lambda (,l) (if (< ,j ,nv)
                                                         (wrap 8 (lane-le 8 ,r (+ (* ,nv ,(subst elem l e)) (- ,(1- nv) (logand ,j ,(1- nv))))))
                                                         0))
                                      ,(loop for i below 16 sum (ash (- 15 i) (* 8 i))))))
                   (push (simp `(vmap ,w (lambda (,l) (wrap ,w (ash (sext ,w ,l) ,(- (- w v))))) ,bytes)) out))))))
         ;; lift static immediates inside a vmap into splatted 128-bit vector operands
         (when (and (eq (car expr) 'vmap) *field-widths*
                    (let ((p (vmap-parts expr)))
                      (and p (mentions-p (third p) (mapcar #'car *field-widths*)))))
           (let ((lifted (simp (lift-immediates expr (mapcar #'car *field-widths*) *field-widths*))))
             (unless (equal lifted expr) (push lifted out))))
         ;; two quadwords side by side, as the unpacks and PINSRQ write it: a 64-bit value at bit 64 or'd
         ;; with one below 2^64 (the SPU's doubles' flags, one slice's in each half of the FPSCR)
         (when (and (eq (car expr) 'logior) (= (length expr) 3))
           (flet ((high (x) (and (consp x) (eq (car x) 'ash) (eql (third x) 64)
                                 (let ((u (uwidth (second x)))) (and u (<= u 64)))
                                 (second x)))
                  (low (x) (let ((u (uwidth x))) (and u (<= u 64)))))
             (let ((h (or (high (second expr)) (high (third expr))))
                   (l (if (high (second expr)) (third expr) (second expr))))
               (when (and h (low l))
                 (push `(wrap 128 (dpb (wrap 64 ,h) (byte 64 64) (dpb (wrap 64 ,l) (byte 64 0) 0))) out)))))
         ;; and one alone at bit 64
         (when (and (eq (car expr) 'ash) (eql (third expr) 64) (let ((u (uwidth (second expr)))) (and u (<= u 64))))
           (push `(wrap 128 (dpb (wrap 64 ,(second expr)) (byte 64 64) (dpb (wrap 64 0) (byte 64 0) 0))) out))
         ;; 128-bit bit-insert into 0 at bit 0 is just the wrapped value (MOVD/MOVQ xmm, r)
         (when (and (eq (car expr) 'dpb) (consp (third expr)) (eq (car (third expr)) 'byte)
                    (eql (third (third expr)) 0) (eql (fourth expr) 0) (integerp (second (third expr))))
           (push (simp `(wrap ,(second (third expr)) ,(second expr))) out))
         (nreverse out)))
      ((and (eq kind :k64) (consp expr))
       (flet ((w16 (x)
                (cond ((integerp x) (logand x #xFFFF))
                      ((and (consp x) (eq (car x) 'wrap) (eql (second x) 16)) x)
                      (t (list 'wrap 16 x)))))
         (let ((out nil))
           (when (and (not (member (car expr) '(wrap :reg :rf :slot :fpr))) (uwidth expr) (<= (uwidth expr) 64))
             (push `(wrap 64 ,expr) out)
             (when (< (uwidth expr) 64) (push `(wrap ,(uwidth expr) ,expr) out))
             (when (< (uwidth expr) 16) (push `(wrap 16 ,expr) out)))
           (when (and (eq (car expr) 'wrap) (eql (second expr) 16) (consp (third expr))
                      (member (car (third expr)) '(logand logior logxor)) (= (length (third expr)) 3))
             (let* ((op (car (third expr))) (a (second (third expr))) (b (third (third expr)))
                    (a16 (w16 a)) (b16 (w16 b)))
               (push (list op a16 b16) out)))
           (when (and (member (car expr) '(logand logior logxor)) (> (length expr) 3))
             (push (reduce (lambda (a b) (list (car expr) a b)) (cdr expr)) out))
           (when (and (member (car expr) '(logand logior logxor)) (= (length expr) 3))
             (let* ((a (second expr)) (b (third expr)) (a16 (w16 a)) (b16 (w16 b)))
               (push (list (car expr) b a) out)
               (unless (and (equal a a16) (equal b b16))
                 (push (list (car expr) a16 b16) out))))
           (when (and (eq (car expr) 'lognot) (= (length expr) 2))
             (push `(wrap 16 (lognot ,(w16 (second expr)))) out))
           out)))
      ((and (eq kind :i64) (consp expr))
       (let ((out nil))
         (when (and (not (member (car expr) '(wrap :reg :rf :slot :fpr))) (uwidth expr) (<= (uwidth expr) 64))
           (push `(wrap 64 ,expr) out)
           (when (< (uwidth expr) 64) (push `(wrap ,(uwidth expr) ,expr) out)))
         ;; a mask below 2^64 reads its operand modulo 2^64 (a sum of two
         ;; words, whose width UWIDTH does not give)
         (when (and (eq (car expr) 'logand) (= (length expr) 3) (integerp (third expr))
                    (<= 0 (third expr)) (< (third expr) (ash 1 64))
                    (not (and (consp (second expr)) (eq (car (second expr)) 'wrap))))
           (push `(logand (wrap 64 ,(second expr)) ,(third expr)) out))
         (when (and (member (car expr) '(+ logand logior logxor)) (> (length expr) 3))
           (push (reduce (lambda (a b) (list (car expr) a b)) (cdr expr)) out))
         ;; ROTL32 doubled into 64 bits (Book I's rotl32x), masked: the
         ;; 32-bit rotate itself when the mask is within the low word
         (when (and (eq (car expr) 'logand) (= (length expr) 3) (static-p (third expr))
                    (consp (second expr)) (eq (car (second expr)) 'logior) (= (length (second expr)) 3))
           (let ((hi (second (second expr))) (lo (third (second expr))))
             (when (and (consp hi) (eq (car hi) 'ash) (eql (third hi) 32) (equal (second hi) lo)
                        (eql (uwidth lo) 32))
               (push `(if (= (ash ,(third expr) -32) 0) (logand ,lo ,(third expr)) ,expr) out))))
         ;; a narrow value as a mask (AND r/m64, r64 with the mask loaded, or PEXTRD on a shifted v128)
         (when (and (eq (car expr) 'wrap) (integerp (second expr)) (< 0 (second expr) 64)
                    (not (static-p (third expr))) (uwidth (third expr)) (<= (uwidth (third expr)) 128)
                    (not (and (consp (third expr)) (eq (car (third expr)) 'logand))))
           (push `(logand ,(third expr) ,(1- (ash 1 (second expr)))) out))
         ;; the low bits of a value of any width (an address of a declared space, taken to its
         ;; bits): the mask of its low 64
         (when (and (eq (car expr) 'wrap) (integerp (second expr)) (< 0 (second expr) 64)
                    (not (static-p (third expr)))
                    (not (and (uwidth (third expr)) (<= (uwidth (third expr)) 128))))
           (push `(logand (wrap 64 ,(third expr)) ,(1- (ash 1 (second expr)))) out))
         ;; a mask of a value of any width reads its low 64 bits only: the register
         ;; holding (wrap 64 value) masked (the sum of an address, taken to a quadword)
         (when (and (eq (car expr) 'logand) (= (length expr) 3))
           (destructuring-bind (a b) (cdr expr)
             (flet ((bounded (x) (let ((w (uwidth x))) (and w (<= w 64))))
                    (open-p (x) (and (not (static-p x)) (not (uwidth x)))))
               (cond ((and (bounded b) (open-p a)) (push `(logand (wrap 64 ,a) ,b) out))
                     ((and (bounded a) (open-p b)) (push `(logand ,a (wrap 64 ,b)) out))))))
         ;; a bit field within the low 64 bits of a wider value is that field of its low 64 bits (VMX's
         ;; octet shifts count by bits of a vector register's last byte)
         (when (and (eq (car expr) 'bit-field) (= (length expr) 4) (integerp (third expr)) (integerp (fourth expr))
                    (<= (+ (third expr) (fourth expr)) 64)
                    (let ((u (uwidth (second expr)))) (or (null u) (> u 64))))
           (push `(bit-field (wrap 64 ,(second expr)) ,(third expr) ,(fourth expr)) out))
         ;; the low w bits of a mask read the low w bits of each operand, so each as a w-bit value: a
         ;; sum masked by a negative constant (a vector's aligned address, (wrap 32 (logand (+ ra rb)
         ;; (lognot 15))), which the rule above leaves: -16 is no bounded value)
         (when (and (eq (car expr) 'wrap) (integerp (second expr)) (<= (second expr) 64)
                    (consp (third expr)) (eq (car (third expr)) 'logand) (= (length (third expr)) 3))
           (let ((w (second expr)))
             (flet ((narrow (x)
                      ;; an operand already wrapped to w bits or fewer is its own low w bits, whatever UWIDTH says
                      ;; of it (a whole register's leaf answers 128): wrapped again, each spelling would make one
                      ;; more, a cover that never ends (#781)
                      (if (or (static-p x) (let ((u (uwidth x))) (and u (<= u w)))
                              (and (consp x) (eq (car x) 'wrap) (integerp (second x)) (<= (second x) w)))
                          x
                          `(wrap ,w ,x))))
               (let ((alt `(wrap ,w (logand ,(narrow (second (third expr))) ,(narrow (third (third expr)))))))
                 (unless (equal alt expr) (push alt out))))))
         ;; a count of leading zeros reads its operand's low n bits: of a wider value (a 64-bit register
         ;; counted as a word), those bits
         (when (and (eq (car expr) 'clz) (= (length expr) 3) (integerp (second expr)) (not (static-p (third expr)))
                    (not (let ((w (uwidth (third expr)))) (and w (<= w (second expr))))))
           (push `(clz ,(second expr) (wrap ,(second expr) ,(third expr))) out))
         ;; the high part of a wider value: (wrap k (ash x (- p))) reads x's bits p to p+k-1, which are
         ;; x's low k+p bits shifted down (the high word of a product of two words)
         (when (and (eq (car expr) 'wrap) (integerp (second expr)) (consp (third expr)) (eq (car (third expr)) 'ash)
                    (= (length (third expr)) 3) (integerp (third (third expr))) (< (third (third expr)) 0))
           (let* ((k (second expr)) (x (second (third expr))) (n (third (third expr))) (w (- k n)))
             (when (and (<= w 64) (not (static-p x)) (not (let ((u (uwidth x))) (and u (<= u w)))))
               (push `(ash (wrap ,w ,x) ,n) out))))
         ;; and the signed one: (sext k (ash x (- p))) is x's low k+p bits, read as signed, shifted down
         ;; (the high word of a product of two signed words: IMUL, then SAR)
         (when (and (eq (car expr) 'wrap) (eql (second expr) 64) (consp (third expr)) (eq (car (third expr)) 'sext)
                    (integerp (second (third expr))) (consp (third (third expr)))
                    (eq (car (third (third expr))) 'ash) (= (length (third (third expr))) 3)
                    (integerp (third (third (third expr)))) (< (third (third (third expr))) 0))
           (let* ((k (second (third expr))) (sh (third (third expr))) (x (second sh)) (n (third sh)) (w (- k n)))
             (when (and (<= w 64) (not (static-p x)))
               (push `(wrap 64 (ash (sext ,w (wrap ,w ,x)) ,n)) out))))
         ;; a signed value narrower than the register, shifted: the register that holds it sign-extended
         ;; (a word shifted right algebraically: MOVSXD, then SAR)
         (when (and (eq (car expr) 'wrap) (eql (second expr) 64) (consp (third expr)) (eq (car (third expr)) 'ash)
                    (= (length (third expr)) 3) (consp (second (third expr))) (eq (car (second (third expr))) 'sext)
                    (integerp (second (second (third expr)))) (< (second (second (third expr))) 64)
                    (not (static-p (third (second (third expr))))))
           (push `(wrap 64 (ash (sext 64 (wrap 64 ,(second (third expr)))) ,(third (third expr)))) out))
         ;; a rotate by a count known when the code runs: the value shifted up by the count and down by
         ;; the rest, n - count (n for a count of 0, where a shift of the n-bit value in a wider register
         ;; gives 0), cut to n bits. The count is at most n - 1 (its width says so): ROTL takes it modulo n
         (when (and (eq (car expr) 'rotl) (= (length expr) 4) (integerp (second expr)) (<= (second expr) 64)
                    (not (static-p (fourth expr))))
           (let* ((n (second expr)) (x (third expr)) (c (fourth expr)) (cw (uwidth c))
                  (v (if (let ((u (uwidth x))) (and u (<= u n))) x `(wrap ,n ,x)))
                  ;; the register the count is the low bits of, when it is written so
                  (r (if (and (consp c) (eq (car c) 'bit-field) (eql (third c) 0) (eql (fourth c) 6)
                              (let ((u (uwidth (second c)))) (and u (<= u 64))))
                         (second c)
                         c)))
             (when (and cw (<= (ash 1 cw) n))
               (push (if (= n 64)
                         ;; in a 64-bit register the shifts take their counts modulo 64: down by -count
                         `(logior (wrap 64 (ash ,v ,c)) (ash ,v (- (bit-field (wrap 64 (- ,r)) 0 6))))
                         `(wrap ,n (logior (wrap 64 (ash ,v ,c)) (ash ,v (- (- ,n ,c))))))
                     out))))
         ;; and a rotate the other way: the value shifted down by the count, or'ed with its low n bits
         ;; shifted up by n - count (none for a count of 0, where the shift up by n leaves no bit of the
         ;; n): no wrap of the whole, which a cover would make a move of its own; the count at most n - 1
         (when (and (eq (car expr) 'rotr) (= (length expr) 4) (integerp (second expr)) (<= (second expr) 64)
                    (not (static-p (fourth expr))))
           (let* ((n (second expr)) (x (third expr)) (c (fourth expr)) (cw (uwidth c))
                  (v (if (let ((u (uwidth x))) (and u (<= u n))) x `(wrap ,n ,x)))
                  (r (if (and (consp c) (eq (car c) 'bit-field) (eql (third c) 0) (eql (fourth c) 6)
                              (let ((u (uwidth (second c)))) (and u (<= u 64))))
                         (second c)
                         c)))
             (when (and cw (<= (ash 1 cw) n))
               (push (if (= n 64)
                         `(logior (ash ,v (- ,c)) (wrap 64 (ash ,v (bit-field (wrap 64 (- ,r)) 0 6))))
                         `(logior (ash ,v (- ,c)) (wrap ,n (ash ,v (- ,n ,c)))))
                     out))))
         ;; a bit reversal of a whole number of bytes (under a wrap that keeps its n bits, as a guest's
         ;; result writes it): the bits of each byte reversed by three swaps (neighbouring bits, then pairs,
         ;; then nibbles: each half of a group under its alternating mask moved to the other half), then the
         ;; bytes reversed
         (let ((r (if (and (eq (car expr) 'wrap) (integerp (second expr)) (consp (third expr))
                           (eq (car (third expr)) 'bitrev) (integerp (second (third expr)))
                           (>= (second expr) (second (third expr))))
                      (third expr)
                      expr)))
           (when (and (eq (car r) 'bitrev) (= (length r) 3) (member (second r) '(8 16 32 64)))
             (let* ((n (second r)) (x (third r))
                    (v (if (let ((u (uwidth x))) (and u (<= u n))) x `(wrap ,n ,x))))
               (dolist (k '(1 2 4))
                 (let ((m (loop for i below n when (evenp (floor i k)) sum (ash 1 i))))
                   ;; the half moved up stays within the n bits (the mask's top k bits are 0): a wrap only
                   ;; where a register needs one to hold it, as a cover would make a wrap a move of its own
                   (setq v `(logior (logand (ash ,v ,(- k)) ,m)
                                    ,(if (= n 64) `(wrap 64 (ash (logand ,v ,m) ,k)) `(ash (logand ,v ,m) ,k))))))
               (push (if (= n 8) v `(bswap ,n ,v)) out))))
         ;; a flag that two tests make, (b2i (and p q)) as IF-FORMS writes it: q's flag where p holds
         (when (and (eq (car expr) 'b2i) (= (length expr) 2) (consp (second expr)) (eq (car (second expr)) 'if)
                    (= (length (second expr)) 4) (null (fourth (second expr))))
           (push `(if ,(second (second expr)) (b2i ,(third (second expr))) 0) out))
         ;; a value sign-extended from bit k, masked by a mask never negative and narrower than k bits: the
         ;; value itself masked (the bits such a mask reads are the same in both: the PowerPC's carry of an
         ;; algebraic shift by an immediate)
         (when (and (eq (car expr) 'logand) (= (length expr) 3))
           (flet ((narrow (s m)
                    (and (consp s) (eq (car s) 'sext) (integerp (second s)) (not (static-p (third s)))
                         (multiple-value-bind (lo hi) (const-range m)
                           (and lo hi (>= lo 0) (< hi (ash 1 (second s))))))))
             (cond ((narrow (second expr) (third expr)) (push `(logand ,(third (second expr)) ,(third expr)) out))
                   ((narrow (third expr) (second expr)) (push `(logand ,(second expr) ,(third (third expr))) out)))))
         ;; whether a value has a 1 bit below bit k, k known when the code runs and any k from 64 up
         ;; meaning every bit (what a shift down by k loses: the PowerPC's carry of an algebraic shift),
         ;; as the value with its bits from k up cleared (BMI2's BZHI reads its index so); the value a
         ;; 64-bit pattern or a signed one of 64 bits or fewer, which is 0 when its low 64 bits are
         (when (and (eq (car expr) 'b2i) (= (length expr) 2) (consp (second expr)) (eq (car (second expr)) '/=)
                    (= (length (second expr)) 3) (eql (third (second expr)) 0))
           (let ((e (second (second expr))))
             (when (and (consp e) (eq (car e) 'if) (= (length e) 4) (consp (second e)) (eq (car (second e)) '>=)
                        (eql (third (second e)) 64))
               (let ((k (second (second e))) (v (third e)) (low (fourth e)))
                 (when (and (not (static-p k)) (let ((u (uwidth k))) (and u (<= u 8)))
                            (equal low `(logand ,v (1- (ash 1 ,k))))
                            (or (let ((u (uwidth v))) (and u (<= u 64)))
                                (and (consp v) (eq (car v) 'sext) (integerp (second v)) (<= (second v) 64))))
                   (let ((v64 (if (let ((u (uwidth v))) (and u (<= u 64))) v `(wrap 64 ,v))))
                     (push `(b2i (/= (if (< (wrap 8 ,k) 64)
                                         (wrap 64 (dpb 0 (byte (- 64 (wrap 8 ,k)) (wrap 8 ,k)) ,v64))
                                         ,v64)
                                     0))
                           out)
                     ;; and, k a register's low 7 bits (BZHI's index is 8: srad's), with the mask a shift
                     ;; makes: bit 6 of k set is every bit, else the bits below k's low 6 (SHLX takes its
                     ;; count modulo 64)
                     (when (and (consp k) (eq (car k) 'bit-field) (eql (third k) 0) (eql (fourth k) 7)
                                (let ((u (uwidth (second k)))) (and u (<= u 64))))
                       (let ((r (second k)))
                         (push (simp `(if (= (bit-at ,r 6) 1)
                                          (b2i (/= ,v64 0))
                                          (b2i (/= (logand ,v64 (wrap 64 (- (wrap 64 (ash 1 (bit-field ,r 0 6))) 1))) 0))))
                               out)))))))))
         ;; a 64-bit shift by a count of 7 bits (the PowerPC's doubleword shifts: 64 to 127 shift
         ;; everything out) is the shift by its low 6 bits where bit 6 is clear, else nothing of the value:
         ;; 0, or the sign in every bit for an algebraic shift down
         (let* ((inner (if (and (eq (car expr) 'wrap) (eql (second expr) 64)) (third expr) expr))
                (count (and (consp inner) (eq (car inner) 'ash) (= (length inner) 3) (third inner)))
                (down (and (consp count) (eq (car count) '-) (= (length count) 2)))
                (c7 (if down (second count) count)))
           (when (and (consp c7) (eq (car c7) 'bit-field) (eql (third c7) 0) (eql (fourth c7) 7)
                      (not (static-p (second c7))))
             (let* ((v (second inner)) (r (second c7)) (c6 `(bit-field ,r 0 6))
                    (signed (and (consp v) (eq (car v) 'sext) (eql (second v) 64)))
                    (unsigned (let ((u (uwidth v))) (and u (<= u 64)))))
               (flet ((shift (c) (let ((e `(ash ,v ,(if down `(- ,c) c)))) (if (eq inner expr) e `(wrap 64 ,e)))))
                 (cond ((and down signed (not (eq inner expr)))
                        (push `(if (= (bit-at ,r 6) 1) (wrap 64 (ash ,v -63)) ,(shift c6)) out))
                       ((and unsigned (or down (not (eq inner expr))))
                        (push `(if (= (bit-at ,r 6) 1) 0 ,(shift c6)) out)))))))
         ;; a halfword byte swap: the word's, shifted down (MOVZX, BSWAP r32, SHR)
         (when (and (eq (car expr) 'bswap) (eql (second expr) 16)
                    (uwidth (third expr)) (<= (uwidth (third expr)) 16))
           (push `(ash (bswap 32 ,(third expr)) -16) out))
         (when (and (eq (car expr) 'bit-at) (static-p (third expr)))
           (push `(b2i (= ,expr 1)) out))
         (when (and (eq (car expr) 'dpb) (consp (third expr)) (eq (car (third expr)) 'byte)
                    (integerp (second (third expr))) (static-p (third (third expr))))
           (let ((sz (second (third expr))) (pos (third (third expr))))
             (when (and (uwidth (fourth expr)) (<= (uwidth (fourth expr)) 64))
               (push (simp `(logior (logand ,(fourth expr) (wrap 64 (lognot (ash ,(1- (ash 1 sz)) ,pos))))
                                    (ash (wrap ,sz ,(second expr)) ,pos)))
                     out)
               ;; a bit set where a test holds, else left as it is: the value or'd with the test (VMX's
               ;; sticky VSCR[SAT])
               (let ((v (second expr)) (x (fourth expr)))
                 (when (and (eql sz 1) (integerp pos) (consp v) (eq (car v) 'if) (= (length v) 4) (eql (third v) 1)
                            (equal (fourth v) `(bit-at ,x ,pos)))
                   (push (simp `(logior ,x ,(if (eql pos 0) `(b2i ,(second v)) `(ash (b2i ,(second v)) ,pos)))) out))))))
         ;; a lane map of saturation flags is nonzero where the clamped lanes differ from the lanes wrapped:
         ;; a lane's value is out of the clamp's range exactly where the two differ, as long as the value
         ;; reaches no other number of the range modulo 2^w (a sum or difference of two lanes does not)
         (when (and (eq (car expr) 'b2i) (consp (second expr)) (eq (car (second expr)) '/=)
                    (eql (third (second expr)) 0))
           (let ((differ (saturation-flags-differ (second (second expr)))))
             ;; simplified: the lanes wrapped read as the host's (a sum of two lanes sign-extended, wrapped,
             ;; is their sum)
             (when differ (push (simp `(b2i (/= ,differ 0))) out))))
         ;; a vector's high quadword, masked to the low 64 bits as an extract of a quadword by index writes it
         (when (and (eq (car expr) 'ash) (eql (third expr) -64)
                    (let ((u (uwidth (second expr)))) (and u (< 64 u) (<= u 128))))
           (push `(logand ,expr ,(1- (ash 1 64))) out))
         ;; a vector is nonzero where the or of its two quadwords is
         (when (and (eq (car expr) 'b2i) (consp (second expr)) (eq (car (second expr)) '/=)
                    (eql (third (second expr)) 0)
                    (let ((u (uwidth (second (second expr))))) (and u (< 64 u) (<= u 128))))
           (let ((y (second (second expr))))
             (push `(b2i (/= (logior (wrap 64 ,y) (wrap 64 (ash ,y -64))) 0)) out)))
         ;; a choice whose test bounds what a branch reads: that branch with the widths the test
         ;; gives (RANGE-ASSUME)
         (when (and (eq (car expr) 'if) (= (length expr) 4))
           (let ((r (range-assume expr)))
             (unless (equal r expr) (push r out))))
         ;; a binary64 pattern in a register: the float exact cases (fexact.lisp: the sign is bit
         ;; 63, a zero has no other bit set ...), and a choice on a float test as on its bits
         (dolist (r (fexact-alternatives expr)) (push r out))
         (when (and (eq (car expr) 'if) (= (length expr) 4))
           (let ((spelled (fexact-spell-test (second expr))))
             (when spelled (push `(if ,spelled ,(third expr) ,(fourth expr)) out))))
         (dolist (r (choice-alternatives expr)) (push r out))
         (nreverse out)))
      (t nil)))

  (defun choice-alternatives (expr)
    "a choice on (and p q), (or p q) or (not p), as IF-FORMS writes them,
     as choices on P and Q"
    (when (and (consp expr) (eq (car expr) 'if) (= (length expr) 4) (consp (second expr)))
      (let ((c (second expr)) (a (third expr)) (b (fourth expr)))
        (cond ((and (eq (car c) 'if) (= (length c) 4) (null (fourth c)))    ; (and p q)
               (list `(if ,(second c) (if ,(third c) ,a ,b) ,b)))
              ((and (eq (car c) 'if) (= (length c) 4) (eq (third c) t))     ; (or p q)
               (list `(if ,(second c) ,a (if ,(fourth c) ,a ,b))))
              ((and (eq (car c) 'if) (= (length c) 4) (equal (second c) (third c))) ; (or p q) as (if p p q)
               (list `(if ,(second c) ,a (if ,(fourth c) ,a ,b))))
              ;; and the same as a float test's spelling writes them (FEXACT-SPELL-TEST: a denormal, a signaling
              ;; NaN, an operation's invalid flag, a conversion's of one test)
              ((and (member (car c) '(and or)) (null (cddr c)) (cdr c))
               (list `(if ,(second c) ,a ,b)))
              ((and (eq (car c) 'and) (cddr c))
               (list `(if ,(second c) (if ,(if (cdddr c) (cons 'and (cddr c)) (third c)) ,a ,b) ,b)))
              ((and (eq (car c) 'or) (cddr c))
               (list `(if ,(second c) ,a (if ,(if (cdddr c) (cons 'or (cddr c)) (third c)) ,a ,b))))
              ((eq (car c) 'not) (list `(if ,(second c) ,b ,a)))))))

  (defun float-body (expr)
    "EXPR, core's FSAT of a single or FMIN or FMAX of singles, as the
     comparisons that define it (src/core/shade.lisp), else nil: FSAT 1.0
     above 1.0, the value above +0, else +0 (a NaN, -0); IEEE 754-2019's
     minimum and maximum a NaN if either is (the default NaN), else the
     comparisons, -0 below +0. The cover's alternatives and the prover
     (prove.lisp) read the same body"
    (cond ((and (consp expr) (eq (car expr) 'fsat) (= (length expr) 2))
           (let ((x (second expr)))
             `(if (= (flt :f32 #x3F800000 ,x) 1) #x3F800000 (if (= (flt :f32 0 ,x) 1) ,x 0))))
          ((and (consp expr) (member (car expr) '(fmin fmax)) (eq (second expr) :f32) (= (length expr) 4))
           (destructuring-bind (a b) (cddr expr)
             (let ((lo (if (eq (car expr) 'fmin) a b)) (hi (if (eq (car expr) 'fmin) b a)))
               `(if (fnan-p :f32 ,a) #x7FC00000
                    (if (fnan-p :f32 ,b) #x7FC00000
                        (if (= (flt :f32 ,a ,b) 1) ,lo
                            (if (= (flt :f32 ,b ,a) 1) ,hi
                                (if (= (bit-at ,a 31) 1) ,lo ,hi))))))))
          (t nil)))

  ;; The core's float identities, as a host's alternatives (spv.lisp's scalar host reads them): each an
  ;; IEEE identity of the primitives on a single, true on any host (docs/float.md)
  (defun float-alternatives (expr)
    "other spellings of EXPR, a float form of the core: a float constant
     (FCONST) as its bits; a single's FDAZ or FFTZ wrapped to 32 bits or
     more, the flush; FSAT as its body
     (src/core/shade.lisp); FDAZ and FFTZ of a single as a choice on its
     magnitude, a subnormal (below 2^-126, a NaN not) times 0, the zero of
     its sign, or the same on its bits; FSAT on the bits; a choice on a
     single's class (FNAN-P, FINF-P) as a test of its bits; FMIN and FMAX
     of singles as comparisons and a NaN test; a sum of singles in a
     directed rounding as TwoSum's step (FDIR-SUM32); a choice on (and p
     q), (or p q) or (not p) as choices on P and Q"
    (let ((out nil))
      (when (consp expr)
        ;; a float constant (MUFU.RCP's 1.0): its bits, as a tile's body has them (FLOAT-LITERALS)
        (when (eq (car expr) 'fconst)
          (push (float-literals expr) out))
        (let ((body (float-body expr)))
          (when body (push body out)))
        ;; flushing an integral float (0, >= 1.0, infinity, NaN) leaves it unchanged, and flushing
        ;; an already flushed value is idempotent
        (when (and (member (car expr) '(fdaz fftz)) (member (second expr) '(:f16 :f32 :f64)) (= (length expr) 3)
                   (consp (third expr))
                   (or (and (eq (car (third expr)) 'fround-int) (eq (second (third expr)) (second expr)))
                       (and (member (car (third expr)) '(fdaz fftz)) (eq (second (third expr)) (second expr)))))
          (push (third expr) out))
        ;; an unordered comparison is either operand being NaN; a flushed value's NaN/Inf class
        ;; is the operand's (subnormals flush to zero)
        (when (and (eq (car expr) 'funord) (eq (second expr) :f32) (= (length expr) 4))
          (push `(logior (b2i (fnan-p :f32 ,(third expr))) (b2i (fnan-p :f32 ,(fourth expr)))) out))
        (when (and (member (car expr) '(fnan-p finf-p)) (= (length expr) 3)
                   (consp (third expr)) (member (car (third expr)) '(fdaz fftz))
                   (eq (second (third expr)) (second expr)))
          (push `(,(car expr) ,(second expr) ,(third (third expr))) out))
        ;; flushing a sign-bit modifier on a single commutes with the flush and adds the host's
        ;; output flush (for OpFNegate / FAbs under :flush), both standalone and in a float op's
        ;; flushed operand (whose tile strips the outer FDAZ)
        (labels ((flush-daz-mod (arg)
                   (when (and (consp arg) (eq (car arg) 'fdaz) (eq (second arg) :f32)
                              (= (length arg) 3) (consp (third arg)))
                     (let* ((inner (third arg))
                            (as-daz (lambda (v)
                                      (if (and (consp v) (eq (car v) 'fdaz) (eq (second v) :f32))
                                          v `(fdaz :f32 ,v)))))
                       (cond ((and (eq (car inner) 'wrap) (= (length inner) 3) (eql (second inner) 31))
                              `(fftz :f32 (wrap 31 ,(funcall as-daz (third inner)))))
                             ((and (member (car inner) '(logxor logior)) (= (length inner) 3)
                                   (or (eql (third inner) #x80000000) (eql (second inner) #x80000000)))
                              (let ((x (if (eql (third inner) #x80000000) (second inner) (third inner))))
                                `(fftz :f32 (logxor ,(funcall as-daz (if (eq (car inner) 'logior) `(wrap 31 ,x) x))
                                                    #x80000000))))))))
                 (rewrite-flush-args (form)
                   (let* ((head (and (consp form) (car form)))
                          (n (and (consp form) (cond ((member head '(flt fle feq funord fmin fmax)) 2)
                                                     ((member head '(fadd fsub fmul fdiv ffma fsqrt fround-int fcvt-to-int)) 3)
                                                     (t nil)))))
                     (if (and n (eq (second form) :f32))
                         (let* ((changed nil)
                                (tail (mapcar (lambda (a)
                                                (let ((r (flush-daz-mod a)))
                                                  (if r (progn (setq changed t) `(fdaz :f32 ,r)) a)))
                                              (nthcdr n form))))
                           (when changed (append (subseq form 0 n) tail)))
                         nil))))
          (let ((r (flush-daz-mod expr)))
            (when r
              (push `(fdaz :f32 ,r) out)
              (push r out)))
          (cond ((and (eq (car expr) 'fftz) (eq (second expr) :f32) (= (length expr) 3)
                      (consp (third expr)))
                 (let ((rw (rewrite-flush-args (third expr))))
                   (when rw (push `(fftz :f32 ,rw) out))))
                ((and (eq (car expr) 'fcvt-to-int) (eq (second expr) :f32) (= (length expr) 6))
                 (let ((rw (rewrite-flush-args expr)))
                   (when rw (push rw out))))
                ((and (eq (car expr) 'wrap) (= (length expr) 3) (eql (second expr) 32)
                      (consp (third expr)) (eq (car (third expr)) 'fcvt-to-int))
                 (let ((rw (rewrite-flush-args (third expr))))
                   (when rw (push `(wrap 32 ,rw) out))))
                ((member (car expr) '(flt fle feq funord))
                 (let ((rw (rewrite-flush-args expr)))
                   (when rw (push rw out))))
                ((and (eq (car expr) 'logior) (consp (second expr)) (eq (car (second expr)) 'funord))
                 (let ((a (rewrite-flush-args (second expr)))
                       (b (and (consp (third expr)) (rewrite-flush-args (third expr)))))
                   (when (or a b)
                     (push `(logior ,(or a (second expr)) ,(or b (third expr))) out))))
                ((and (eq (car expr) '-) (= (length expr) 3) (eql (second expr) 1) (consp (third expr)))
                 (let* ((sub (third expr))
                        (rw (cond ((member (car sub) '(feq flt fle funord)) (rewrite-flush-args sub))
                                  ((and (eq (car sub) 'logior) (consp (second sub)) (eq (car (second sub)) 'funord))
                                   (let ((a (rewrite-flush-args (second sub)))
                                         (b (and (consp (third sub)) (rewrite-flush-args (third sub)))))
                                     (when (or a b) `(logior ,(or a (second sub)) ,(or b (third sub))))))
                                  (t nil))))
                   (when rw (push `(- 1 ,rw) out))))))
        ;; a single's flush wrapped to 32 bits or more: the flush, which is its operand (of 32 bits)
        ;; or that operand's sign alone
        (when (and (eq (car expr) 'wrap) (integerp (second expr)) (>= (second expr) 32)
                   (consp (third expr)) (member (car (third expr)) '(fdaz fftz)) (eq (second (third expr)) :f32)
                   (let ((w (uwidth (third (third expr))))) (and w (<= w 32))))
          (push (third expr) out))
        (when (and (member (car expr) '(fdaz fftz)) (eq (second expr) :f32)
                   (not (and (consp (third expr)) (member (car (third expr)) '(fround-int if)))))
          (let ((x (third expr)))
            (push `(if (= (flt :f32 (wrap 31 ,x) #x00800000) 1) (fmul :f32 :rne ,x 0) ,x) out)
            ;; the same on the bits: a magnitude below the smallest normal's is the sign alone
            (push `(if (< (logand ,x #x7FFFFFFF) #x00800000) (logand ,x #x80000000) ,x) out)
            ;; scalar-float Select form (no uint->float bitcast needed; preserves sNaN payloads and -0)
            (push `(if (= (b2i (< (logand ,x #x7FFFFFFF) #x00800000)) 1)
                       (if (= (b2i (>= ,x #x80000000)) 1) #x80000000 0)
                       ,x)
                  out)))
        ;; FSAT on the bits: a negative value (-0 too) or a NaN is +0, 1.0 or more (+inf) is 1.0
        (when (and (eq (car expr) 'fsat) (= (length expr) 2))
          (let ((x (second expr)))
            (push `(if (>= ,x #x80000000) 0 (if (> ,x #x7F800000) 0 (if (>= ,x #x3F800000) #x3F800000 ,x))) out)))
        ;; a choice on a single's class, on its bits: a NaN's magnitude is above the infinity's
        (when (and (eq (car expr) 'if) (= (length expr) 4) (consp (second expr))
                   (member (car (second expr)) '(fnan-p finf-p)) (eq (second (second expr)) :f32))
          (let ((x (third (second expr))))
            (push `(if ,(if (eq (car (second expr)) 'fnan-p)
                            `(> (logand ,x #x7FFFFFFF) #x7F800000)
                            `(= (logand ,x #x7FFFFFFF) #x7F800000))
                       ,(third expr) ,(fourth expr))
                  out)))
        (when (and (eq (car expr) 'fadd) (eq (second expr) :f32) (member (third expr) '(:rtz :rup :rdn))
                   (= (length expr) 5))
          (push (fdir-sum32 (fourth expr) (fifth expr) (third expr)) out))
        ;; (if (fnan-p fmt x) 0 [wrap w] (fcvt-to-int fmt rm x lo hi)): fcvt-to-int already yields 0 for NaN
        (when (and (eq (car expr) 'if) (= (length expr) 4)
                   (consp (second expr)) (eq (car (second expr)) 'fnan-p)
                   (member (second (second expr)) '(:f32 :f64)) (= (length (second expr)) 3)
                   (eql (third expr) 0))
          (let* ((br (fourth expr))
                 (c (if (and (consp br) (eq (car br) 'wrap) (= (length br) 3)) (third br) br)))
            (when (and (consp c) (eq (car c) 'fcvt-to-int) (= (length c) 6)
                       (eq (second c) (second (second expr))) (equal (fourth c) (third (second expr))))
              (push br out))))
        ;; an integral float is never subnormal: FFTZ around FROUND-INT matches :spv-float-flush rounding tiles
        (when (and (eq (car expr) 'fround-int) (eq (second expr) :f32) (= (length expr) 4))
          (push `(fftz :f32 ,expr) out))
        ;; fcvt-to-int in :rne/:rdn/:rup -> :rtz of fround-int; and :f32 :rtz guarded conversion tiles
        (let* ((w (and (eq (car expr) 'wrap) (= (length expr) 3) (integerp (second expr)) (second expr)))
               (c (if w (third expr) expr)))
          (when (and (consp c) (eq (car c) 'fcvt-to-int) (= (length c) 6) (member (second c) '(:f32 :f64)))
            (destructuring-bind (fmt rm a lo hi) (cdr c)
              (when (member rm '(:rne :rdn :rup))
                (let ((r `(fcvt-to-int ,fmt :rtz (fround-int ,fmt ,rm ,a) ,lo ,hi)))
                  (push (if w `(wrap ,w ,r) r) out)))
              (when (and (eq fmt :f32) (eq rm :rtz) (integerp lo) (integerp hi))
                (when (or (and (consp a) (member (car a) '(fround-int fftz)) (eq (second a) :f32))
                          (and (consp a) (eq (car a) 'if) (= (length a) 4)))
                  (let ((r `(fcvt-to-int :f32 :rtz (fdaz :f32 ,a) ,lo ,hi)))
                    (push (if w `(wrap ,w ,r) r) out)))
                ;; inside (fcvt-to-int :f32 :rtz (fdaz :f32 (if cond tbr ebr)) lo hi), inner FDAZ/FFTZ
                ;; on tbr/ebr is redundant and blocks standalone OpSelect on :spv-float-flush
                (when (and (consp a) (eq (car a) 'fdaz) (eq (second a) :f32) (= (length a) 3)
                           (consp (third a)) (eq (car (third a)) 'if) (= (length (third a)) 4))
                  (flet ((strip1 (v)
                           (if (and (consp v) (member (car v) '(fdaz fftz)) (eq (second v) :f32) (= (length v) 3))
                               (third v)
                               v)))
                    (let* ((sel (third a))
                           (tbr (strip1 (third sel)))
                           (ebr (strip1 (fourth sel))))
                      (unless (and (eq tbr (third sel)) (eq ebr (fourth sel)))
                        (let ((r `(fcvt-to-int :f32 :rtz (fdaz :f32 (if ,(second sel) ,tbr ,ebr)) ,lo ,hi)))
                          (push (if w `(wrap ,w ,r) r) out))))))
                (cond ((and (eql w 32) (eql lo -2147483648) (eql hi 2147483647)
                            (not (and (consp a) (eq (car a) 'if)))
                            (not (guard-true-p `(and (= (fle :f32 #xCF000000 ,a) 1) (= (flt :f32 ,a #x4F000000) 1)))))
                       (let* ((lok `(fle :f32 #xCF000000 ,a))
                              (hok `(flt :f32 ,a #x4F000000))
                              (safe `(if (= (logand ,lok ,hok) 1) ,a 0)))
                         (push `(if (= ,lok 1)
                                    (if (= ,hok 1)
                                        (wrap 32 (fcvt-to-int :f32 :rtz ,safe -2147483648 2147483647))
                                        #x7FFFFFFF)
                                    (if (= (flt :f32 ,a #xCF000000) 1) #x80000000 0))
                               out)))
                      ((and (eql w 32) (eql lo -32768) (eql hi 32767)
                            (not (and (consp a) (eq (car a) 'if))))
                       (let* ((lok `(flt :f32 #xC7000100 ,a))
                              (hok `(flt :f32 ,a #x47000000))
                              (safe `(if (= (logand ,lok ,hok) 1) ,a 0)))
                         (push `(if (= ,lok 1)
                                    (if (= ,hok 1)
                                        (wrap 32 (fcvt-to-int :f32 :rtz ,safe -2147483648 2147483647))
                                        32767)
                                    (if (= (fle :f32 ,a #xC7000100) 1) #xFFFF8000 0))
                               out)))
                      ((and (null w) (eql lo 0) (eql hi 4294967295)
                            (not (and (consp a) (eq (car a) 'if)))
                            (not (guard-true-p `(and (= (fle :f32 0 ,a) 1) (= (flt :f32 ,a #x4F800000) 1)))))
                       (let* ((lok `(fle :f32 0 ,a))
                              (hok `(flt :f32 ,a #x4F800000))
                              (safe `(if (= (logand ,lok ,hok) 1) ,a 0)))
                         (push `(if (= ,lok 1)
                                    (if (= ,hok 1)
                                        (fcvt-to-int :f32 :rtz ,safe 0 4294967295)
                                        #xFFFFFFFF)
                                    0)
                               out)))
                      ((and (null w) (eql lo 0) (eql hi 65535)
                            (not (and (consp a) (eq (car a) 'if))))
                       (let* ((lok `(fle :f32 0 ,a))
                              (hok `(flt :f32 ,a #x47800000))
                              (safe `(if (= (logand ,lok ,hok) 1) ,a 0)))
                         (push `(if (= ,lok 1)
                                    (if (= ,hok 1)
                                        (fcvt-to-int :f32 :rtz ,safe 0 4294967295)
                                        65535)
                                    0)
                               out))))))))
        ;; ordered comparisons of integral, flushed, or non-subnormal constant singles: FDAZ-invariant
        (when (and (member (car expr) '(flt fle feq)) (eq (second expr) :f32) (= (length expr) 4))
          (flet ((fdaz-inv-p (v)
                   (or (and (consp v) (member (car v) '(fdaz fftz fround-int)) (eq (second v) :f32))
                       (and (integerp v) (<= 0 v #xFFFFFFFF)
                            (or (= (ldb (byte 31 0) v) 0) (>= (ldb (byte 8 23) v) 1)))))
                 (as-fdaz (v) (if (and (consp v) (eq (car v) 'fdaz) (eq (second v) :f32)) v `(fdaz :f32 ,v))))
            (let ((a (third expr)) (b (fourth expr)))
              (when (and (or (not (and (consp a) (eq (car a) 'fdaz) (eq (second a) :f32)))
                             (not (and (consp b) (eq (car b) 'fdaz) (eq (second b) :f32))))
                         (fdaz-inv-p a) (fdaz-inv-p b))
                (push `(,(car expr) :f32 ,(as-fdaz a) ,(as-fdaz b)) out)))))
        (dolist (r (choice-alternatives expr)) (push r out)))
      (nreverse out)))

  (defun if-forms (x)
    "X with Common Lisp's choices (COND, CASE, AND, OR, WHEN, UNLESS) written as IF, so that STATIC-SPLIT
     and the cover see each test (a CASE key compared with = for each key, as often as it has keys; AND
     and OR as symexec writes them: (if p q nil), (if p t q))"
    (labels ((case-test (k keys)
               (let ((keys (if (listp keys) keys (list keys))))
                 (if (cdr keys) `(or ,@(mapcar (lambda (c) `(= ,k ,c)) keys)) `(= ,k ,(car keys)))))
             (body (forms) (if (cdr forms) `(progn ,@forms) (car forms))))
      (cond ((atom x) x)
            ((eq (car x) 'quote) x)
            ((eq (car x) 'cond)
             (if (null (cdr x))
                 nil
                 (destructuring-bind (test &rest forms) (second x)
                   (if-forms (if (eq test t)
                                 (body forms)
                                 `(if ,test ,(if forms (body forms) test) (cond ,@(cddr x))))))))
            ((member (car x) '(case ecase))
             (let ((k (second x)))
               (labels ((clauses (cs)
                          (cond ((null cs) nil)
                                ((member (caar cs) '(t otherwise)) (body (cdar cs)))
                                (t `(if ,(case-test k (caar cs)) ,(body (cdar cs)) ,(clauses (cdr cs)))))))
                 (if-forms (clauses (cddr x))))))
            ((eq (car x) 'and)
             (cond ((null (cdr x)) t) ((null (cddr x)) (if-forms (second x)))
                   (t `(if ,(if-forms (second x)) ,(if-forms `(and ,@(cddr x))) nil))))
            ((eq (car x) 'or)
             (cond ((null (cdr x)) nil) ((null (cddr x)) (if-forms (second x)))
                   (t `(if ,(if-forms (second x)) t ,(if-forms `(or ,@(cddr x)))))))
            ((eq (car x) 'when) `(if ,(if-forms (second x)) ,(if-forms (body (cddr x))) nil))
            ((eq (car x) 'unless) `(if ,(if-forms (second x)) nil ,(if-forms (body (cddr x)))))
            (t (cons (car x) (mapcar #'if-forms (cdr x)))))))

  (defvar *static-split-depth* 8
    "how many static tests STATIC-SPLIT lifts on one path (a lane pair that translates one word binds more:
     a test's operation and comparison are chosen by its fields)")

  ;; ---- the assignments that can occur ----------------------------------------
  ;; The static things are not free of each other: a decode gives its static
  ;; leaves (an operand's type) from its fields. A pair that knows the relation
  ;; gives it as rows, the assignments of its static atoms that can occur
  ;; (*STATIC-ROWS*). STATIC-SPLIT then follows the rows a path reaches and
  ;; drops a branch that no row reaches: "an integer comparison of a float
  ;; operation" is no outcome. Without rows each atom is free (as before).

  (defvar *static-atoms* nil
    "the static things (field names, static leaves) that each of *STATIC-ROWS* gives a value of, in order")

  (defvar *static-rows* nil
    "nil (every assignment of the static atoms can occur), or a vector of the assignments of *STATIC-ATOMS*
     that can occur, each a list of values in *STATIC-ATOMS*' order")

  (defvar *static-live* nil
    "the indexes into *STATIC-ROWS* that the path STATIC-SPLIT is on reaches")

  (defvar *static-row-memo* nil
    "an EQUAL hash table: a test -> its value on each row (STATIC-ROW-VALUES)")

  (defun static-mentions-p (form x)
    "does FORM hold X (a symbol, or a form compared with EQUAL) out of a quote?"
    (cond ((equal form x) t)
          ((atom form) nil)
          ((eq (car form) 'quote) nil)
          (t (some (lambda (y) (static-mentions-p y x)) form))))

  (defun static-test-atoms (x)
    "the static atoms (field names, static leaves) that the static tests of X (an IF's test, a comparison)
     read"
    (let ((out nil))
      (labels ((atoms (test)
                 (dolist (f *field-widths*) (when (static-mentions-p test (car f)) (pushnew (car f) out)))
                 (dolist (l *static-leaves*) (when (static-mentions-p test l) (pushnew l out :test #'equal))))
               (walk (y)
                 (cond ((atom y) nil)
                       ((eq (car y) 'quote) nil)
                       (t (when (and (eq (car y) 'if) (cdr y) (static-p (second y))) (atoms (second y)))
                          (when (and (member (car y) '(< <= > >= = /=)) (static-p y)) (atoms y))
                          (mapc #'walk (cdr y))))))
        (walk x))
      (nreverse out)))

  (defun static-row-values (test)
    "TEST's value on each of *STATIC-ROWS* (a vector of t and nil), or nil when TEST reads a static thing
     the rows do not give"
    (multiple-value-bind (v found) (gethash test *static-row-memo*)
      (if found
          v
          (setf (gethash test *static-row-memo*)
                (let* ((named (remove-if-not (lambda (a) (static-mentions-p test a)) *static-atoms*))
                       (vars (loop for k from 0 below (length named) collect (intern (format nil "STATIC-ROW-~D" k) :isel)))
                       (form (sublis (mapcar #'cons named vars) test :test #'equal))
                       (pos (mapcar (lambda (a) (position a *static-atoms* :test #'equal)) named)))
                  (when (and (not (mentions-p form (mapcar #'car *field-widths*)))
                             (notany (lambda (l) (static-mentions-p form l)) *static-leaves*))
                    (let ((memo (make-hash-table :test 'equal))
                          (out (make-array (length *static-rows*))))
                      (dotimes (r (length *static-rows*) out)
                        (let ((key (mapcar (lambda (p) (nth p (aref *static-rows* r))) pos)))
                          (setf (aref out r)
                                (multiple-value-bind (b hit) (gethash key memo)
                                  (if hit
                                      b
                                      (setf (gethash key memo)
                                            (and (eval `(let ,(mapcar #'list vars key)
                                                          (declare (ignorable ,@vars))
                                                          ,form))
                                                 t)))))))))))))))

  (defmacro with-static-rows ((atoms rows) &body body)
    "BODY with ROWS (a list of the assignments of ATOMS that can occur, or nil: any) as STATIC-SPLIT's"
    (let ((r (gensym)))
      `(let* ((,r ,rows)
              (*static-atoms* (and ,r ,atoms))
              (*static-rows* (and ,r (coerce ,r 'vector)))
              (*static-live* (and ,r (loop for k from 0 below (length ,r) collect k)))
              (*static-row-memo* (and ,r (make-hash-table :test 'equal))))
         ,@body)))

  (defun static-split (x &optional (depth 0))
    "X as a tree of (if static-test a b) whose leaves test no static thing; with *STATIC-ROWS*, a branch
     no row on the path reaches is dropped (its test is then no choice)"
    (let* ((x (static-fold x)) (test (and (< depth *static-split-depth*) (static-test-of x)))
           (vals (and test *static-rows* (static-row-values test))))
      (cond ((null test) x)
            ((null vals)
             (list 'if test
                   (static-split (static-assume x test t) (1+ depth))
                   (static-split (static-assume x test nil) (1+ depth))))
            (t
             (let ((yes (remove-if-not (lambda (r) (aref vals r)) *static-live*))
                   (no (remove-if (lambda (r) (aref vals r)) *static-live*)))
               (cond ((null yes) (let ((*static-live* no)) (static-split (static-assume x test nil) depth)))
                     ((null no) (let ((*static-live* yes)) (static-split (static-assume x test t) depth)))
                     (t (list 'if test
                              (let ((*static-live* yes)) (static-split (static-assume x test t) (1+ depth)))
                              (let ((*static-live* no)) (static-split (static-assume x test nil) (1+ depth)))))))))))

;;; ---- the rewrites --------------------------------------------------------------

;; the carry out of a w-bit addition: the wrapped sum is below an operand
(defrewrite carry-out-compare (w a b)
  (carry-out w a b)
  (b2i (< (wrap w (+ a b)) a)))

;; explicit zero carry-in equals the 3-argument form
(defrewrite carry-out-zero-cin (w a b)
  (carry-out w a b 0)
  (carry-out w a b))

(defrewrite add-overflow-zero-cin (w a b)
  (add-overflow w a b 0)
  (add-overflow w a b))

;; signed overflow of a + ~b + 1 = sub-overflow of a - b
(defrewrite add-overflow-sub (w a b)
  (add-overflow w a (wrap w (lognot b)) 1)
  (sub-overflow w a b))

;; the carry of a subtraction b - a as ~a + b + 1: b >= a, unsigned
(defrewrite carry-out-sub (w a b)
  (carry-out w (wrap w (lognot a)) b 1)
  (b2i (<= (wrap w a) (wrap w b))))

;; subtract-from: ~a + b + 1 = b - a (modulo 2^w, for any a)
(defrewrite complement-add-is-sub (w a b)
  (wrap w (+ (lognot a) b 1))
  (wrap w (- b a)))

;; negation: ~a + 1 = -a (modulo 2^w)
(defrewrite complement-inc-is-neg (w a)
  (wrap w (+ (lognot a) 1))
  (wrap w (- a)))

;; the same with the complement already a w-bit value (the normal form keeps
;; a same-width wrap: it marks a register value)
(defrewrite wrapped-complement-add-is-sub (w a b)
  (wrap w (+ (wrap w (lognot a)) b 1))
  (wrap w (- b a)))

(defrewrite wrapped-complement-inc-is-neg (w a)
  (wrap w (+ (wrap w (lognot a)) 1))
  (wrap w (- a)))

;; AArch32's AddWithCarry (Arm ARM J1.1.3) spells a subtraction b - a as b +
;; ~a + 1, the complement second, with its carry in written out
(defrewrite complement-second-add-is-sub (w a b)
  (wrap w (+ b (wrap w (lognot a)) 1))
  (wrap w (- b a)))

(defrewrite carry-out-sub-second (w a b)
  (carry-out w b (wrap w (lognot a)) 1)
  (b2i (<= (wrap w a) (wrap w b))))

;; the carry out of a w-bit addition with no carry in
(defrewrite carry-out-compare-cin (w a b)
  (carry-out w a b 0)
  (b2i (< (wrap w (+ a b)) (wrap w a))))

;; the signed overflow of a w-bit addition: the operands' signs agree and the
;; sum's differs [HD13, 2-13]
(defrewrite add-overflow-signs (w a b)
  (add-overflow w a b 0)
  (bit-at (logand (logxor (wrap w a) (wrap w (+ a b))) (logxor (wrap w b) (wrap w (+ a b)))) (- w 1)))

;; the signed overflow of b - a: the operands' signs differ and the
;; difference's differs from b's [HD13, 2-13]
(defrewrite add-overflow-sub (w a b)
  (add-overflow w b (wrap w (lognot a)) 1)
  (bit-at (logand (logxor (wrap w a) (wrap w b)) (logxor (wrap w b) (wrap w (- b a)))) (- w 1)))

;; a bit's complement: 1 - bit k of x is 1 when the bit is 0 (AArch32's
;; conditions negate a flag so, state.lisp's CONDITION-HOLDS)
(defrewrite bit-complement (x k)
  (- 1 (bit-at x k))
  (b2i (= (bit-at x k) 0)))

;; a test of a 0/1 value against 1 is the test itself
(defrewrite b2i-is-one (tt)
  (b2i (= (b2i tt) 1))
  (b2i tt))

;; 1 - a is 1 exactly when a is 0
(defrewrite one-minus-is-one (a)
  (b2i (= (- 1 a) 1))
  (b2i (= a 0)))

;; a 0/1 value is 0 exactly when its test fails
(defrewrite b2i-is-zero (tt)
  (b2i (= (b2i tt) 0))
  (b2i (not tt)))

(defrewrite not-equal (a b)
  (b2i (not (= a b)))
  (b2i (/= a b)))

;; a bit field is the value shifted down, then masked
(defrewrite bit-field-is-shift-and-mask (x k m)
  (bit-field x k m)
  (logand (ash x (- k)) (- (ash 1 m) 1)))

;; unordered: a comparison is unordered when an operand is a NaN, and a value
;; is unequal to itself exactly when it is a NaN (IEEE 754-2019, 5.11): so
;; "x or y is a NaN" is "x /= x or y /= y", and "x or 0 is a NaN" is "x /= x".
;; A host with ordered equality and a logical or covers FUNORD so (the
;; PICA's multiply, src/isa/pica/float.lisp's PICA-MUL-LANE)
(defrewrite unordered-is-self-unequal (x y)
  (funord :f32 x y)
  (logior (- 1 (feq :f32 x x)) (- 1 (feq :f32 y y))))

(defrewrite unordered-zero-is-self-unequal (x)
  (funord :f32 x 0)
  (- 1 (feq :f32 x x)))

;; signed remainder a - truncate(a, b) * b: lets SPIR-V avoid OpSRem when banned
(defrewrite srem-as-sdiv-mul-sub (w a b)
  (wrap w (rem (sext w a) b))
  (wrap w (- a (wrap w (* (wrap w (truncate (sext w a) b)) b)))))

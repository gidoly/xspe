;;;; symexec.lisp - what an instruction writes, as expressions over what it reads.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Method: symbolic execution [KING76]; see docs/refs.md.
;;;;
;;;; Matching needs "the new value of rt" as one expression over the inputs,
;;;; but semantics are written as programs: local variables (let, setq,
;;;; psetq), helper macros that write several places (a result register,
;;;; and flags depending on instruction fields), tests on fields. SYMEXEC
;;;; runs such a program symbolically:
;;;;
;;;;  - variables hold expressions; a let binds new cells, setq/psetq update
;;;;    them; (setf (:reg x) e) and other places are recorded as writes;
;;;;  - a test is folded when it is constant under the ISA's field
;;;;    assumptions (*ASSUME*: say, flag fields 0 and register fields nonzero
;;;;    and distinct);
;;;;    otherwise both branches run and a place or variable they leave
;;;;    different becomes (if test a b), the value each branch leaves (a
;;;;    place only one branch writes keeps its value before the test in the
;;;;    other: the initial writes a front-end passes, such as the PPU's next
;;;;    pc); a test on fields only is decided when the instruction is
;;;;    translated (tile.lisp);
;;;;  - calls to functions a front-end declares pure (*PURE-FNS*: its state
;;;;    struct's readers) are values, not effects;
;;;;  - CL macros (when, cond, case, and, or ...) are expanded as they come;
;;;;  - a DOTIMES whose count names a field (not a constant) with a small
;;;;    bound, is unrolled: the body for each pass k, under count > k;
;;;;  - a block is its body while no return-from in it is reached, (the
;;;;    type x) is x; any other special operator (loops, a return-from
;;;;    reached, flet ...) makes the whole program unsupported: every write
;;;;    and variable is :unknown.
;;;;
;;;; The result is the alist of writes and the final variable values.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defvar *assume* nil "alist: field -> value assumed when folding tests")

  (defconstant +sx-unroll+ 16 "the most passes of a DOTIMES that SYMEXEC unrolls")

  (defun cell (env var) (cdr (assoc var env)))

  (defun free-symbols-p (x)
    "does X mention a variable (a symbol that is not T, NIL or a keyword, in
     an argument position)?"
    (cond ((null x) nil)
          ((symbolp x) (not (or (eq x t) (keywordp x))))
          ((atom x) nil)
          ((eq (car x) 'quote) nil)
          (t (some #'free-symbols-p (cdr x)))))

  (defun core-macro-p (f)
    "is F a macro of the core vocabulary with no effect (BIT-AT, BIT-FIELD,
     B2I ...), whose value on constants is a constant?"
    (and (symbolp f) (macro-function f) (symbol-package f)
         (string= (package-name (symbol-package f)) "CORE")
         (not (member (symbol-name f) *effectful-vocabulary* :test #'string=))))

  (defun plain-calls-p (x)
    "is X built only of calls to ordinary functions (or the core
     vocabulary's pure macros: a field's bit of a constant is one), numbers
     and quoted data?"
    (cond ((atom x) t)
          ((eq (car x) 'quote) t)
          (t (and (symbolp (car x)) (not (keywordp (car x))) (fboundp (car x))
                  (or (not (macro-function (car x))) (core-macro-p (car x)))
                  (not (special-operator-p (car x)))
                  (every #'plain-calls-p (cdr x))))))

  (defun fold-test (test)
    ":true, :false or :unknown, with the field assumptions substituted"
    (let ((x (sublis *assume* test)))
      (if (or (free-symbols-p x) (not (consp x)) (not (plain-calls-p x)))
          (cond ((null x) :false) ((eq x t) :true) ((integerp x) :true) (t :unknown))
          (if (eval x) :true :false))))

  (defun state-name-arg-p (form k)
    "is the K-th argument of FORM a name: the file of (:rf F n) or (:flag F
     f [i]), the field of the latter (docs/norm.md: names, not values)"
    (or (and (eq (car form) :rf) (= k 0))
        (and (eq (car form) :flag) (< k 2))))

  (defun snapshot (env) (mapcar (lambda (b) (cons (car b) (car (cdr b)))) env))
  (defun restore (env snap) (loop for b in env for s in snap do (setf (car (cdr b)) (cdr s))))

  (defun sx-body (forms env w)
    (let ((v nil))
      (dolist (f forms) (multiple-value-setq (v w) (sx f env w)))
      (values v w)))

  (defvar *static-path* nil
    "the static tests (or their negations) on the way to the form symexec
     runs, innermost first")

  (defun path-guard (path guard)
    "GUARD, taken for granted where the static tests PATH hold: it holds,
     or the way there is not taken (a SPR's case left out after the known
     ones: one of them, or this one)"
    (if (null path)
        guard
        `(or ,@(mapcar (lambda (p) (if (and (consp p) (eq (car p) 'not)) (second p) `(not ,p)))
                       (reverse path))
             ,guard)))

  (defun sx (form env w)
    "-> value expression and writes, symbolically executing FORM in ENV
     (alist var -> (expr)); the cells of ENV are updated"
    (cond
      ((symbolp form)
       (let ((c (cell env form))) (values (if c (car c) form) w)))
      ((atom form) (values form w))
      ((eq (car form) 'quote) (values form w))
      ((eq (car form) 'progn) (sx-body (cdr form) env w))
      ;; a block: its body, when nothing in it leaves it (the 680x0's
      ;; M68K-SEM, whose only exit is a raise, read as a trap) or its exits
      ;; all lie on ways a folded test leaves out (the PDP-11's PDP11-SEM,
      ;; left after an access aborted, where each operand is a register); an
      ;; exit that is reached makes the program unsupported (RETURN-FROM is
      ;; a special operator, below)
      ((eq (car form) 'block)
       (sx-body (cddr form) env w))
      ;; (the type x): x's value
      ((eq (car form) 'the) (sx (third form) env w))
      ((member (car form) '(let let*))
       (let ((new env))
         (dolist (b (second form))
           (let ((var (if (consp b) (car b) b)) (init (if (consp b) (second b) nil)))
             (multiple-value-bind (v w2) (sx init (if (eq (car form) 'let*) new env) w)
               (setq w w2)
               (push (list var v) new))))
         (sx-body (remove-if #'declare-form-p (cddr form)) new w)))
      ((eq (car form) 'setq)
       (let ((v nil))
         (loop for (var e) on (cdr form) by #'cddr
               do (multiple-value-setq (v w) (sx e env w))
                  (let ((c (cell env var)))
                    (if c (setf (car c) v) (push (cons var v) w))))
         (values v w)))
      ((eq (car form) 'psetq)
       (let ((vals nil))
         (loop for (var e) on (cdr form) by #'cddr
               do (multiple-value-bind (v w2) (sx e env w) (setq w w2) (push (cons var v) vals)))
         (dolist (p (nreverse vals))
           (let ((c (cell env (car p))))
             (if c (setf (car c) (cdr p)) (push p w))))
         (values nil w)))
      ((eq (car form) 'setf)
       (let ((v nil))
         (loop for (place e) on (cdr form) by #'cddr
               do (multiple-value-setq (v w) (sx e env w))
                  (let ((where (cond ((and (consp place) (eq (car place) :reg))
                                      (list :reg (sx (second place) env w)))
                                     ;; the place itself, its arguments evaluated (a
                                     ;; register's and a field's names are names)
                                     ((consp place)
                                      (list :place (cons (car place)
                                                         (loop for a in (cdr place) for k from 0
                                                               collect (if (state-name-arg-p place k) a (sx a env w))))))
                                     (t (list :place (sx place env w))))))
                    (push (cons where v) w)))
         (values v w)))
      ((eq (car form) 'if)
       (multiple-value-bind (tv w1) (sx (second form) env w)
         (case (fold-test tv)
           (:true (sx (third form) env w1))
           (:false (sx (fourth form) env w1))
           (t
            (let* ((snap (snapshot env))
                   (static (and *static-test-p* (funcall *static-test-p* tv)))
                   (path *static-path*))
              (multiple-value-bind (a wa) (let ((*static-path* (if static (cons tv path) path)))
                                            (sx (third form) env w1))
                (let ((after-a (snapshot env)))
                  (restore env snap)
                  (multiple-value-bind (b wb) (let ((*static-path* (if static (cons `(not ,tv) path) path)))
                                                (sx (fourth form) env w1))
                    ;; a test on fields whose one branch has an effect the
                    ;; other has not: that branch is left out, and the test
                    ;; becomes a guard
                    (when static
                      (let ((ea (lone-effect-p wa wb w1)) (eb (lone-effect-p wb wa w1)))
                        (cond ((and ea (not eb))
                               (push (path-guard path `(not ,tv)) *static-guards*)
                               (return-from sx (values b wb)))
                              ((and eb (not ea))
                               (restore env after-a)
                               (push (path-guard path tv) *static-guards*)
                               (return-from sx (values a wa))))))
                    ;; variables: equal in both branches, or chosen by the test
                    (loop for cell in env for x in after-a
                          unless (equal (car (cdr cell)) (cdr x))
                            do (setf (car (cdr cell)) (sx-choose tv (cdr x) (car (cdr cell)))))
                    (values (if (equal a b) a (sx-choose tv a b))
                            (merge-writes tv wa wb w1))))))))))
      ((eq (car form) 'lambda)
       (values (list* 'lambda (second form)
                      (mapcar (lambda (x) (sublis (mapcar (lambda (b) (cons (car b) (car (cdr b))))
                                                          (remove-if (lambda (b) (member (car b) (second form))) env))
                                                  x))
                              (cddr form)))
               w))
      ;; a DOTIMES whose count is an expression of fields of at most
      ;; +SX-UNROLL+ (SM53's ALD and AST: SIZE + 1 words): its body for each k, under the
      ;; test count > k where the count is not a constant (a test on fields, which the
      ;; variants decide). Any other loop is not modelled (below)
      ((and (eq (car form) 'dotimes) (consp (second form)))
       (destructuring-bind (var count &optional result) (second form)
         (multiple-value-bind (n w1) (sx count env w)
           (let ((hi (if (integerp n)
                         n
                         (multiple-value-bind (lo hi) (const-range n) (and lo hi (>= lo 0) hi))))
                 (body (remove-if #'declare-form-p (cddr form))))
             ;; a constant count in the source (the PPC's eight CR fields) is not unrolled: its
             ;; loops stay as they were (not modelled), until their plans are proved with the
             ;; values they leave undefined
             (when (or (null hi) (> hi +sx-unroll+) (not (free-symbols-p (list nil count))))
               (throw 'unsupported :unsupported))
             (sx `(progn ,@(loop for k below hi
                                 collect (if (integerp n)
                                             `(let ((,var ,k)) ,@body)
                                             `(if (> ,n ,k) (let ((,var ,k)) ,@body) nil)))
                         ,result)
                 env w1)))))
      ((and (symbolp (car form)) (macro-function (car form))
            (eq (symbol-package (car form)) (find-package :cl)))
       (sx (macroexpand-1 form) env w))
      ;; LUT3 with a table that no assumption fixes: its sum of minterms, each
      ;; a guarded bit of the table, as the cover reads it (a known table is
      ;; folded where the call is simplified, SX-SIMP-CALL)
      ((and (eq (car form) 'lut3) (= (length form) 6)
            (not (integerp (sublis *assume* (sublis (mapcar (lambda (b) (cons (car b) (cadr b))) env)
                                                     (third form))))))
       (sx (macroexpand-1 form) env w))
      ;; loops, non-local exits, local functions ...: not modelled; the
      ;; whole program has no symbolic result (a CL macro may expand to these
      ;; in one implementation and to something else in another, so refusing
      ;; them is also what keeps results the same everywhere)
      ((and (symbolp (car form)) (special-operator-p (car form)))
       (throw 'unsupported :unsupported))
      (t
       (let ((args nil) (k 0))
         (dolist (a (cdr form))
           (if (state-name-arg-p form k)
               (push a args)
               (multiple-value-bind (v w2) (sx a env w) (setq w w2) (push v args)))
           (setq k (+ k 1)))
         (let ((call (sx-simp-call (cons (car form) (nreverse args)))))
           ;; a read of a place written before reads what was written
           (let ((written (and (consp call)
                               (or (member (car call) '(:reg :rf :flag)) (member (car call) *pure-fns*)
                                   (and (eq (car call) 'aref) (consp (second call))
                                        (member (car (second call)) *pure-fns*)))
                               (assoc (if (eq (car call) :reg) call (list :place call)) w :test #'equal))))
             (when written (return-from sx (values (cdr written) w))))
           ;; a call that may have an effect (a host function such as a
           ;; memory write, or any function that is neither CL's nor the core
           ;; vocabulary's) is recorded as a write, so it is never dropped
           (when (effectful-p (car form))
             (let ((c (core:find-call (car form))))
               (when c
                 (let ((written (core:call-writes-slots c)))
                   (when written
                     (setq w (remove-if (lambda (p)
                                          (and (consp (car p)) (eq (caar p) :place)
                                               (let ((pl (second (car p))))
                                                 (some (lambda (sl)
                                                         (or (core::same-name-p pl sl)
                                                             (and (consp pl)
                                                                  (or (and (eq (car pl) :rf)
                                                                           (core::same-name-p (second pl) sl))
                                                                      (and (symbolp (car pl))
                                                                           (let ((sn (symbol-name (car pl)))
                                                                                 (tn (symbol-name sl)))
                                                                             (and (>= (length sn) (length tn))
                                                                                  (string= (subseq sn (- (length sn) (length tn))) tn))))))))
                                                       written))))
                                        w))))))
             (push (cons (list :effect (car form)) call) w))
           (values call w))))))

  (defvar *static-test-p* nil
    "a function (test) -> true when TEST is decided when the instruction is
     translated (a front-end's: fields only); nil: none is")
  (defvar *static-guards* nil
    "the static tests (or their negations) symexec took for granted, leaving
     out a branch with an effect")

  (defun lone-effect-p (wx wy base)
    "does the branch whose writes are WX do an effect (a host call) that the
     branch with WY does not?"
    (some (lambda (p)
            (and (not (member p base :test #'eq))
                 (or (eq (car p) :unsupported)
                     (and (consp (car p)) (eq (caar p) :effect)
                          (not (member p wy :test #'equal))))))
          wx))

  (defun sx-simp-call (call)
    "collapse redundant bit-field/dpb chains during symbolic execution so
     per-lane vector updates stay linear in the number of lanes"
    (cond
      ;; (dpb (wrap w x) (byte w 0) x) or (dpb (bit-field x p w) (byte w p) x) = x
      ((and (eq (car call) 'dpb) (= (length call) 4)
            (consp (third call)) (eq (car (third call)) 'byte)
            (integerp (second (third call))) (integerp (third (third call))))
       (let ((v (second call)) (w (second (third call))) (p (third (third call))) (old (fourth call)))
         (cond ((and (= p 0) (consp v) (eq (car v) 'wrap) (eql (second v) w) (equal (third v) old)) old)
               ((and (consp v) (eq (car v) 'bit-field) (equal (second v) old)
                     (eql (third v) p) (eql (fourth v) w))
                old)
               (t call))))
      ;; (bit-field (dpb v (byte w2 p2) old) p1 w1) skips disjoint dpb
      ((and (eq (car call) 'bit-field) (= (length call) 4)
            (integerp (third call)) (integerp (fourth call))
            (consp (second call)) (eq (car (second call)) 'dpb) (= (length (second call)) 4)
            (consp (third (second call))) (eq (car (third (second call))) 'byte)
            (integerp (second (third (second call)))) (integerp (third (third (second call)))))
       (let* ((d (second call)) (p1 (third call)) (w1 (fourth call))
              (w2 (second (third d))) (p2 (third (third d))))
         (if (or (<= (+ p1 w1) p2) (<= (+ p2 w2) p1))
             (sx-simp-call `(bit-field ,(fourth d) ,p1 ,w1))
             call)))
      ;; (wrap w1 (dpb v (byte w2 p2) old)) skips high dpb
      ((and (eq (car call) 'wrap) (= (length call) 3) (integerp (second call))
            (consp (third call)) (eq (car (third call)) 'dpb) (= (length (third call)) 4)
            (consp (third (third call))) (eq (car (third (third call))) 'byte)
            (integerp (third (third (third call)))) (>= (third (third (third call))) (second call)))
       (sx-simp-call `(wrap ,(second call) ,(fourth (third call)))))
      ;; (lut3 n table a b c) with a table that is a constant, or a field the
      ;; variant assumes: the plain logic operation of that table
      ;; (LUT3-EXPRESSION), so that the cover sees AND, OR, XOR and NOT and no
      ;; table (the Switch 2 plan's H7)
      ((and (eq (car call) 'lut3) (= (length call) 6) (integerp (second call))
            (integerp (sublis *assume* (third call))) (<= 0 (sublis *assume* (third call)) 255))
       (lut3-expression (second call) (sublis *assume* (third call)) (fourth call) (fifth call) (sixth call)))
      (t call)))

  (defun sx-choose (test a b)
    "the value TEST chooses from A (true) and B; :unknown when either is"
    (cond ((or (eq a :unknown) (eq b :unknown)) :unknown)
          ((equal a b) a)
          ;; factor common DPB outer shell so sequential per-lane IF/SETQ stays
          ;; linear instead of doubling per lane (PSHUFB, BLENDV*, PBLENDW)
          ((and (consp a) (consp b) (eq (car a) 'dpb) (eq (car b) 'dpb)
                (equal (third a) (third b)) (equal (fourth a) (fourth b)))
           `(dpb ,(sx-choose test (second a) (second b)) ,(third a) ,(fourth a)))
          ((and (consp a) (eq (car a) 'dpb) (equal (fourth a) b)
                (consp (third a)) (eq (car (third a)) 'byte)
                (integerp (second (third a))) (integerp (third (third a))))
           (let ((w (second (third a))) (p (third (third a))))
             `(dpb ,(sx-choose test (second a) (sx-simp-call (if (= p 0) `(wrap ,w ,b) `(bit-field ,b ,p ,w))))
                   ,(third a) ,b)))
          ((and (consp b) (eq (car b) 'dpb) (equal (fourth b) a)
                (consp (third b)) (eq (car (third b)) 'byte)
                (integerp (second (third b))) (integerp (third (third b))))
           (let ((w (second (third b))) (p (third (third b))))
             `(dpb ,(sx-choose test (sx-simp-call (if (= p 0) `(wrap ,w ,a) `(bit-field ,a ,p ,w))) (second b))
                   ,(third b) ,a)))
          (t `(if ,test ,a ,b))))

  (defparameter *effectful-vocabulary*
    '("MEM-WRITE" "WMEM-WRITE" "SMEM-WRITE" "SET-MEM" "RAISE" "BRANCH-TO" "NULLIFY" "SET-REG-LOAD" "END-BLOCK"
      "PUSH-TOKEN" "POP-TOKEN")
    "core vocabulary forms that have an effect (guest memory writes, an
     exception, a write of the next pc, the end of a block, a control
     stack's push and pop: docs/norm.md)")

  (defparameter *guarded-effects* '("PUSH-TOKEN" "POP-TOKEN")
    "effects that a test may guard: where one branch of a test does such an
     effect and the other does not, the effect is (if test call :none), not
     :unknown (a translator follows a control stack's push and pop under
     their conditions: spvxl.lisp)")

  (defun effectful-p (f)
    (and (symbolp f) (not (keywordp f)) (not (member f *pure-fns*))
         (or (core:find-call f)
             (member (symbol-name f) *effectful-vocabulary* :test #'string=)
             (let ((p (symbol-package f)))
               (not (and p (member (package-name p) '("COMMON-LISP" "CORE") :test #'string=)
                         (not (host-function-p f))))))))

  (defun host-function-p (f)
    (member f core::*ctil-hosts* :key #'car))

  (defun merge-writes (test wa wb base)
    "the writes after two branches: a place written differently is (if TEST a
     b); one written by one branch only keeps its old value in the other
     (the place itself: (:reg r), or the place form); a variable written by
     one branch only, or an effect done by one only, is :unknown"
    (let ((out base) (done nil))
      (dolist (p (append wa wb))
        (unless (or (member p base :test #'eq) (member (car p) done :test #'equal))
          (push (car p) done)
          (let ((a (assoc (car p) wa :test #'equal)) (b (assoc (car p) wb :test #'equal)))
            (push (cons (car p)
                        (cond ((and a b (equal (cdr a) (cdr b))) (cdr a))
                              ((and (consp (car p)) (eq (caar p) :effect)
                                    (member (symbol-name (second (car p))) *guarded-effects* :test #'string=))
                               (sx-choose test (if a (cdr a) :none) (if b (cdr b) :none)))
                              ((and (consp (car p)) (eq (caar p) :effect)) :unknown)
                              ((and a b) (sx-choose test (cdr a) (cdr b)))
                              ;; written by one branch only: the other keeps the old value
                              ((and (consp (car p)) (eq (caar p) :reg))
                               (if a (sx-choose test (cdr a) (car p)) (sx-choose test (car p) (cdr b))))
                              ((and (consp (car p)) (eq (caar p) :place))
                               (let ((old (second (car p))))
                                 (if a (sx-choose test (cdr a) old) (sx-choose test old (cdr b)))))
                              (t :unknown)))
                  out))))
      out))

  ;; ---- trap conditions, for every ISA (docs/norm.md, topic 3) -------------------
  ;; An instruction that raises on data is written (if TEST (raise ...) BODY):
  ;; SPLIT-TRAPS reads it as BODY under the trap condition TEST, so the value
  ;; is BODY's when no TEST holds and the plan carries the conditions (a
  ;; recompiler tests them and leaves for the interpreter, which raises).

  (defun trap-raise-p (x)
    "a raise: core's (raise kind ...); the pre-norm (setf (X-exc cpu) code)
     of an ISA's own RAISE once expanded; or a PROGN of state writes ending
     in one (MIPS's RAISE-ADDRESS: BadVAddr, then the exception): what the
     exception records happens only when it is raised, so it belongs to the
     trap, not to the instruction's result"
    (and (consp x)
         (or (and (symbolp (car x)) (eq (symbol-package (car x)) (find-package :core))
                  (string= (symbol-name (car x)) "RAISE"))
             (and (eq (car x) 'setf) (= (length x) 3) (consp (second x)) (symbolp (car (second x)))
                  (let ((n (symbol-name (car (second x)))))
                    (and (> (length n) 4) (string= (subseq n (- (length n) 4)) "-EXC"))))
             (and (eq (car x) 'progn) (cdr x)
                  (trap-raise-p (car (last x)))
                  (every (lambda (y) (and (consp y) (eq (car y) 'setf))) (butlast (cdr x)))))))

  (defun trap-cond (test)
    "a marker: symexec records the call (with TEST over the instruction's
     inputs) as an effect, which SYMEXEC-TRAPS takes out as a trap condition"
    test)

  (defun split-traps (forms)
    "FORMS with each (if TEST (raise ...) ELSE) replaced by (progn
     (trap-cond TEST) ELSE), and (when TEST (raise ...)) by (trap-cond TEST)"
    (labels ((walk (x)
               (cond ((atom x) x)
                     ((eq (car x) 'quote) x)
                     ((and (eq (car x) 'if) (= (length x) 4) (trap-raise-p (third x)))
                      (list 'progn (list 'trap-cond (walk (second x))) (walk (fourth x))))
                     ((and (eq (car x) 'if) (= (length x) 3) (trap-raise-p (third x)))
                      (list 'trap-cond (walk (second x))))
                     ((and (eq (car x) 'when) (= (length x) 3) (trap-raise-p (third x)))
                      (list 'trap-cond (walk (second x))))
                     (t (mapcar #'walk x)))))
      (mapcar #'walk forms)))

  (defun symexec-traps (forms)
    "what the canonical FORMS write when no trap condition holds (SYMEXEC of
     SPLIT-TRAPS), latest first, and their trap conditions in order"
    (let ((w (symexec (split-traps forms))))
      (values (remove-if (lambda (x) (equal (car x) '(:effect trap-cond))) w)
              (loop for x in (reverse w)
                    when (equal (car x) '(:effect trap-cond))
                      collect (if (eq (cdr x) :unknown) :unknown (second (cdr x)))))))

  (defun symexec (body &optional env)
    "-> the writes of BODY (alist place -> expression), latest first, and the
     final environment"
    (let* ((env (mapcar (lambda (b) (list (car b) (cdr b))) env))
           (w (catch 'unsupported
                (multiple-value-bind (v w) (sx-body body env nil)
                  (declare (ignore v))
                  (list w)))))
      (if (eq w :unsupported)
          (values (list (cons :unsupported :unknown))
                  (mapcar (lambda (b) (list (car b) :unknown)) env))
          (values (car w) env)))))

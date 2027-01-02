;;;; analysis.lisp - generic analyses of a description that a selection calls, its own analysis given as functions.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The parts of a width analysis that belong to no pair and no ISA: the bits a register of a file holds
;;;; (FILE-VALUE-WIDTH), the registers narrower than their places (NARROW-REGISTERS), an invariant that every
;;;; instruction's writes keep (WRITES-KEEP-WIDTHS-P), the widths that a declaration of the state gives
;;;; (STATE-INT-FIELDS, STATE-READ-WIDTH) or a call's (DECLARED-CALL-WIDTH), the bounds of a quotient and a
;;;; remainder (QUOTIENT-REMAINDER-WIDTH), and a choice read arm by arm under its test's facts (WIDTH-BY-ARMS,
;;;; ZERO-TEST-FACTS). The analysis of a value itself (its width, the ranges a test gives) is the caller's
;;;; (isel's UWIDTH, CONST-RANGE, TEST-RANGES): each function here takes it as an argument, so that core loads
;;;; first and names no ISA.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun file-value-width (isa f)
    "the bits a register of file F of ISA holds as every write gives it (DEFREGS: set-reg's value is already of
     the file's width): its width, a model's form ((model-value :xlen)) resolved for ISA's model; its slot's
     storage when the width is no number"
    (let* ((wf (rf-width f))
           (m (and (consp wf) (eq (car wf) 'model-value) (isa-model isa nil)))
           (w (if m (getf (find-model m) (second wf)) wf)))
      (if (integerp w) w (rf-storage f))))

  (defun static-file-width (isa name)
    "the width of ISA's register file NAME, nil when it has no static one"
    (let* ((f (regs-file isa name nil))
           (w (and f (let ((*isa-context* isa)) (static-value (rf-width f) nil)))))
      (and (integerp w) w)))

  (defun signed-order-p (c word)
    "is C an ordering of sign-extended values of less than WORD bits, (sext n x), or of one and a constant
     that WORD signed bits hold?"
    (flet ((narrow-p (x)
             (and (consp x) (eq (car x) 'sext) (= (length x) 3) (integerp (second x)) (< 0 (second x) word))))
      (and (consp c) (member (car c) '(< > <= >=)) (= (length c) 3)
           (some #'narrow-p (cdr c))
           (every (lambda (x)
                    (or (narrow-p x)
                        (and (integerp x) (<= (- (ash 1 (1- word))) x (1- (ash 1 (1- word)))))))
                  (cdr c)))))

  (defun compares-bare-p (ops body p)
    "does BODY compare P by one of OPS as it stands, not through a form such as (sext w p) that reads its
     low bits alone?"
    (and (consp body)
         (or (and (member (car body) ops) (member p (cdr body)) t)
             (some (lambda (x) (compares-bare-p ops x p)) (cdr body)))))

  (defun narrow-registers (isa)
    "((file . width) ...): ISA's GPR file and its registers of a file of one (DEFREGS) whose width
     (FILE-VALUE-WIDTH) is below their :storage (32 bits in places of 64)"
    (loop for f in (find-regs isa nil)
          for w = (and (rf-storage f) (or (eq (rf-role f) :gpr) (null (rf-count f))) (file-value-width isa f))
          when (and (integerp w) (< w (rf-storage f)))
            collect (cons f w)))

  (defun writes-keep-widths-p (insns within limit width)
    "true when each write (place . value) of each of INSNS to a place that LIMIT bounds (place -> bits, or nil)
     has a value of at most that many bits (WIDTH: value -> bits, or nil; a value :unknown has none): an
     induction over the instructions, which holds for all of them or for none. WITHIN (insn fn) calls FN on
     INSN's writes in INSN's context (its fields' widths), and returns what FN returns"
    (dolist (i insns t)
      (unless (funcall within i
                       (lambda (writes)
                         (every (lambda (x)
                                  (let ((l (funcall limit (car x))))
                                    (or (null l)
                                        (let ((u (and (not (eq (cdr x) :unknown)) (funcall width (cdr x)))))
                                          (and u (<= u l))))))
                                writes)))
        (return nil))))

  (defun state-int-fields (isa)
    "((accessor slot . bits) ...): the integer fields of ISA's state struct that no DEFREGS file and no
     DEFCONTROL place (PC, NPC) names, SLOT the struct's own slot name, BITS its type's: a register the
     description keeps as a plain field"
    (let* ((info (find-isa isa)) (st (and info (isa-state info)))
           (ctrl (find-control isa nil))
           (taken (append (mapcar #'rf-slot (find-regs isa nil))
                          (and ctrl (loop for k in '(:pc :npc)
                                          for f = (getf ctrl k)
                                          when (consp f) collect (car f))))))
      (and st
           (loop for (name type) in (struct-slot-specs st)
                 for bits = (int-type-bits type)
                 for acc = (find-symbol (concatenate 'string (symbol-name st) "-" (symbol-name name))
                                        (symbol-package st))
                 when (and bits acc (not (member acc taken)))
                   collect (list* acc name bits)))))

  (defun state-array-element-bits (isa acc)
    "the bits of an element of ISA's state slot whose accessor is ACC, an array its initform makes with an
     integer :element-type ((make-array 32 :element-type '(unsigned-byte 32))); nil else"
    (let* ((info (find-isa isa)) (st (and info (isa-state info))))
      (when st
        (dolist (s #+ctil (get st '%struct-slots)
                   #-ctil (mapcar (lambda (d) (list (clos:slot-definition-name d) (clos:slot-definition-initform d)))
                                  (clos:class-slots (find-class st)))
                   nil)
          (let ((a (find-symbol (concatenate 'string (symbol-name st) "-" (symbol-name (first s))) (symbol-package st)))
                (init (second s)))
            (when (eq a acc)
              (return
                (and (consp init) (eq (car init) 'make-array)
                     (let ((et (getf (cddr init) :element-type)))
                       (and (consp et) (eq (car et) 'quote) (int-type-bits (second et))))))))))))

  (defun state-read-width (isa x fields)
    "the bits of X, a read of ISA's state the description keeps outside DEFREGS, by its declaration: (ACC
     CPU) of an integer slot (FIELDS, STATE-INT-FIELDS' entries or the caller's of the same form), or
     (aref (ACC CPU) i) of an array slot (STATE-ARRAY-ELEMENT-BITS); nil for anything else"
    (cond ((and (consp x) (symbolp (car x)) (= (length x) 2) (symbolp (second x)))
           (cddr (assoc (car x) fields)))
          ((and (consp x) (eq (car x) 'aref) (= (length x) 3) (consp (second x)) (= (length (second x)) 2)
                (symbolp (car (second x))) (symbolp (second (second x))))
           (state-array-element-bits isa (car (second x))))))

  (defun declared-call-width (x)
    "the bits of X, a call whose declaration gives its result's width: a DEFCALL's result bits, or a bus
     read's (DEFBUS: :bus-read-bits on its name, a machine's own definition of it too); nil for any other"
    (and (consp x) (symbolp (car x)) (car x)
         (let ((info (find-call (car x))))
           (or (and info (call-result-bits info))
               (let ((n (get (car x) :bus-read-bits))) (and (integerp n) n))))))

  (defun remainder-divisor (a p)
    "B when P is (* (truncate A B) B) or (* B (truncate A B)), so that (- A P) is A's remainder by B; else nil"
    (and (consp p) (eq (car p) '*) (= (length p) 3)
         (let* ((q (find-if (lambda (y) (and (consp y) (eq (car y) 'truncate) (= (length y) 3) (equal (second y) a)))
                            (cdr p)))
                (other (and q (if (eq q (second p)) (third p) (second p)))))
           (and q (equal other (third q)) other))))

  (defun quotient-remainder-width (x width low)
    "the bits of X, a quotient or a remainder of values never negative (WIDTH: x -> its bits as such a value,
     or nil): (truncate a b) no wider than a, where b is not 0 by the low end of its range (LOW: x -> it, or
     nil; at 0 TRUNCATE has no value, and a prover's division gives one of its own); the spelling
     (- a (* (truncate a b) b)) of the same a and b, either order of the product, below b. Nil for another X"
    (cond ((and (consp x) (eq (car x) 'truncate) (= (length x) 3) (funcall width (third x))
                (let ((lo (funcall low (third x)))) (and lo (>= lo 1))))
           (funcall width (second x)))
          ((and (consp x) (eq (car x) '-) (= (length x) 3) (remainder-divisor (second x) (third x))
                (funcall width (second x)))
           (funcall width (remainder-divisor (second x) (third x))))))

  (defun zero-test-facts (test truth width)
    "((x 1)) when TEST is (= x 0) or (= 0 x), false (TRUTH nil), and WIDTH (x -> bits, or nil) says x is never
     negative: x is then at least 1 (a divisor that the else arm of its zero test reads); else nil. A fact of
     a scan's arms alone (WIDTH-BY-ARMS): a lower bound with no upper one, in the facts every cover reads, can
     make a rewrite loop"
    (and (not truth) (consp test) (eq (car test) '=) (= (length test) 3)
         (let ((x (cond ((eql (third test) 0) (second test)) ((eql (second test) 0) (third test)))))
           (and (consp x) (funcall width x) (list (list* x 1 nil))))))

  (defun width-by-arms (x width assume)
    "WIDTH of X (x -> bits, or nil), each arm of a choice (if test a b) in it read under what its test says
     there: ASSUME (test truth facts fn) calls FN with TEST's facts at TRUTH and FACTS (ZERO-TEST-FACTS') in
     effect. The larger of the arms' bounds, nil where an arm has none"
    (if (and (consp x) (eq (car x) 'if) (= (length x) 4))
        (let ((a (funcall assume (second x) t nil (lambda () (width-by-arms (third x) width assume))))
              (b (funcall assume (second x) nil (zero-test-facts (second x) nil width)
                          (lambda () (width-by-arms (fourth x) width assume)))))
          (and a b (max a b)))
        (funcall width x)))

  (defun range-facts-bounds (x facts)
    "-> lo, hi implied for X by FACTS ((expr l . h) ...), either nil when unbounded"
    (let ((lo nil) (hi nil))
      (dolist (f facts (values lo hi))
        (when (equal (car f) x)
          (when (cadr f) (setq lo (if lo (max lo (cadr f)) (cadr f))))
          (when (cddr f) (setq hi (if hi (min hi (cddr f)) (cddr f))))))))

  (defun merge-range-bounds (lo hi flo fhi)
    "Intersect [LO, HI] with [FLO, FHI] (nil means unbounded). Returns (values mlo mhi ok)."
    (let ((mlo (if (and lo flo) (max lo flo) (or lo flo)))
          (mhi (if (and hi fhi) (min hi fhi) (or hi fhi))))
      (if (and mlo mhi (> mlo mhi))
          (values nil nil nil)
          (values mlo mhi t))))

  (defun filter-new-range-facts (facts existing base-bounds-fn)
    "Filter FACTS ((expr l . h) ...) against EXISTING facts and BASE-BOUNDS-FN (expr -> lo, hi).
     Returns (values :contradiction nil) on contradiction, else (values :ok new-facts)."
    (let ((combined existing)
          (new-facts nil))
      (dolist (f facts (values :ok (nreverse new-facts)))
        (let ((e (car f)) (nlo (cadr f)) (nhi (cddr f)))
          (multiple-value-bind (flo fhi) (range-facts-bounds e combined)
            (multiple-value-bind (clo chi) (funcall base-bounds-fn e)
              (multiple-value-bind (blo bhi ok1) (merge-range-bounds clo chi flo fhi)
                (multiple-value-bind (mlo mhi ok2) (merge-range-bounds blo bhi nlo nhi)
                  (declare (ignore mlo mhi))
                  (unless (and ok1 ok2)
                    (return-from filter-new-range-facts (values :contradiction nil))))
                (when (or (and nlo (or (null blo) (> nlo blo)))
                          (and nhi (or (null bhi) (< nhi bhi))))
                  (push f new-facts))
                (push f combined))))))))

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
          ((and (eq (car test) '=) (= (length test) 3) (member (third test) '(0 1))
                (consp (second test)) (eq (car (second test)) 'b2i) (= (length (second test)) 2))
           (test-ranges (second (second test)) (if (eql (third test) 1) truth (not truth))))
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

  (defun range-assume-dag (x facts uwidth-no-facts-fn const-range-fn)
    "X with each unwrapped sum or difference in it that is never negative where it stands
     (by FACTS and the enclosing IF tests, TEST-RANGES), and whose width is unknown without
     them (UWIDTH-NO-FACTS-FN), wrapped as (wrap w ...), w from CONST-RANGE-FN (expr facts
     -> lo, hi). Walks X as a DAG, preserving EQ sharing on unchanged subforms and reusing
     memoisation whenever no fact relevant to an unwrapped sum or difference is added."
    (let ((seen (make-hash-table :test 'eq))
          (has-pm (make-hash-table :test 'eq))
          (pm-subs (make-hash-table :test 'equal))
          (pm-seen (make-hash-table :test 'eq)))
      (labels ((mark-sub (y)
                 (cond ((or (null y) (integerp y) (keywordp y) (eq y t)) nil)
                       ((atom y) (setf (gethash y pm-subs) t))
                       ((or (eq (car y) 'quote) (gethash y pm-seen)) nil)
                       (t (setf (gethash y pm-seen) t (gethash y pm-subs) t)
                          (mapc #'mark-sub (cdr y)))))
               (scan (y)
                 (cond ((or (atom y) (eq (car y) 'quote)) nil)
                       ((nth-value 1 (gethash y seen)) (gethash y has-pm))
                       (t (setf (gethash y seen) t)
                          (let ((hit nil))
                            (cond ((and (eq (car y) 'wrap) (integerp (second y))
                                        (consp (third y)) (member (car (third y)) '(+ -)))
                                   (dolist (z (cdr (third y))) (when (scan z) (setq hit t))))
                                  (t (when (member (car y) '(+ -)) (setq hit t) (mark-sub y))
                                     (dolist (z (cdr y)) (when (scan z) (setq hit t)))))
                            (setf (gethash y has-pm) hit)))))
               (ra-sub (y tr cur-facts m)
                 (if (not (gethash y has-pm))
                     y
                     (let ((add (and tr (remove-if (lambda (r)
                                                     (or (not (gethash (car r) pm-subs))
                                                         (member r cur-facts :test #'equal)))
                                                   tr))))
                       (if add
                           (ra y (append add cur-facts) (make-hash-table :test 'eq))
                           (ra y cur-facts m)))))
               (ra (y cur-facts m)
                 (cond ((or (atom y) (eq (car y) 'quote) (not (gethash y has-pm))) y)
                       ((gethash y m))
                       (t (setf (gethash y m)
                                (cond ((and (eq (car y) 'if) (= (length y) 4))
                                       (let* ((c (ra (second y) cur-facts m))
                                              (a (ra-sub (third y) (test-ranges (second y) t) cur-facts m))
                                              (b (ra-sub (fourth y) (test-ranges (second y) nil) cur-facts m)))
                                         (if (and (eq c (second y)) (eq a (third y)) (eq b (fourth y)))
                                             y (list 'if c a b))))
                                      ((and (eq (car y) 'wrap) (integerp (second y))
                                            (consp (third y)) (member (car (third y)) '(+ -)))
                                       (let* ((args (cdr (third y)))
                                              (nargs (mapcar (lambda (z) (ra z cur-facts m)) args)))
                                         (if (every #'eq nargs args)
                                             y (list 'wrap (second y) (cons (car (third y)) nargs)))))
                                      (t (let* ((args (cdr y))
                                                (nargs (mapcar (lambda (z) (ra z cur-facts m)) args))
                                                (ny (if (every #'eq nargs args) y (cons (car y) nargs))))
                                           (if (and cur-facts (member (car y) '(+ -))
                                                    (not (funcall uwidth-no-facts-fn y)))
                                               (multiple-value-bind (lo hi) (funcall const-range-fn y cur-facts)
                                                 (if (and lo (>= lo 0))
                                                     (list 'wrap (max 1 (integer-length hi)) ny)
                                                     ny))
                                               ny)))))))))
        (if (not (scan x)) x (ra x facts (make-hash-table :test 'eq))))))

  (defun bounded-counts (x not-negative-p)
    "X with the count of each shift that the tests around it hold in 0 .. 2^k - 1 (k at most 6) as its low k bits: in
     (if (>= n 32) 0 (ash y n)) the shift is (ash y (wrap 5 n)), the same there, and what a host does that shifts by the
     low bits of its count. A bit at such a place is a shift and the bit at 0, and a minimum the choice that it is: the
     forms a cover may find tiles for. NOT-NEGATIVE-P says of a value that it is not below 0"
    (let ((memo (make-hash-table :test 'eq)))
      (labels ((range (n facts)
                 (if (integerp n)
                     (values n n)
                     (let ((lo (and (consp n) (funcall not-negative-p n) 0)) (hi nil))
                       (flet ((within (l h) (when l (setq lo (if lo (max lo l) l))) (when h (setq hi (if hi (min hi h) h)))))
                         (loop for (e l . h) in facts when (equal e n) do (within l h))
                         (when (and (consp n) (= (length n) 3) (member (car n) '(min -)))
                           (multiple-value-bind (la ha) (range (second n) facts)
                             (multiple-value-bind (lb hb) (range (third n) facts)
                               (if (eq (car n) 'min)
                                   (within (and la lb (min la lb)) (if (and ha hb) (min ha hb) (or ha hb)))
                                   (within (and la hb (- la hb)) (and ha lb (- ha lb))))))))
                       (values lo hi))))
               (low (n facts)
                 (multiple-value-bind (lo hi) (if (consp n) (range n facts) (values nil nil))
                   (if (and lo hi (<= 0 lo hi 63)) (list 'wrap (max 1 (integer-length hi)) (walk n facts)) (walk n facts))))
               (told (test truth)
                 ;; a value that is not below 0 and is not 0 is 1 at the least
                 (append (test-ranges test truth)
                         (and (not truth) (consp test) (eq (car test) '=) (eql (third test) 0) (consp (second test))
                              (funcall not-negative-p (second test))
                              (list (list* (second test) 1 nil)))))
               (walk (y facts)
                 (if (or (atom y) (eq (car y) 'quote))
                     y
                     (let ((known (or (gethash facts memo) (setf (gethash facts memo) (make-hash-table :test 'eq)))))
                       (or (gethash y known) (setf (gethash y known) (walk-1 y facts))))))
               (walk-1 (y facts)
                 (cond ((and (eq (car y) 'if) (= (length y) 4))
                        (destructuring-bind (test a b) (cdr y)
                          (list 'if (walk test facts) (walk a (append (told test t) facts))
                                (walk b (append (told test nil) facts)))))
                       ((and (eq (car y) 'ash) (= (length y) 3))
                        (let ((n (third y)))
                          (list 'ash (walk (second y) facts)
                                (if (and (consp n) (eq (car n) '-) (= (length n) 2))
                                    (list '- (low (second n) facts))
                                    (low n facts)))))
                       ((and (eq (car y) 'bit-at) (= (length y) 3) (consp (third y)) (>= (or (range (third y) facts) -1) 0))
                        (list 'wrap 1 (list 'ash (walk (second y) facts) (list '- (low (third y) facts)))))
                       ((and (eq (car y) 'min) (= (length y) 3))
                        (let ((a (walk (second y) facts)) (b (walk (third y) facts))) (list 'if (list '< a b) a b)))
                       (t (cons (car y) (mapcar (lambda (z) (walk z facts)) (cdr y)))))))
        (walk x nil))))

  (defun mask-and-not (x)
    "X with each (logandc2 Y C), C a constant, inside a (wrap W ...) as the mask (logand Y M), M the bits below
     W that C leaves: the form a cover may find tiles for where the and-not has none. The low W bits pass
     through the bitwise operations and an IF's arms"
    (let ((memos (make-hash-table)))
      (labels ((under (x w) ; the width W of the wrap around X, or NIL; a memo for each, as the answer depends on both
                 (if (atom x) x
                     (dag-rewrite
                      (lambda (y walk)
                        (cond ((and (eq (car y) 'wrap) (integerp (second y)) (= (length y) 3)
                                    (not (eql (second y) w)))
                                (let ((z (under (third y) (second y))))
                                  (values (if (eq z (third y)) y (list 'wrap (second y) z)) t)))
                              ((consp (car y)) ; a LET's bindings, a COND's clause: the head is a part as well
                               (let ((parts (mapcar (lambda (z) (under z nil)) y)))
                                 (values (if (every #'eq parts y) y parts) t)))
                              ((or (null w) (member (car y) '(logior logand logxor))
                                   (and (eq (car y) 'wrap) (eql (second y) w)))
                               (values nil nil))
                              ((and (eq (car y) 'logandc2) (= (length y) 3) (integerp (third y)))
                               (values (list 'logand (funcall walk (second y))
                                             (logand (lognot (third y)) (1- (ash 1 w)))) t))
                              ((and (eq (car y) 'if) (= (length y) 4))
                               (let ((c (under (second y) nil))
                                     (a (funcall walk (third y)))
                                     (b (funcall walk (fourth y))))
                                 (values (if (and (eq c (second y)) (eq a (third y)) (eq b (fourth y)))
                                             y (list 'if c a b)) t)))
                              (t (values (under y nil) t))))
                      x
                      (or (gethash w memos)
                          (setf (gethash w memos) (make-hash-table :test 'eq)))))))
        (under x nil))))

  (defun modular-width (var form)
    "w when every use of VAR in FORM is under a (wrap v ...), (sext v ...),
     carry-out/borrow-out/add-overflow/sub-overflow at width v (v <= w), or
     masked by a non-negative integer of v bits, through + - *, the logic
     operations and left shifts only (the largest such v); else nil. The mask
     is STRIP-OPERAND-WRAPS's: x86's SHR r/m32, CL reads (logand cl 31) once
     CL's own wrap is gone, a count used modulo 2^5. One failure ends the walk,
     so a list that passed at a width is not walked at that width again"
    (let ((most 0) (passed (make-hash-table)))
      (labels ((walk (x m)
                 (cond ((equal x var) (when m (setq most (max most m)) t))
                       ((atom x) t)
                       ((eq (car x) 'quote) t)
                       (t (let ((at (or (gethash m passed) (setf (gethash m passed) (make-hash-table :test 'eq)))))
                            (or (gethash x at) (setf (gethash x at) (parts x m)))))))
               (parts (x m)
                 (cond ((and (member (car x) '(wrap sext)) (integerp (second x)))
                        (walk (third x) (if m (min m (second x)) (second x))))
                       ((and (member (car x) '(carry-out borrow-out add-overflow sub-overflow))
                             (integerp (second x)) (> (second x) 0) (<= 4 (length x) 5))
                        (and (walk (third x) (second x))
                             (walk (fourth x) (second x))
                             (or (null (fifth x)) (walk (fifth x) nil))))
                       ((and (eq (car x) 'bit-field) (integerp (third x)) (integerp (fourth x))
                             (>= (third x) 0) (>= (fourth x) 0))
                        (walk (second x) (max 1 (+ (third x) (fourth x)))))
                       ((and (eq (car x) 'bit-at) (integerp (third x)) (>= (third x) 0))
                        (walk (second x) (1+ (third x))))
                       ((eq (car x) 'logand)
                        (let ((mw m))
                          (dolist (y (cdr x))
                            (when (and (integerp y) (>= y 0))
                              (let ((uw (integer-length y)))
                                (setq mw (if mw (min mw uw) uw)))))
                          (every (lambda (y) (walk y mw)) (cdr x))))
                       ((member (car x) '(+ - * logior logxor lognot))
                        (every (lambda (y) (walk y m)) (cdr x)))
                       ((and (eq (car x) 'ash) (integerp (third x)) (>= (third x) 0))
                        (walk (second x) m))
                       (t (every (lambda (y) (walk y nil)) (cdr x))))))
        (and (walk form nil) (> most 0) most))))

  (defun decide-comparison-from-bounds (op l1 h1 l2 h2)
    "Decide comparison OP (< <= > >= = /=) between possibly one-sided bounds [L1, H1] and [L2, H2]; returns t, nil, or :unknown."
    (case op
      (<  (cond ((and h1 l2 (< h1 l2)) t)  ((and l1 h2 (>= l1 h2)) nil) (t :unknown)))
      (<= (cond ((and h1 l2 (<= h1 l2)) t) ((and l1 h2 (> l1 h2)) nil)  (t :unknown)))
      (>  (cond ((and l1 h2 (> l1 h2)) t)  ((and h1 l2 (<= h1 l2)) nil) (t :unknown)))
      (>= (cond ((and l1 h2 (>= l1 h2)) t) ((and h1 l2 (< h1 l2)) nil)  (t :unknown)))
      (=  (cond ((and l1 h1 l2 h2 (= l1 h1 l2 h2)) t)
                ((or (and h1 l2 (< h1 l2)) (and l1 h2 (> l1 h2))) nil)
                (t :unknown)))
      (/= (cond ((and l1 h1 l2 h2 (= l1 h1 l2 h2)) nil)
                ((or (and h1 l2 (< h1 l2)) (and l1 h2 (> l1 h2))) t)
                (t :unknown)))
      (t :unknown)))

  (defun canon-write-ranks (isa body targets)
    "Execution-order ranks (higher = written later) for TARGETS from left-to-right SETF order in canonical BODY of ISA."
    (let ((ranks (make-hash-table :test 'equal))
          (slots (loop for f in (find-regs isa nil)
                       when (rf-slot f)
                         collect (list (rf-slot f) (eq (rf-role f) :gpr) (symbol-name (rf-name f)))))
          (pos 0))
      (labels ((place-key (p)
                 (cond ((atom p) nil)
                       ((eq (car p) :reg) (cons :gpr (second p)))
                       ((eq (car p) :rf)
                        (if (cddr p)
                            (list* :rf (symbol-name (second p)) (third p))
                            (cons :slot (symbol-name (second p)))))
                       ((eq (car p) :slot) (cons :slot (symbol-name (second p))))
                       ((and (eq (car p) 'aref) (consp (second p)) (symbolp (car (second p))))
                        (let ((s (find (car (second p)) slots :key #'first :test #'same-name-p)))
                          (when s (if (second s) (cons :gpr (third p)) (list* :rf (third s) (third p))))))
                       ((and (symbolp (car p)) (= (length p) 2))
                        (let ((s (find (car p) slots :key #'first :test #'same-name-p)))
                          (when s (cons :slot (third s)))))))
               (target-key (tg)
                 (case (car tg)
                   ((:gpr :reg) (cons :gpr (second tg)))
                   (:rf (if (cddr tg)
                            (list* :rf (symbol-name (second tg)) (third tg))
                            (cons :slot (symbol-name (second tg)))))
                   (:fpr (list* :rf "FPR" (second tg)))
                   (:slot (cons :slot (symbol-name (second tg))))))
               (walk (x)
                 (when (and (consp x) (not (eq (car x) 'quote)))
                   (cond ((eq (car x) 'setf)
                          (loop for tail on (cdr x) by #'cddr
                                for pl = (car tail) for val = (cadr tail)
                                do (walk val)
                                   (let ((k (place-key pl)))
                                     (when k (setf (gethash k ranks) (incf pos))))))
                         (t (mapc #'walk x))))))
        (walk body)
        (loop for tg in targets for i from 0
              collect (or (gethash (target-key tg) ranks) i)))))

  (defun choice-as-lane-map (x)
    "X, a choice (if TEST M N) of two lane maps (vmap W (lambda PARAMS LANE) registers...) of one width over the same
     registers, as one lane map with the choice in its lane: an ISA that tests a field before its lanes gives it as a
     choice. Another X as it is"
    (if (and (consp x) (eq (car x) 'if) (= (length x) 4))
        (let ((m (choice-as-lane-map (third x))) (n (choice-as-lane-map (fourth x))))
          (flet ((lane-map-p (y) (and (consp y) (eq (car y) 'vmap) (consp (third y)) (eq (car (third y)) 'lambda) (= (length (third y)) 3))))
            (if (and (lane-map-p m) (lane-map-p n) (eql (second m) (second n)) (equal (cdddr m) (cdddr n))
                     (= (length (second (third m))) (length (second (third n)))))
                (let ((ps (second (third m))))
                  `(vmap ,(second m)
                         (lambda ,ps (if ,(second x) ,(third (third m)) ,(sublis (mapcar #'cons (second (third n)) ps) (third (third n)))))
                         ,@(cdddr m)))
                x)))
        x))

  (defun alpha-norm-gensyms (expr)
    "EXPR with bound uninterned symbols (LET/LET*/LAMBDA) replaced by (:g . n) tags for cache keys"
    (let ((n 0) (seen nil)
          (bares (make-hash-table :test 'eq))
          (memos (make-hash-table :test 'eq)))
      (labels ((bind (v e2)
                 (if (and (symbolp v) (null (symbol-package v)))
                     (let ((nv (cons :g (incf n)))) (setq seen t) (values nv (cons (cons v nv) e2)))
                     (values v e2)))
               (bare (x)
                 (cond ((atom x) (not (and (symbolp x) (null (symbol-package x)))))
                       ((eq (car x) 'quote) t)
                       (t (eq (or (gethash x bares)
                                  (setf (gethash x bares)
                                        (if (loop for y on x
                                                  always (and (bare (car y)) (or (listp (cdr y)) (bare (cdr y)))))
                                            :yes :no)))
                              :yes))))
               ;; A shared list is walked once in each scope; one with a binder inside is walked again, since its
               ;; tags are numbered on.
               (walk (x env)
                 (cond ((atom x) (fresh x env))
                       ((bare x) x)
                       (t (let ((tab (or (gethash env memos)
                                         (setf (gethash env memos) (make-hash-table :test 'eq)))))
                            (or (gethash x tab)
                                (let* ((before n) (r (fresh x env)))
                                  (when (= n before) (setf (gethash x tab) r))
                                  r))))))
               (fresh (x env)
                 (cond ((symbolp x) (if (null (symbol-package x)) (or (cdr (assoc x env :test #'eq)) x) x))
                       ((or (atom x) (eq (car x) 'quote)) x)
                       ((and (member (car x) '(let let*)) (consp (cdr x)) (listp (second x)))
                        (let ((e2 env) (bs nil) (star (eq (car x) 'let*)))
                          (dolist (b (second x))
                            (let ((val (and (consp b) (walk (second b) (if star e2 env)))))
                              (multiple-value-bind (nv ne) (bind (if (consp b) (car b) b) e2)
                                (setq e2 ne) (push (if (consp b) (list nv val) nv) bs))))
                          (list* (car x) (nreverse bs) (mapcar (lambda (y) (walk y e2)) (cddr x)))))
                       ((and (eq (car x) 'lambda) (consp (cdr x)) (listp (second x)))
                        (let ((e2 env) (ps nil))
                          (dolist (v (second x))
                            (multiple-value-bind (nv ne) (bind v e2) (setq e2 ne) (push nv ps)))
                          (list* 'lambda (nreverse ps) (mapcar (lambda (y) (walk y e2)) (cddr x)))))
                       (t (cons (walk (car x) env) (mapcar (lambda (y) (walk y env)) (cdr x)))))))
        (let ((r (walk expr nil))) (if seen r expr)))))

  (defun fnv1a-64 (s)
    "64-bit FNV-1a digest of string S for content-addressed cache keys"
    (let ((h #xCBF29CE484222325)
          (prime #x100000001B3)
          (mask #xFFFFFFFFFFFFFFFF))
      (loop for ch across s
            do (setf h (logand (logxor h (char-code ch)) mask)
                     h (logand (* h prime) mask))
            finally (return h))))

  (defun pure-field-expr-p (x fields)
    "True iff X is a pure integer expression referencing only FIELDS and integer literals,
     returning (values ok size)."
    (labels ((walk (e)
               (cond
                 ((integerp e) (values t 1))
                 ((symbolp e)
                  (if (or (assoc e fields) (and (constantp e) (boundp e) (integerp (symbol-value e))))
                      (values t 1)
                      (values nil 0)))
                 ((not (consp e)) (values nil 0))
                 ((and (eq (car e) 'quote) (integerp (second e))) (values t 1))
                 ((member (car e) '(+ - * logand logior logxor lognot ash wrap ldb dpb byte ones
                                    bit-at integer-length mod rem truncate floor if = < > <= >=
                                    b2i sext zext rotl rotr bswap and or not))
                  (let ((sz 1))
                    (dolist (arg (cdr e) (values t sz))
                      (multiple-value-bind (ok s) (walk arg)
                        (unless ok (return-from walk (values nil 0)))
                        (incf sz s)))))
                 (t (values nil 0)))))
      (walk x)))

  (defun expr-obs-width (target root)
    "Maximum bit width W (<= 128) at which TARGET is observed inside ROOT, or :UNBOUNDED if any
     occurrence of TARGET is not masked by a modular width (WRAP / LOGAND / DPB). Returns 0 if absent."
    (labels ((uwidth-quick (e)
               (cond ((and (integerp e) (>= e 0)) (max 1 (integer-length e)))
                     ((and (consp e) (eq (car e) 'wrap) (integerp (second e)) (<= 1 (second e) 128))
                      (second e))
                     (t nil)))
             (walk (e mw)
               (cond
                 ((equal e target) (or mw :unbounded))
                 ((atom e) 0)
                 ((eq (car e) 'quote) 0)
                 ((and (eq (car e) 'wrap) (integerp (second e)) (<= 1 (second e) 128))
                  (walk (third e) (if mw (min mw (second e)) (second e))))
                 ((eq (car e) 'logand)
                  (let* ((args (cdr e)) (wmin mw))
                    (dolist (a args)
                      (let ((uw (uwidth-quick a)))
                        (when uw (setq wmin (if wmin (min wmin uw) uw)))))
                    (let ((res 0))
                      (dolist (a args res)
                        (let ((r (walk a wmin)))
                          (when (eq r :unbounded) (return-from walk :unbounded))
                          (when (> r res) (setq res r)))))))
                 ((member (car e) '(logior logxor lognot + - *))
                  (let ((res 0))
                    (dolist (a (cdr e) res)
                      (let ((r (walk a mw)))
                        (when (eq r :unbounded) (return-from walk :unbounded))
                        (when (> r res) (setq res r))))))
                 ((and (eq (car e) 'dpb) (consp (third e)) (eq (car (third e)) 'byte)
                       (integerp (second (third e))))
                  (let ((r1 (walk (second e) (second (third e))))
                        (r2 (walk (fourth e) mw)))
                    (if (or (eq r1 :unbounded) (eq r2 :unbounded)) :unbounded (max r1 r2))))
                 ((eq (car e) 'if)
                  (let ((rc (walk (second e) nil))
                        (rt (walk (third e) mw))
                        (rf (walk (fourth e) mw)))
                    (if (or (eq rc :unbounded) (eq rt :unbounded) (eq rf :unbounded))
                        :unbounded (max rc rt rf))))
                 ((member (car e) '(let let*))
                  (let ((res 0))
                    (dolist (b (second e))
                      (when (consp b)
                        (let ((r (walk (second b) nil)))
                          (when (eq r :unbounded) (return-from walk :unbounded))
                          (when (> r res) (setq res r)))))
                    (dolist (form (cddr e) res)
                      (let ((r (walk form mw)))
                        (when (eq r :unbounded) (return-from walk :unbounded))
                        (when (> r res) (setq res r))))))
                 (t
                  (let ((res 0))
                    (dolist (a (cdr e) res)
                      (let ((r (walk a nil)))
                        (when (eq r :unbounded) (return-from walk :unbounded))
                        (when (> r res) (setq res r)))))))))
      (walk root nil)))

  (defun abstract-pure-calls (a b pure-p)
    "-> A and B with each distinct call of a pure function (PURE-P form) - or (nth-value k ...) of one -
     a fresh variable of 64 bits, the variables ((name . 64) ...), and the test that two calls of one function
     (at the same value index) on equal arguments are equal (Ackermann's): the same function applied the same
     way gives the same value on both sides, whatever it computes; inner calls first"
    (let ((terms nil) (n 0))
      (labels ((intern-term (key)
                 (let ((hit (assoc key terms :test #'equal)))
                   (if hit
                       (cdr hit)
                       (let ((v (intern (format nil "%CALL~D" (incf n)) :core)))
                         (push (cons key v) terms)
                         v))))
               (term (x walk)
                 (cond ;; a plan's LET (its tiles' operands bound, PLAN-EXPR) put in, so that a call's arguments
                       ;; are the values themselves on both sides; a plan node marks no value
                       ((and (member (car x) '(let let*)) (consp (cdr x)) (consp (cddr x)) (null (cdddr x)))
                        (let ((env nil))
                          (dolist (bnd (second x))
                            (let ((v (if (consp bnd) (car bnd) bnd)) (e (if (consp bnd) (second bnd) nil)))
                              (push (cons v (if (and env (eq (car x) 'let*)) (dag-sublis env e) e)) env)))
                          (values (funcall walk (dag-sublis env (third x))) t)))
                       ((eq (car x) '%plan-node) (values (funcall walk (third x)) t))
                       ((and (eq (car x) 'nth-value) (= (length x) 3) (integerp (second x)) (>= (second x) 0)
                             (consp (third x)) (funcall pure-p (third x)))
                        (let ((k (second x)) (call (third x)))
                          (values (intern-term (cons (if (= k 0) (car call) (cons (car call) k)) (mapcar walk (cdr call)))) t)))
                       ((funcall pure-p x) (values (intern-term (cons (car x) (mapcar walk (cdr x)))) t)))))
        (let* ((a2 (dag-rewrite #'term a)) (b2 (dag-rewrite #'term b))
               (vars (mapcar (lambda (tv) (cons (cdr tv) 64)) terms))
               (same (loop for (t1 . v1) in terms
                           append (loop for (t2 . v2) in terms
                                        when (and (string< (symbol-name v1) (symbol-name v2)) (equal (car t1) (car t2))
                                                  (= (length t1) (length t2)))
                                          collect `(or (not (and ,@(mapcar (lambda (x y) `(= ,x ,y)) (cdr t1) (cdr t2))))
                                                       (= ,v1 ,v2))))))
          (values a2 b2 vars (and same `(and ,@same)))))))

  (defun abstract-common-field-exprs (a b assume fields simp-fn range-fn)
    "Replace large pure field subexpressions common to A and B (up to SIMP-FN) with sound bounded
     fresh input tags (:abs-common-u id w) / (:abs-common-s id w). Returns (values a' b' assume' count)."
    (when (null fields) (return-from abstract-common-field-exprs (values a b assume 0)))
    (let ((in-a (make-hash-table :test 'equal))
          (repl (make-hash-table :test 'equal))
          (seen-a (make-hash-table :test 'eq)) (seen-b (make-hash-table :test 'eq))
          (next 0))
      (labels ((bounds-of (ea eb)
                 (cond
                   ((and (consp ea) (eq (car ea) 'wrap) (integerp (second ea)) (<= 1 (second ea) 128))
                    (values :abs-common-u (second ea)))
                   ((and (consp eb) (eq (car eb) 'wrap) (integerp (second eb)) (<= 1 (second eb) 128))
                    (values :abs-common-u (second eb)))
                   (t
                    (let* ((wa (expr-obs-width ea a))
                           (wb (expr-obs-width eb b))
                           (wpa (if assume (expr-obs-width ea assume) 0))
                           (wpb (if assume (expr-obs-width eb assume) 0)))
                      (cond
                        ((and (integerp wa) (integerp wb) (integerp wpa) (integerp wpb))
                          (let ((w (max wa wb wpa wpb)))
                            (if (<= 1 w 128) (values :abs-common-u w) (values nil nil))))
                        (range-fn
                          (multiple-value-bind (lo hi) (funcall range-fn ea fields)
                            (cond ((null lo) (values nil nil))
                                  ((>= lo 0)
                                   (let ((w (max 1 (integer-length hi))))
                                     (if (<= w 128) (values :abs-common-u w) (values nil nil))))
                                  (t
                                   (let ((w (1+ (max (integer-length lo) (integer-length hi)))))
                                     (if (<= w 128) (values :abs-common-s w) (values nil nil)))))))
                        (t (values nil nil)))))))
               (new-p (e seen) (and (consp e) (not (gethash e seen)) (setf (gethash e seen) t)))
               (collect-a (e)
                 (when (new-p e seen-a)
                   (if (symbolp (car e))
                       (multiple-value-bind (ok sz) (pure-field-expr-p e fields)
                         (if (and ok (>= sz 16))
                             (setf (gethash (funcall simp-fn e) in-a) e)
                             (unless (eq (car e) 'quote)
                               (dolist (c (cdr e)) (collect-a c)))))
                       (progn (collect-a (car e)) (collect-a (cdr e))))))
               (find-b (e)
                 (when (new-p e seen-b)
                   (if (symbolp (car e))
                       (multiple-value-bind (ok sz) (pure-field-expr-p e fields)
                         (let ((ea (and ok (>= sz 16) (gethash (funcall simp-fn e) in-a))))
                           (if (and ea (not (gethash e repl)))
                               (let ((existing (gethash ea repl)))
                                 (if existing
                                     (setf (gethash e repl) existing)
                                     (multiple-value-bind (tag w) (bounds-of ea e)
                                       (when tag
                                         (let ((tok (list tag (incf next) w)))
                                           (setf (gethash ea repl) tok
                                                 (gethash e repl) tok))))))
                               (unless (eq (car e) 'quote)
                                 (dolist (c (cdr e)) (find-b c))))))
                       (progn (find-b (car e)) (find-b (cdr e))))))
               (common (e)
                 (let ((r (and (consp e) (or (gethash e repl) (and (eq (car e) 'quote) e))))) (values r (and r t)))))
        (collect-a a)
        (when (zerop (hash-table-count in-a))
          (return-from abstract-common-field-exprs (values a b assume 0)))
        (find-b b)
        (if (zerop next)
            (values a b assume 0)
            (destructuring-bind (a2 b2 assume2) (dag-walk #'common (list a b assume))
              (values a2 b2 assume2 next))))))

  (defun expr-has-float-or-unknown-p (x)
    "True when X contains :unknown, plan wrappers, or any float operator."
    (if (atom x) (eq x :unknown)
        (dag-some (lambda (y)
                    (or (member :unknown y) (member (car y) '(%plan-node let let*
                             fadd fsub fmul fdiv fsqrt ffma ffma-scale frem fcmp fcvt
                             feq flt fle funord fcmp-signals
                             fcvt-to-int fcvt-from-int int-to-f fflags
                             fmin fmax fminnum fmaxnum fsat
                             fround fround-int fround-parts fnan fneg fabs fcopysign
                             fquiet fdefault-nan fcanon fdaz fftz finfinity
                             fnan-p fsnan-p finf-p fzero-p fsubnormal-p fsign fsig funit-exp
                             frecip frsqrt)))) x)))

  (defun expr-trivial-same-p (a b simp-fn)
    "Fast-path syntactic identity check before invoking SAT (pure non-float expressions only)."
    (and (not (expr-has-float-or-unknown-p a))
         (not (expr-has-float-or-unknown-p b))
         (or (same-dag-p a b) (same-dag-p (funcall simp-fn a) (funcall simp-fn b)))))

  (defvar *prove-small-split* t "when non-nil, PROVE-SMALL-FIELD-SPLIT splits <=2-bit IF selector fields")
  (defvar *prove-bit-split-depth* 3 "max remaining recursive 1-bit field splits in PROVE-SMALL-FIELD-SPLIT")

  (defun bit-split-test-p (c fields)
    "True when C is (= (bit-at f bit) k) with symbol F in FIELDS, integer BIT >= 0, and K in {0, 1}."
    (and (consp c) (eq (car c) '=) (consp (cdr c)) (consp (cddr c)) (null (cdddr c))
         (let ((lhs (second c)) (k (third c)))
           (and (or (eql k 0) (eql k 1))
                (consp lhs) (eq (car lhs) 'bit-at)
                (consp (cdr lhs)) (consp (cddr lhs)) (null (cdddr lhs))
                (symbolp (second lhs))
                (assoc (second lhs) fields)
                (integerp (third lhs)) (>= (third lhs) 0)))))

  (defun if-test-some (fn x)
    "the first value, not nil, that FN gives for a form inside the test of an IF of X (DAG-SOME)"
    (let ((asked (make-hash-table :test 'eq)))
      (dag-some (lambda (y) (and (eq (car y) 'if) (= (length y) 4) (dag-some fn (second y) asked))) x)))

  (defun find-bit-split-test (x fields)
    "First 1-bit field test (= (bit-at f bit) k) for a symbol F in FIELDS inside an IF test of X."
    (if-test-some (lambda (c) (and (bit-split-test-p c fields) c)) x))

  (defun subst-test-fold (x test val simp-fn)
    "Substitute boolean VAL (T or NIL) for subexpressions EQUAL to TEST in DAG X, folding constant IFs via SIMP-FN."
    (let ((memo (make-hash-table :test 'eq)))
      (labels ((w (y)
                 (cond ((and (consp y) (eq (car y) (car test)) (equal y test)) val)
                       ((or (atom y) (eq (car y) 'quote)) y)
                       (t (multiple-value-bind (h ok) (gethash y memo)
                            (when ok (return-from w h))
                            (let ((r (cond
                                       ((and (eq (car y) 'if) (consp (cdr y)) (consp (cddr y)) (consp (cdddr y)) (null (cddddr y)))
                                        (let ((c (funcall simp-fn (w (second y)))))
                                          (cond ((or (eq c t) (eql c 1)) (w (third y)))
                                                ((or (null c) (eql c 0)) (w (fourth y)))
                                                (t (list 'if c (w (third y)) (w (fourth y)))))))
                                       ((member (car y) '(let let*))
                                        (list* (car y)
                                               (mapcar (lambda (b) (if (consp b) (list (first b) (w (second b))) b)) (second y))
                                               (mapcar #'w (cddr y))))
                                       (t (cons (car y) (mapcar #'w (cdr y)))))))
                              (setf (gethash y memo) r)))))))
        (w x))))

  (defun find-small-split-field (x fields)
    "First <=2-bit field entry (sym . w) in FIELDS appearing in (= sym k) inside an IF test of X."
    (if-test-some (lambda (c)
                    (and (eq (car c) '=) (= (length c) 3) (symbolp (second c)) (integerp (third c))
                         (let ((fe (assoc (second c) fields))) (and fe (<= (cdr fe) 2) fe))))
                  x))

  (defun subst-field-fold (x f k simp-fn)
    "Substitute integer K for symbol F in DAG X, folding constant IF conditions via SIMP-FN."
    (let ((memo (make-hash-table :test 'eq)))
      (labels ((w (y)
                 (cond ((eq y f) k)
                       ((or (atom y) (eq (car y) 'quote)) y)
                       (t (multiple-value-bind (h ok) (gethash y memo)
                            (when ok (return-from w h))
                            (let ((r (cond
                                       ((and (eq (car y) 'if) (consp (cdr y)) (consp (cddr y)) (consp (cdddr y)) (null (cddddr y)))
                                        (let ((c (funcall simp-fn (w (second y)))))
                                          (cond ((or (eq c t) (eql c 1)) (w (third y)))
                                                ((or (null c) (eql c 0)) (w (fourth y)))
                                                (t (list 'if c (w (third y)) (w (fourth y)))))))
                                       ((member (car y) '(let let*))
                                        (list* (car y)
                                               (mapcar (lambda (b) (if (consp b) (list (first b) (w (second b))) b)) (second y))
                                               (mapcar #'w (cddr y))))
                                       (t (cons (car y) (mapcar #'w (cdr y)))))))
                              (setf (gethash y memo) r)))))))
        (w x))))

  (defun assume-conjuncts (expr)
    "Flatten nested (and ...) conjuncts of EXPR into a list; top-level NIL or T means empty,
     while NIL nested inside (and ...) is preserved as a false conjunct."
    (labels ((walk (e)
               (cond ((eq e t) nil)
                     ((and (consp e) (eq (car e) 'and)) (mapcan #'walk (cdr e)))
                     (t (list e)))))
      (when expr (walk expr))))

  (defun assume-implies-p (stronger weaker)
    "True when every conjunct of WEAKER appears verbatim in STRONGER (so STRONGER => WEAKER)."
    (let ((have (assume-conjuncts stronger)))
      (every (lambda (c) (member c have :test #'equal)) (assume-conjuncts weaker))))

  (defun assume-needed (assume fields names-fn &rest forms)
    "ASSUME without its tests (= F K) of a field F of FIELDS ((name . width) ...) that neither FORMS nor another of its
     tests names (NAMES-FN form (F)): with a K that F can have, what is proved of FORMS under ASSUME holds without them"
    (let ((all (assume-conjuncts assume)))
      (cons 'and (remove-if (lambda (c)
                              (let ((w (and (consp c) (eq (car c) '=) (= (length c) 3) (integerp (third c)) (cdr (assoc (second c) fields)))))
                                (and w (< -1 (third c) (ash 1 w))
                                     (notany (lambda (x) (funcall names-fn x (list (second c)))) (append forms (remove c all :test #'eq))))))
                            all))))

  (defun nested-static-if-test (x test-pred static-pred)
    "Walk DAG X for a nested (if TEST THEN ELSE) whose TEST satisfies TEST-PRED.
     For compound test expressions (CONSP (SECOND TEST)), skip pure-static leaves where both
     THEN and ELSE satisfy STATIC-PRED (such as constant bitmask blends), so proofs do not
     split exponentially on static mask bits."
    (let ((seen (make-hash-table :test 'eq)))
      (labels ((walk (y)
                 (when (and (consp y) (not (eq (car y) 'quote)) (not (gethash y seen)))
                   (setf (gethash y seen) t)
                   (cond ((and (eq (car y) 'if) (= (length y) 4) (funcall test-pred (second y))
                               (or (symbolp (second (second y)))
                                   (not (and static-pred
                                             (funcall static-pred (third y))
                                             (funcall static-pred (fourth y))))))
                          (second y))
                         ((member (car y) '(let let*))
                          (or (some (lambda (b) (and (consp b) (walk (second b)))) (second y))
                              (some #'walk (cddr y))))
                         (t (some #'walk (cdr y)))))))
        (walk x))))

  (defun prove-small-field-split (a b fields assume simp-fn unsat-fn prove-fn merge-fn)
    "If A or B branches on a <=2-bit field in FIELDS, prove each value k in 0..2^w-1 via PROVE-FN.
     Otherwise, if *PROVE-BIT-SPLIT-DEPTH* > 0 and A or B branches on a 1-bit (= (bit-at f bit) k)
     test on a field in FIELDS, split into the test-true and test-false arms.
     Returns the merged (:proved ...) result when every satisfiable arm is proved, else NIL."
    (let ((sf (and *prove-small-split* fields (or (find-small-split-field a fields) (find-small-split-field b fields)))))
      (cond
        (sf
         (let* ((f (car sf)) (n (ash 1 (cdr sf))) (rf (remove f fields :key #'car)) (res '(:proved)))
           (let ((*prove-small-split* nil))
             (dotimes (k n res)
               (let ((as2 (and assume (subst-field-fold assume f k simp-fn))))
                 (unless (and as2 (funcall unsat-fn as2 rf))
                   (let ((r (funcall prove-fn (subst-field-fold a f k simp-fn) (subst-field-fold b f k simp-fn) rf as2)))
                     (if (eq (car r) :proved)
                         (setq res (funcall merge-fn res r))
                         (return nil)))))))))
        ((and *prove-small-split* (> *prove-bit-split-depth* 0) fields)
         (let ((bt (or (find-bit-split-test a fields) (find-bit-split-test b fields))))
           (when bt
             (let ((res '(:proved))
                   (*prove-bit-split-depth* (1- *prove-bit-split-depth*)))
               (dolist (arm (list (cons t bt) (cons nil (list 'not bt))) res)
                 (let* ((val (car arm))
                        (guard (cdr arm))
                        (as2 (if assume (list 'and assume guard) guard)))
                   (unless (funcall unsat-fn as2 fields)
                     (let ((r (funcall prove-fn
                                       (subst-test-fold a bt val simp-fn)
                                       (subst-test-fold b bt val simp-fn)
                                       fields as2)))
                       (if (eq (car r) :proved)
                           (setq res (funcall merge-fn res r))
                           (return nil)))))))))))))

  (defun hoist-mem-read-if (x mem-read-p)
    "Hoist pure memory reads (satisfying MEM-READ-P on head symbol) out of IF trees in O(DAG) time:
     (if c (m w a ...) (m w b ...)) -> (m w (if c a b) ...) when op, width, and trailing args match."
    (let ((memo (make-hash-table :test 'eq)))
      (labels ((has-var-p (tree v)
                 (cond ((eq tree v) t)
                       ((consp tree) (or (has-var-p (car tree) v) (has-var-p (cdr tree) v)))
                       (t nil)))
               (mread-p (y) (and (consp y) (consp (cdr y)) (consp (cddr y)) (funcall mem-read-p (car y))))
               (walk (y)
                 (if (atom y)
                     y
                     (multiple-value-bind (hit found) (gethash y memo)
                       (when found (return-from walk hit))
                       (let* ((op (car y))
                              (res
                                (cond
                                  ((and (symbolp op) (string= (symbol-name op) "%PLAN-NODE")
                                        (consp (cdr y)) (consp (cddr y)) (null (cdddr y)))
                                   (let ((in (walk (third y))))
                                     (cond
                                       ((mread-p in) in)
                                       ((eq in (third y)) y)
                                       (t (list op (second y) in)))))
                                  ((and (eq op 'let) (consp (cdr y)) (consp (cddr y)) (null (cdddr y))
                                        (consp (second y)) (null (cdr (second y)))
                                        (consp (car (second y))) (consp (cdr (car (second y))))
                                        (null (cddr (car (second y)))) (symbolp (car (car (second y)))))
                                   (let* ((bind (car (second y))) (v (car bind)) (raw (second bind))
                                          (val (walk raw)) (body (walk (third y))))
                                     (cond
                                       ((and (mread-p body) (eq (third body) v)
                                             (not (has-var-p (second body) v)) (not (has-var-p (cdddr body) v)))
                                         (list* (car body) (second body) val (cdddr body)))
                                       ((and (eq val raw) (eq body (third y))) y)
                                       (t (list 'let (list (list v val)) body)))))
                                  ((and (eq op 'if) (consp (cdr y)) (consp (cddr y)) (consp (cdddr y)) (null (cddddr y)))
                                   (let ((c (walk (second y))) (t1 (walk (third y))) (e1 (walk (fourth y))))
                                     (cond
                                       ((and (mread-p t1) (mread-p e1) (eq (car t1) (car e1))
                                             (equal (second t1) (second e1)) (equal (cdddr t1) (cdddr e1)))
                                         (list* (car t1) (second t1) (list 'if c (third t1) (third e1)) (cdddr t1)))
                                       ((and (eq c (second y)) (eq t1 (third y)) (eq e1 (fourth y))) y)
                                       (t (list 'if c t1 e1)))))
                                  ((member op '(quote let let*)) y)
                                  (t (let ((changed nil) (args nil))
                                       (dolist (a (cdr y))
                                         (let ((na (walk a)))
                                           (unless (eq na a) (setq changed t))
                                           (push na args)))
                                       (if changed (cons op (nreverse args)) y))))))
                         (setf (gethash y memo) res))))))
        (walk x))))

  (defun chosen-loads (isa forms known)
    "how many loads one run of the body FORMS of ISA makes that its fields each choose by a test of their own, one
     after the other (A32's LDM: sixteen, a bit of the list for each). The branches of one test exclude each other, so
     the most of them counts, and a loop's body counts once. (KNOWN x vars): is X known when the instruction is
     translated, with the variables VARS ((name . width) ...) known too?"
    (let* ((m (find-mem isa nil)) (bus (and m (mem-bus m nil))) (vars nil)
           (readers (append '(mem-read wmem-read smem-read) (and bus (bus-names bus "READ" '(8 16 32 64 128))))))
      (labels ((reads (x) (and (consp x) (not (eq (car x) 'quote))
                               (or (member (car x) readers) (some #'reads (if (consp (car x)) x (cdr x))))))
               (sum (xs) (reduce #'+ xs :key #'walk))
               (most (xs) (reduce #'max xs :key #'sum :initial-value 0))
               ;; a test's branches (lists of forms): one load chosen where a branch has some and the other none
               (choice (test branches)
                 (max (most branches)
                      (if (and (some #'reads branches) (notevery #'reads branches) (funcall known test vars)) 1 0)))
               (walk (x)
                 (cond ((or (atom x) (eq (car x) 'quote)) 0)
                       ((and (member (car x) '(let let*)) (listp (second x)))
                        ;; a variable of fields alone is as known as they are
                        (let ((outer vars) (n 0))
                          (dolist (b (second x))
                            (when (consp b)
                              (incf n (walk (second b)))
                              (when (funcall known (second b) vars) (push (cons (first b) 64) vars))))
                          (incf n (sum (cddr x)))
                          (setq vars outer)
                          n))
                       ((eq (car x) 'if) (choice (second x) (list (list (third x)) (list (fourth x)))))
                       ((member (car x) '(when unless)) (choice (second x) (list (cddr x) nil)))
                       ((member (car x) '(case ecase)) (most (mapcar #'cdr (cddr x))))
                       ((eq (car x) 'cond) (most (cdr x)))
                       ((consp (car x)) (sum x))
                       (t (sum (cdr x))))))
        (sum forms))))

  (defun chosen-loads-why (isa forms most known)
    "why an instruction of the body FORMS has no plan whatever is searched, or nil: its fields choose more than MOST
     loads, each by a test of its own (CHOSEN-LOADS). Each is a register's new value or its old one, so the cases
     double with each, and a search of them ends at its budget with nothing"
    (let ((n (chosen-loads isa forms known)))
      (and (> n most) (format nil "no case: ~D loads, each chosen by a test of the fields" n))))

  (defun expr-lpt-weight (expr nfields)
    "Heuristic complexity weight of EXPR + NFIELDS for longest-processing-time-first scheduling."
    (labels ((w (x)
               (cond ((atom x)
                      (if (symbolp x)
                          (let ((n (symbol-name x)))
                            (cond ((or (member x '(vmap vsplat * fadd fsub fmul fdiv fsqrt ffma fcvt fround fcmp))
                                       (and (>= (length n) 3) (string= n "FP-" :end1 3))
                                       (and (>= (length n) 4) (string= n "FMA" :end1 3))) 40)
                                  ((eq x 'if) 12)
                                  ((member x '(ash rotr rotl)) 10)
                                  (t 1)))
                          1))
                     (t (+ 1 (w (car x)) (w (cdr x)))))))
      (+ (w expr) (* 4 nfields))))

  (defun lru-ctx-table (box l f z r rf drop-fn)
    "Fast-path LRU context EQ hash table lookup in BOX = (ctxs . aux) keyed by (L F Z R RF)."
    (let* ((ctxs (car box)) (head (car ctxs)))
      (when head
        (let ((c (car head)))
          (when (and (eq (first c) l) (eq (second c) f) (eq (third c) z) (eq (fourth c) r) (eq (fifth c) rf))
            (return-from lru-ctx-table (cdr head)))))
      (let ((hit (dolist (e (cdr ctxs))
                   (let ((c (car e)))
                     (when (and (eq (first c) l) (eq (second c) f) (eq (third c) z) (eq (fourth c) r) (eq (fifth c) rf))
                       (return e))))))
        (cond (hit (setf (car box) (cons hit (remove hit ctxs :test #'eq))) (cdr hit))
              (t (when (>= (length ctxs) 16)
                   (let ((old (cdr (car (last ctxs))))) (clrhash old) (when drop-fn (funcall drop-fn old)))
                   (setq ctxs (butlast ctxs)))
                 (let ((tab (make-hash-table :test 'eq)))
                   (setf (car box) (cons (cons (list l f z r rf) tab) ctxs)) tab))))))

  (defun lru-ctx-put (box tab key val lim drop-fn)
    "Store KEY->VAL in TAB of BOX, checking global entry cap LIM every 256 inserts."
    (when (zerop (logand (hash-table-count tab) 255))
      (let* ((ctxs (car box))
             (total (loop for e in ctxs sum (hash-table-count (cdr e)))))
        (when (>= total lim)
          (loop while (and (>= total lim) (cdr ctxs)) for tail = (car (last ctxs))
                do (decf total (hash-table-count (cdr tail))) (clrhash (cdr tail))
                   (when drop-fn (funcall drop-fn (cdr tail))) (setq ctxs (butlast ctxs)))
          (setf (car box) ctxs)
          (when (>= total lim) (clrhash (cdr (car ctxs))) (when drop-fn (funcall drop-fn (cdr (car ctxs))))))))
    (setf (gethash key tab) val))

  (defun ctx-memo-table (box ctx &optional (cap 4096))
    "Return EQUAL hash table in BOX = (ctx . tab), clearing it when CTX differs (elementwise EQ) or count >= CAP."
    (let ((old (car box)) (tab (cdr box)))
      (unless (and tab (= (length old) (length ctx)) (every #'eq old ctx))
        (if tab (clrhash tab) (setq tab (make-hash-table :test 'equal)))
        (setf (car box) ctx (cdr box) tab))
      (when (>= (hash-table-count tab) cap) (clrhash tab))
      tab))

  (defun ctx-tables-used (tables ctx limit)
    "TABLES, ((context . EQUAL table) ...) by their last use, with the table of CTX (elementwise EQ) first: its own where
     TABLES has one, else a new one, and then the one used longest ago is dropped where TABLES has LIMIT"
    (let ((e (find-if (lambda (b) (every #'eq (car b) ctx)) tables)))
      (cond ((and e (eq e (car tables))) tables)
            (e (cons e (remove e tables :test #'eq)))
            (t (cons (cons ctx (make-hash-table :test 'equal))
                     (if (>= (length tables) limit) (subseq tables 0 (1- limit)) tables))))))

  (defun plan-cost-fast-table (box kind model bypass regs held-leaves)
    "Return an EQL hash table for scalar/lane/vector KIND within BOX = (nil (kind fc tab) ...),
     clearing only KIND's table when its (MODEL BYPASS REGS HELD-LEAVES) context changes."
    (when (case kind ((:i64 :lane64 :lane32 :lane16 :lane8 :v128) t))
      (let ((entry (assoc kind (cdr box) :test #'eq)))
        (unless entry
          (setq entry (list kind (list nil nil nil nil) (make-hash-table :test 'eql)))
          (push entry (cdr box)))
        (let ((fc (second entry)) (ht (third entry)))
          (unless (and (eq (first fc) model) (eql (second fc) bypass)
                       (eql (third fc) regs) (equal (fourth fc) held-leaves))
            (clrhash ht)
            (setf (first fc) model (second fc) bypass (third fc) regs (fourth fc) held-leaves))
          ht))))

  (export '(cover-dag-dp static-file-width signed-order-p compares-bare-p))

  (defun cover-dag-dp (nslots leaves edges &key (max-rounds 64))
    "Solve a flat-array DAG tree-cover DP via native C covercore (CVRC-DP-*).
     LEAVES is a list of (slot . cost); EDGES is a list of (slot tile-id tile-cost . child-slots)
     with 0..4 child slots. Returns (values costs choices) vectors of length NSLOTS, or (values nil nil)
     if the problem exceeds covercore capacity."
    (if (= (cvrc-dp-reset nslots) 0)
        (values nil nil)
        (let* ((edge-vec (make-array (length edges) :initial-element nil))
               (costs (make-array nslots :initial-element nil))
               (choices (make-array nslots :initial-element nil))
               (ok t))
          (dolist (leaf leaves)
            (cvrc-dp-leaf (car leaf) (cdr leaf)))
          (dolist (edge edges)
            (when ok
              (let* ((slot (first edge))
                     (tile-id (second edge))
                     (tile-cost (third edge))
                     (child-slots (cdddr edge))
                     (arity (length child-slots))
                     (c0 (if (> arity 0) (first child-slots) 0))
                     (c1 (if (> arity 1) (second child-slots) 0))
                     (c2 (if (> arity 2) (third child-slots) 0))
                     (c3 (if (> arity 3) (fourth child-slots) 0)))
                (if (> arity 4)
                    (setq ok nil)
                    (let ((e (cvrc-dp-edge slot tile-id tile-cost arity c0 c1 c2 c3)))
                      (if (= e +cvr-none+)
                          (setq ok nil)
                          (setf (aref edge-vec e) (cons tile-id child-slots))))))))
          (if (not ok)
              (values nil nil)
              (progn
                (cvrc-dp-solve max-rounds)
                (dotimes (i nslots)
                  (let ((cost (cvrc-dp-cost i))
                        (edge-of (cvrc-dp-edge-of i)))
                    (setf (aref costs i) (if (>= cost +cvr-inf+) nil cost))
                    (setf (aref choices i)
                          (cond ((= edge-of +cvr-leaf+) :leaf)
                                ((= edge-of +cvr-none+) nil)
                                (t (aref edge-vec edge-of))))))
                (values costs choices))))))

  (defun lane-leaf-p (expr kind leaves)
    "is EXPR an operand of a lane's instruction as it stands: a value of LEAVES or a constant of KIND (:u32, :bool)"
    (or (and (eq kind :u32) (or (member expr leaves) (integerp expr)))
        (and (eq kind :bool) (or (member expr leaves) (eql expr 0) (eql expr 1)))))

  (defun tuples-of (choices n)
    "every list of N of CHOICES, the last element changing first"
    (if (= n 0) (list nil) (loop for c in choices append (mapcar (lambda (r) (cons c r)) (tuples-of choices (1- n))))))

  (defun truth-table-form (params table)
    "the bool function of PARAMS whose value on the bits of N (parameter I bit I) is bit N of TABLE, as IFs"
    (if (null params)
        (logand table 1)
        ;; the last parameter picks the half of the table
        (let* ((half (ash 1 (1- (length params)))) (rest (butlast params))
               (lo (truth-table-form rest (ldb (byte half 0) table))) (hi (truth-table-form rest (ash table (- half)))))
          (if (equal lo hi) lo `(if (= ,(car (last params)) 1) ,hi ,lo)))))

  (defun flatten-symbols (x)
    "Collect every symbol in tree X in left-to-right order."
    (cond ((symbolp x) (list x))
          ((consp x) (mapcan #'flatten-symbols (copy-list x)))
          (t nil)))

  (defun view-chain (p vars)
    "-> the views of a variable P is ((wrap k) (sext k) (logand m) ...,
     outermost first) and the variable, or nil"
    (let ((views nil))
      (loop
        (cond ((member p vars) (return (values (nreverse views) p)))
              ((and (consp p) (member (car p) '(wrap sext)) (= (length p) 3) (integerp (second p)))
               (push (list (car p) (second p)) views) (setq p (third p)))
              ((and (consp p) (eq (car p) 'logand) (= (length p) 3) (integerp (third p)) (> (third p) 0)
                    (= (logand (third p) (1+ (third p))) 0))
               (push (list 'logand (third p)) views) (setq p (second p)))
              (t (return nil))))))

  (defun view-maps-p (views l h lo hi)
    "do VIEWS (outermost first), applied to every value of [L, H], give
     exactly [LO, HI] (each one the identity or, for a wrap, a shift by its
     modulus)?"
    (let ((vs (reverse views)))
      (loop
        (when (null vs) (return (and (= l lo) (= h hi))))
        (let ((op (first (car vs))) (k (second (car vs))))
          (when (and (eq op 'wrap) (equal (second vs) (list 'sext k)))
            (setq op 'sext vs (cdr vs)))
          (case op
            (sext (unless (and (>= l (- (ash 1 (1- k)))) (< h (ash 1 (1- k)))) (return nil)))
            (logand (unless (and (>= l 0) (<= h k)) (return nil)))
            (wrap (cond ((and (>= l 0) (< h (ash 1 k))))
                        ((and (< h 0) (>= l (- (ash 1 k)))) (incf l (ash 1 k)) (incf h (ash 1 k)))
                        (t (return nil)))))
          (setq vs (cdr vs))))))

  (defun subst-call-head (x old new)
    "Replace every call (OLD ...) in expression X with (NEW)."
    (cond ((or (atom x) (eq (car x) 'quote)) x)
          ((eq (car x) old) (list new))
          (t (cons (subst-call-head (car x) old new) (subst-call-head (cdr x) old new)))))

  (defun pair-32-64-results (rs pred simp-fn)
    "Find (lo-name hi-name base-expr) triples in RS ((name expr width) ...) where PRED holds on
     both names, LO has (wrap 32 E), and HI has (wrap 32 (ash E -32)) under SIMP-FN."
    (let ((out nil))
      (dolist (lo rs (nreverse out))
        (let ((e (second lo)))
          (when (and (funcall pred (first lo)) (consp e) (eq (car e) 'wrap) (eql (second e) 32))
            (let* ((base (third e))
                   (want-hi (funcall simp-fn `(wrap 32 (ash ,base -32))))
                   (hi (find-if (lambda (r)
                                  (and (not (eq r lo)) (funcall pred (first r)) (equal (second r) want-hi)))
                                rs)))
              (when hi (push (list (first lo) (first hi) (funcall simp-fn `(wrap 64 ,base))) out))))))))

  (defun seed-position (x)
    "the position X of a field read: an integer, or the sum or product of such (a lane's (+ 8 I) with I
     folded); else X"
    (if (and (consp x) (member (car x) '(+ *)))
        (let ((args (mapcar #'seed-position (cdr x))))
          (if (every #'integerp args) (apply (car x) args) x))
        x))

  (defun seed-fold-rf-call (call seeds used-box)
    "If CALL is (bit-at (:rf R) pos) or (bit-field (:rf R) pos w) matching an entry in SEEDS,
     record the entry in USED-BOX and return its seeded value; else return CALL."
    (if (and seeds (member (car call) '(bit-at bit-field))
             (consp (second call)) (eq (car (second call)) :rf) (null (cddr (second call)))
             (integerp (seed-position (third call))) (or (eq (car call) 'bit-at) (integerp (fourth call))))
        (let* ((r (second (second call)))
               (pos (seed-position (third call)))
               (w (if (eq (car call) 'bit-at) 1 (fourth call)))
               (sd (find-if (lambda (s) (and (same-name-p (first s) r) (eql (second s) pos) (eql (third s) w)))
                            seeds)))
          (if sd (progn (when used-box (pushnew sd (car used-box) :test #'equal)) (fourth sd)) call))
        call))

  (export '(cached-search-eval cached-input-eval defmacro-cached fnv1a-64))

  ;; the name of an entry does not hold the prover: a repair of the prover or of SIMP takes a new number (:v2) in the key
  ;; of each caller, or what the old one proved goes on counting
  (defun cached-search-eval (tag key-obj thunk)
    "Evaluate THUNK, caching its printable result under TAG and KEY-OBJ's FNV-1a digest
     in the build's search-cache when running under ctil with search-cache configured."
    (let* ((file #+ctil (let ((d (%setting "search-cache")))
                          (and (stringp d) (plusp (length d))
                               (format nil "~A/~A-~16,'0X.lisp" d tag (fnv1a-64 (worker-print key-obj)))))
                 #-ctil nil)
           (kept (and file (%cache-read file))))
      ;; the key holds no file's bytes, so lines kept here could be old ones: none, and an error names the form around
      (flet ((back (text) #+ctil (%form-lines-set (worker-read text) nil) #-ctil (worker-read text)))
        (if kept
            (back kept)
            (let ((val (own-search tag thunk)))
              (if file
                  (let ((text (worker-print val)))
                    (%cache-write file text)
                    (back text))
                  val))))))

  #+ctil
  (defun input-entry (what)
    "The search-cache's file of WHAT under the inputs read so far; NIL without a search-cache. The packages' export lists
     are in the name whole: what is kept is an evaluation's that has not looked its names up yet."
    (let ((d (%setting "search-cache")))
      (and (stringp d) (plusp (length d))
           (format nil "~A/~A.lisp" d (%input-digest (format nil "~A ~A" (%export-digest) what))))))

  #+ctil
  (defun input-entry-text (file kept)
    "The value's text in KEPT, what the entry FILE holds: its length, a space and the text. An empty or cut one is an
     error that names FILE."
    (let* ((sp (position #\Space kept))
           (text (if sp (subseq kept (1+ sp)) "")))
      (unless (and sp (string= (subseq kept 0 sp) (format nil "~D" (length text)))
                   (plusp (length text)) (char= (char text (1- (length text))) #\)))
        (error "~A is no whole entry of the search cache: delete it, and it is made again" file))
      text))

  (defun cached-input-eval (what thunk)
    "Evaluate THUNK, caching its printable result in the build's search-cache under
     ctil's %INPUT-DIGEST of WHAT (all files loaded so far plus ctil's build). The entry is (value lines): the file and
     line of each of its conses come back with it, so that an error in a kept expansion names the source's line.
     A THUNK that reads an input the key lacks (a file, or a setting that nothing read before) is an error. A name that
     it looks up or makes is none: what it may find is in the key (INPUT-ENTRY)."
    (let* ((file #+ctil (input-entry what) #-ctil nil)
           (kept (and file (%cache-read file))))
      (flet ((back (text)
               (let ((entry (worker-read text)))
                 #+ctil (%form-lines-set (first entry) (second entry))
                 #-ctil (first entry))))
        (if kept
            (back #+ctil (input-entry-text file kept) #-ctil kept)
            (let ((val (with-own-notes
                         (let* (#+ctil (before (car (%input-last))) (val (funcall thunk)))
                           #+ctil (when (and file (/= before (car (%input-last))))
                                    (error "~A: the body read an input that its key lacks (:keyed): ~A" what (cdr (%input-last))))
                           val))))
              (if file
                  (let ((text (worker-print (list val #+ctil (%form-lines val) #-ctil ""))))
                    (%cache-write file (format nil "~D ~A" (length text) text))
                    (back text))
                  val))))))

  (defparameter *pure-total-field-ops*
    '(+ - * logand logior logxor lognot logandc2 logbitp logcount logtest
      ash wrap ldb dpb byte ones bit-at bit-field integer-length
      if = /= eql < > <= >= min max
      b2i sext zext rotl rotr bswap and or not)
    "Pure total CL/CORE operators safe to evaluate from instruction fields alone (no state, side effects, or partial ops).")

  (defun static-field-form-p (x fields &optional memo)
    "Is X determined by instruction FIELDS, integer constants, and pure total CL/CORE operators?"
    (let ((ht (or memo (make-hash-table :test 'eq))))
      (labels ((walk (e)
                 (cond ((or (integerp e) (member e '(t nil))) t)
                       ((symbolp e) (or (and (member e fields) t)
                                        (and (not (keywordp e)) (constantp e) (boundp e)
                                             (integerp (symbol-value e)))))
                       ((not (consp e)) nil)
                       ((eq (car e) 'quote) (or (integerp (second e)) (member (second e) '(t nil))))
                       (t (multiple-value-bind (cached found) (gethash e ht)
                            (if found
                                cached
                                (setf (gethash e ht)
                                      (and (symbolp (car e))
                                           (member (car e) *pure-total-field-ops*)
                                           (every #'walk (cdr e))))))))))
        (walk x))))

  (defun place-write-cond (same val fields &optional (max-nodes 64))
    "Necessary static condition under which symbolic write VAL to place SAME may differ from SAME.
     Returns NIL (never writes), T (may always write), or a static Lisp predicate over FIELDS."
    (let ((memo (make-hash-table :test 'eq))
          (smemo (make-hash-table :test 'eq)))
      (labels ((nodes (y n)
                 (if (or (not (consp y)) (> n max-nodes)) n
                     (nodes (cdr y) (nodes (car y) (1+ n)))))
               (add (p cs)
                 (if (or (member p cs :test #'equal) (> (nodes p 0) max-nodes)) cs (cons p cs)))
               ;; Returns :never, or a list of static conjuncts that must hold whenever VAL writes.
               (rec (x)
                 (if (not (consp x))
                     nil
                     (multiple-value-bind (cached found) (gethash x memo)
                       (if found
                           cached
                           (setf (gethash x memo)
                                 (cond ((equal x same) :never)
                                       ((and (eq (car x) 'if) (<= 3 (length x) 4)
                                             (static-field-form-p (second x) fields smemo))
                                        (let* ((c (second x)) (ca (rec (third x))) (cb (rec (fourth x))))
                                          (cond ((and (eq ca :never) (eq cb :never)) :never)
                                                ((eq ca :never) (add `(not ,c) cb))
                                                ((eq cb :never) (add c ca))
                                                (t (remove-if-not (lambda (p) (member p cb :test #'equal)) ca)))))
                                       (t nil))))))))
        (let ((cs (rec val)))
          (cond ((eq cs :never) nil)
                ((null cs) t)
                ((null (cdr cs)) (car cs))
                (t `(and ,@cs)))))))

  (defun reg-write-cond (ix val fields &optional (max-nodes 64))
    "Necessary static condition under which symbolic write VAL to (:reg IX) may differ from (:reg IX)."
    (place-write-cond (list :reg ix) val fields max-nodes))

  (defun reg-write-match (reg-var ix val fields)
    "Predicate form testing whether REG-VAR equals IX and a write VAL to (:reg IX) may modify it; NIL if never."
    (let ((c (reg-write-cond ix val fields)))
      (cond ((null c) nil)
            ((eq c t) `(= ,reg-var ,ix))
            (t `(and (= ,reg-var ,ix) ,c)))))

  (defun tree-cons-count (x limit)
    "Number of cons cells in X, counted up to LIMIT + 1."
    (let ((n 0))
      (labels ((walk (y)
                 (when (and (consp y) (<= n limit))
                   (incf n) (walk (car y)) (walk (cdr y)))))
        (walk x))
      n))

  (defun guard-pred-compile (expr fields)
    "Compile symbolic guard EXPR over FIELDS -> (values u8-form pred-specs).
     Guard code: 0 unknown, 1 always true, 2 always false, >=4 predicate bit (slot*8+bit) + polarity bit 0."
    (let ((specs nil))
      (labels ((slot-of (spec)
                 (or (position spec specs :test #'equal)
                     (prog1 (length specs) (setq specs (append specs (list spec))))))
               (pred-form (spec idx)
                 (let ((base (* (slot-of spec) 8)))
                   `(let ((bi ,idx))
                      (if (< bi 8) (logand (+ 4 (ash (+ ,base bi) 1)) #xFF) 0))))
               (rec (x)
                 (cond
                   ((integerp x) (if (= (logand x 1) 0) 2 1))
                   ((static-field-form-p x fields) `(if (= (logand ,x 1) 0) 2 1))
                   ((atom x) 0)
                   ((and (eq (car x) :flag) (<= 3 (length x) 4)
                         (or (null (cdddr x)) (static-field-form-p (fourth x) fields)))
                    (pred-form (cons (second x) (third x)) (if (cdddr x) (fourth x) 0)))
                   ((and (eq (car x) 'bit-field) (= (length x) 4) (eql (fourth x) 1)
                         (consp (second x)) (eq (car (second x)) :rf) (= (length (second x)) 2)
                         (static-field-form-p (third x) fields))
                    (pred-form (cons (second (second x)) nil) (third x)))
                   ((and (eq (car x) 'wrap) (= (length x) 3) (integerp (second x)) (>= (second x) 1))
                    (rec (third x)))
                   ((and (eq (car x) 'logand) (= (length x) 3) (or (eql (second x) 1) (eql (third x) 1)))
                    (rec (if (eql (second x) 1) (third x) (second x))))
                   ((and (eq (car x) 'logxor) (= (length x) 3))
                    (cond ((static-field-form-p (second x) fields)
                           (let ((g (rec (third x)))) (if (eql g 0) 0 `(htag-guard-xor ,g ,(second x)))))
                          ((static-field-form-p (third x) fields)
                           (let ((g (rec (second x)))) (if (eql g 0) 0 `(htag-guard-xor ,g ,(third x)))))
                          (t 0)))
                   ((and (eq (car x) 'if) (<= 3 (length x) 4) (static-field-form-p (second x) fields))
                    (let ((ga (rec (third x))) (gb (rec (fourth x))))
                      (if (equal ga gb) ga `(if ,(second x) ,ga ,gb))))
                   (t 0))))
        (let ((form (rec expr)))
          (values form specs)))))

  (defun guard-clobber-form (writes pred-specs pbit-var fields)
    "Conservative static predicate over PBIT-VAR and FIELDS true when WRITES may modify predicate bit PBIT-VAR."
    (cond ((null pred-specs) nil)
          ((eq writes :any) t)
          (t
           (let ((terms nil))
             (dolist (wr writes)
               (let* ((raw-p (car wr))
                      (place (if (and (consp raw-p) (eq (car raw-p) :place)) (second raw-p) raw-p))
                      (val (cdr wr)))
                 (cond
                   ((and (consp place) (eq (car place) :flag))
                    (let ((slot (or (position (cons (second place) (third place)) pred-specs :test #'equal)
                                    (position (cons (second place) nil) pred-specs :test #'equal))))
                      (cond (slot
                             (let ((c (place-write-cond place val fields)))
                               (when c
                                 (let* ((idx (fourth place))
                                        (m (cond ((null (cdddr place)) `(= ,pbit-var ,(* slot 8)))
                                                 ((static-field-form-p idx fields)
                                                  `(= ,pbit-var ,(if (= slot 0) idx `(+ ,(* slot 8) ,idx))))
                                                 (t `(= (ash ,pbit-var -3) ,slot)))))
                                   (push (if (eq c t) m `(and ,m ,c)) terms)))))
                            ((find (second place) pred-specs :key #'car :test #'equal)
                             (push t terms)))))
                   ((and (consp place) (eq (car place) :rf) (= (length place) 2))
                    (loop for spec in pred-specs for slot from 0
                          when (equal (car spec) (second place))
                          do (let ((c (place-write-cond place val fields)))
                               (when c
                                 (let ((m `(= (ash ,pbit-var -3) ,slot)))
                                   (push (if (eq c t) m `(and ,m ,c)) terms))))))
                   (t
                    (when (and (consp place) (cdr place)
                               (find (second place) pred-specs :key #'car :test #'equal))
                      (push t terms))))))
             (cond ((null terms) nil)
                   ((member t terms) t)
                   ((null (cdr terms)) (car terms))
                   (t `(or ,@(nreverse terms))))))))

  (export '(static-field-form-p place-write-cond reg-write-cond reg-write-match
            tree-cons-count guard-pred-compile guard-clobber-form) :core)

  (defmacro defmacro-cached (name tag lambda-list &body body)
    "Like DEFMACRO, caching the returned expansion form in search-cache under
     ctil's %INPUT-DIGEST of TAG, the current package name, and the call's arguments. A body that begins with
     (:keyed (VAR FORM)) has VAR's value in the key too: FORM runs at each call, kept or not. A plan search belongs
     there: it reads settings that the digest leaves out (plan-set), and it writes files.
     The body must follow from its arguments, :keyed's value and what the files loaded before say. One that opens or
     probes a file, or reads a new setting, is an error. Nothing sees the rest: a variable set anew since the file's
     load began or bound around the call, plan-set, %WORKER-COUNT. What the body leaves behind but its form (a push, a
     table) is lost on a hit."
    (let* ((doc (and (stringp (car body)) (cdr body) (car body)))
           (forms (if doc (cdr body) body))
           (keyed (and (consp (car forms)) (eq (caar forms) :keyed) (cadr (car forms))))
           (args (gensym "ARGS")))
      `(defmacro ,name (&rest ,args)
         ,@(when doc (list doc))
         (destructuring-bind ,lambda-list ,args
           (let (,@(when keyed (list keyed)))
             (cached-input-eval
              (worker-print (list ,tag (package-name *package*) ,args ,@(when keyed (list (first keyed)))))
              (lambda () ,@(if keyed (cdr forms) forms))))))))
)

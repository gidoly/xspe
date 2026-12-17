;;;; placesat.lisp - regclass.lisp's register placement as an exact 0-1 problem on satcore.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; SOLVE-REGISTER-PLACEMENT with :BACKEND :SAT. The problem is regclass.lisp's: values (profiles) with
;;;; weighted uses, homes in files of a capacity and :spill, prices for a use in a file and a move between
;;;; files (HOST-ROLE-COST), pair operations (HOST-PAIR-COST). Here it is 0-1:
;;;;
;;;;   - one variable for each (value, home): a home is a file the value fits (PROFILE-COMPATIBLE-FILES)
;;;;     from which each of its uses reaches a file that runs it, or :spill; exactly one is true;
;;;;   - capacity at each point where values overlap: a sum of weighted variables at most a bound. The
;;;;     points come from the values' live ranges (each value's start: the values live there, at most
;;;;     the file's capacity in each file), or the caller gives them (POINTS);
;;;;   - ordering constraints (ORDER): a value goes to :spill only when the value before it does;
;;;;   - the cost: the sum of each variable's price (PROFILE-UNARY-COST), and of each pair operation's for
;;;;     each two homes of its operands (the AND of their variables).
;;;;
;;;; The sums are adders in satcore's and-inverter graph, and a bound is a comparator with a constant.
;;;; Each home's price counts above the value's cheapest, over the prices' greatest common divisor. The
;;;; solver answers a model; then the questions bisect the cost between the least proved impossible and the
;;;; best model's, until they meet: the last model is a least cost. Each question starts satcore's solver
;;;; again on the same graph.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(solve-placement-sat)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  ;; ---- sums of weighted literals, least significant bit first --------------------------------

  (defun psat-not (l) (logxor l 1))

  (defun psat-add (a b)
    "the sum of the unsigned bit lists A and B, one bit longer than the longer"
    (let ((out nil) (c 0))
      (loop while (or a b)
            do (let* ((x (if a (pop a) 0)) (y (if b (pop b) 0)) (xy (aig-xor x y)))
                 (push (aig-xor xy c) out)
                 (setq c (aig-or (aig-and x y) (aig-and c xy)))))
      (nreverse (cons c out))))

  (defun psat-term (lit w)
    "the bits of W (a natural number) when LIT, else 0"
    (loop for i below (integer-length w) collect (if (logbitp i w) lit 0)))

  (defun psat-sum (terms)
    "the bits of the sum of TERMS ((literal . weight) ...), each weight a natural number; summed in pairs"
    (let ((vs (remove nil (mapcar (lambda (e) (psat-term (car e) (cdr e))) terms))))
      (if (null vs)
          nil
          (loop while (cdr vs)
                do (let ((next nil))
                     (loop while vs
                           do (push (if (cdr vs) (psat-add (first vs) (second vs)) (first vs)) next)
                              (setq vs (cddr vs)))
                     (setq vs (nreverse next)))
                finally (return (first vs))))))

  (defun psat-le (bits k)
    "the literal: the unsigned value of BITS is at most the integer K"
    (cond ((< k 0) 0)
          ((> (integer-length k) (length bits)) 1)
          (t
           ;; from the top bit: GT, BITS above K so far; SAME, equal so far
           (let ((gt 0) (same 1))
             (loop for i from (1- (length bits)) downto 0
                   for b = (nth i bits)
                   do (if (logbitp i k)
                          (setq same (aig-and same b))
                          (setq gt (aig-or gt (aig-and same b)) same (aig-and same (psat-not b)))))
             (psat-not gt)))))

  (defun psat-counter (terms k)
    "the literal: the sum of TERMS ((literal . weight) ...), weights natural numbers, is at most K, as a
     sequential counter: S_j, the terms so far sum to at least j, for j up to K + 1 (unary, which the solver
     propagates better than an adder's bits)"
    (let ((s (make-array (+ k 2) :initial-element 0)))
      (setf (svref s 0) 1)
      (dolist (e terms)
        (let ((x (car e)) (w (cdr e)))
          (loop for j from (1+ k) downto 1
                do (setf (svref s j) (aig-or (svref s j) (aig-and x (svref s (max 0 (- j w)))))))))
      (psat-not (svref s (1+ k)))))

  (defun psat-at-most (terms k)
    "the literal: the sum of TERMS ((literal . weight) ...), weights integers of any sign, is at most K: a
     sequential counter when K is small, else an adder and a comparator"
    (let ((pos nil) (k k))
      ;; w l = w - w (not l) for a negative w
      (dolist (e terms)
        (cond ((> (cdr e) 0) (push e pos))
              ((< (cdr e) 0) (push (cons (psat-not (car e)) (- (cdr e))) pos) (incf k (- (cdr e))))))
      (cond ((< k 0) 0)
            ((<= (reduce #'+ (mapcar #'cdr pos)) k) 1)
            ((<= k 64) (psat-counter (nreverse pos) k))
            (t (psat-le (psat-sum (nreverse pos)) k)))))

  ;; ---- the problem --------------------------------------------------------------------------

  (defun psat-homes (model prof reserve-temps)
    "PROF's homes: the files it fits with room in them from which each of its uses reaches a file that
     runs it (HOST-ROLE-COST names one), and :spill"
    (remove-if-not (lambda (fn)
                     (or (eq fn :spill)
                         (and (> (effective-file-capacity model fn reserve-temps) 0)
                              (every (lambda (u)
                                       (multiple-value-bind (c moved exec) (host-role-cost model fn (car u))
                                         (declare (ignore c moved))
                                         exec))
                                     (getf prof :uses)))))
                   (profile-compatible-files model prof)))

  (defun psat-interval-points (model profiles reserve-temps)
    "the capacity points of PROFILES' live ranges: at each value's start (one point when none has a range),
     the values live there, in each file at most its capacity: ((:cap c :terms ((name file . 1) ...)) ...)"
    (let* ((starts (remove-duplicates (remove nil (mapcar (lambda (p) (and (getf p :live-end) (getf p :live-start)))
                                                          profiles))))
           (times (or (sort starts #'<) (list nil)))
           (out nil))
      (dolist (tm times (nreverse out))
        (let ((live (remove-if-not (lambda (p)
                                     (or (null tm) (null (getf p :live-start)) (null (getf p :live-end))
                                         (<= (getf p :live-start) tm (getf p :live-end))))
                                   profiles)))
          (dolist (fn (getf model :file-names))
            (when (cdr live)
              (push (list :cap (effective-file-capacity model fn reserve-temps)
                          :terms (mapcar (lambda (p) (list* (getf p :name) fn 1)) live))
                    out)))))))

  (defun psat-break-symmetry (pvec homes vars points order pair-ops need)
    "values that only their names tell apart (the same profile, homes and terms of POINTS; none named in
     ORDER or PAIR-OPS) can swap homes: the solver would prove each bound once for each order of them. Of
     two such values, the later one takes a home no earlier in its list (NEED each constraint)"
    (let ((n (length pvec)) (groups nil))
      (dotimes (i n)
        (let* ((p (svref pvec i))
               (name (getf p :name)))
          (unless (or (member name order)
                      (find-if (lambda (po) (or (eq (second po) name) (eq (third po) name))) pair-ops))
            (let* ((terms (let ((k 0) (out nil))
                            (dolist (pt points (nreverse out))
                              (dolist (e (getf pt :terms))
                                (when (eq (first e) name) (push (list k (second e) (cddr e)) out)))
                              (incf k))))
                   (sig (list (getf p :width) (getf p :uses) (getf p :pinned-file) (getf p :live-start)
                              (getf p :live-end) (getf p :home-role) (svref homes i) terms))
                   (g (assoc sig groups :test #'equal)))
              (if g (push i (cdr g)) (push (list sig i) groups))))))
      (dolist (g groups)
        (let ((members (reverse (cdr g))))
          (loop for x on members while (cdr x)
                do (let ((a (first x)) (b (second x)))
                     (loop for ha in (svref vars a) for pa from 0
                           do (loop for hb in (svref vars b) for pb from 0
                                    when (< pb pa)
                                      do (funcall need (psat-not (aig-and (cdr ha) (cdr hb))))))))))))

  (defun solve-placement-sat (model profiles &key pair-ops reserve-temps points order (budget 0))
    "SOLVE-REGISTER-PLACEMENT's problem, exact, on satcore.lisp: -> its result (:METHOD :SAT,
     :NODES-EXPLORED the questions asked), or nil when no placement meets the constraints. POINTS, when
     given, in place of the live ranges' capacity points: ((:cap c :terms ((name file . weight) ...)) ...),
     the sum of the weights of the values NAME placed in FILE at most C. ORDER, names: each one is in
     :spill only when the one before it is. BUDGET, conflicts for each question (0: no limit)"
    (setq pair-ops (active-pair-ops model pair-ops))
    (let* ((n (length profiles))
           (pvec (coerce profiles 'vector))
           (homes (make-array n))
           (vars (make-array n))           ; ((file . literal) ...)
           (index (make-hash-table :test 'eq))
           (swc (and (not points) (getf model :share-write-costs)))
           (occ-table (and swc (make-hash-table :test 'equal)))
           (wvec (and swc (make-array n :initial-element 0)))
           (conj 1)
           (cost nil)
           (questions 0))
      (aig-reset)
      (labels ((var (i fn) (or (cdr (assoc fn (svref vars i))) 0))
               (need (l) (setq conj (aig-and conj l)))
               (named (name) (or (gethash name index) (error "solve-placement-sat: no value ~S" name))))
        (dotimes (i n)
          (let ((p (svref pvec i)))
            (setf (gethash (getf p :name) index) i)
            (setf (svref homes i) (psat-homes model p reserve-temps))
            (setf (svref vars i) (mapcar (lambda (fn) (cons fn (aig-input))) (svref homes i)))
            ;; exactly one home
            (let ((ls (mapcar #'cdr (svref vars i))))
              (need (reduce #'aig-or ls :initial-value 0))
              (loop for x on ls do (dolist (b (cdr x)) (need (psat-not (aig-and (car x) b))))))
            ;; each home's price above the value's cheapest: one home is taken, so the sum differs by a
            ;; constant, and the adder is narrower
            (let* ((cs (mapcar (lambda (fn) (multiple-value-bind (c mv) (profile-unary-cost model p fn)
                                             (declare (ignore mv))
                                             c))
                               (svref homes i)))
                   (least (if cs (reduce #'min cs) 0)))
              (loop for fn in (svref homes i) for c in cs
                    do (push (cons (var i fn) (- c least)) cost)))
            (when swc
              (let ((wi (profile-share-write-weight model p)))
                (when (> wi 0)
                  (setf (svref wvec i) wi)
                  (dolist (f0 (svref homes i))
                    (let ((ftiers (share-file-tiers swc f0)))
                      (when ftiers
                        (dolist (tr ftiers)
                          (let ((lit (aig-input)))
                            (setf (gethash (list i f0 (first tr)) occ-table) lit)
                            (need (aig-or (psat-not lit) (var i f0)))))
                        (let ((prev-c 0))
                          (loop for tail on ftiers
                                for tr = (car tail)
                                for delta = (- (third tr) prev-c)
                                when (> delta 0)
                                  do (let ((need-lit (reduce #'aig-or
                                                             (mapcar (lambda (x)
                                                                       (gethash (list i f0 (first x)) occ-table))
                                                                     tail)
                                                             :initial-value 0)))
                                       (push (cons need-lit (* wi delta)) cost)
                                       (setq prev-c (third tr)))))))))))))
        (dolist (pt (or points (psat-interval-points model profiles reserve-temps)))
          (need (psat-at-most (mapcar (lambda (e) (cons (var (named (first e)) (second e)) (cddr e)))
                                      (getf pt :terms))
                              (getf pt :cap))))
        (when swc
          (let* ((units (getf swc :units))
                 (tiers (getf swc :tiers))
                 (starts (remove-duplicates (remove nil (mapcar (lambda (p) (and (getf p :live-end) (getf p :live-start)))
                                                                profiles))))
                 (times (or (sort starts #'<) (list nil))))
            (dolist (tm times)
              (let ((live nil))
                (dotimes (i n)
                  (let ((p (svref pvec i)))
                    (when (or (null tm) (null (getf p :live-start)) (null (getf p :live-end))
                              (<= (getf p :live-start) tm (getf p :live-end)))
                      (push i live))))
                (dolist (tier tiers)
                  (let ((tf (first tier)) (slots (second tier)) (fcosts (third tier)))
                    (when (member tf (getf model :file-names) :test #'eq)
                      (let ((n-l0-max 0) (n-up-max 0))
                        (dolist (i live)
                          (when (member tf (svref homes i) :test #'eq) (incf n-up-max))
                          (when (and (> (svref wvec i) 0)
                                     (some (lambda (f0) (assoc f0 fcosts)) (svref homes i)))
                            (incf n-l0-max)))
                        (when (> (+ (* slots n-l0-max) n-up-max) (* slots units))
                          (let ((terms nil))
                            (dolist (i live)
                              (when (member tf (svref homes i) :test #'eq)
                                (push (cons (var i tf) 1) terms))
                              (when (> (svref wvec i) 0)
                                (dolist (f0 (svref homes i))
                                  (when (assoc f0 fcosts)
                                    (push (cons (var i f0) slots) terms)
                                    (let ((oc (gethash (list i f0 tf) occ-table)))
                                      (when oc (push (cons oc (- slots)) terms)))))))
                            (need (psat-at-most terms (* slots units))))))))))))
        (psat-break-symmetry pvec homes vars points order pair-ops (lambda (l) (need l)))
        (loop for x on order while (cdr x)
              do (need (psat-not (aig-and (var (named (second x)) :spill) (psat-not (var (named (first x)) :spill))))))
        (dolist (po pair-ops)
          (destructuring-bind (role r1 r2 &optional (w 1)) po
            (let ((i1 (gethash r1 index)) (i2 (gethash r2 index)))
              (when (and i1 i2 (/= i1 i2))
                (dolist (fa (svref homes i1))
                  (dolist (fb (svref homes i2))
                    (push (cons (aig-and (var i1 fa) (var i2 fb)) (* w (host-pair-cost model role fa fb))) cost)))
                (when swc
                  (dolist (pair (list (cons i1 i2) (cons i2 i1)))
                    (let ((l0 (car pair)) (up (cdr pair)))
                      (when (> (svref wvec l0) 0)
                        (dolist (f0 (svref homes l0))
                          (dolist (tr (share-file-tiers swc f0))
                            (let ((tf (first tr)))
                              (when (member tf (svref homes up) :test #'eq)
                                (let ((oc (gethash (list l0 f0 tf) occ-table)))
                                  (when oc
                                    (need (psat-not (aig-and (aig-and (var l0 f0) (var up tf))
                                                             (psat-not oc)))))))))))))))))))
        ;; the prices over their greatest common divisor: the same order of costs, fewer bits
        (let* ((g (reduce #'gcd (mapcar #'cdr cost) :initial-value 0))
               (cost (if (> g 1) (mapcar (lambda (e) (cons (car e) (floor (cdr e) g))) cost) cost))
               (bits (psat-sum (remove-if (lambda (e) (<= (cdr e) 0)) cost)))
               (best nil) (lo 0) (hi nil))
          ;; no value: the constraints are constants
          (when (= n 0)
            (return-from solve-placement-sat
              (and (= conj 1) (build-placement-result model profiles (make-array 0) pair-ops reserve-temps :sat 0))))
          ;; a model, then a bisection of the cost between LO (no model below it) and HI (the best model's)
          (loop
            (incf questions)
            (let* ((mid (and hi (floor (+ lo hi -1) 2)))
                   (r (aig-solve (if mid (aig-and conj (psat-le bits mid)) conj) budget)))
              (cond ((= r +sat-sat+)
                     (setq best (make-array n))
                     (dotimes (i n)
                       (setf (svref best i) (car (find-if (lambda (e) (= (aig-value (cdr e)) 1)) (svref vars i)))))
                     (setq hi (reduce #'+ (mapcar (lambda (e) (if (= (aig-value (car e)) 1) (cdr e) 0)) cost))))
                    ((= r +sat-unsat+)
                     (if mid (setq lo (1+ mid)) (return)))
                    (t (error "solve-placement-sat: satcore answered ~D (cause ~D)" r (aig-failed))))
              (when (and hi (>= lo hi)) (return))))
          (and best (build-placement-result model profiles best pair-ops reserve-temps :sat questions)))))))

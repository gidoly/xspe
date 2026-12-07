;;;; sm89.lisp - SM89 (Ada Lovelace) host layer, body normalization, and generic scalar matcher.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Builds SM89 host tiles directly from DEFSM89 instruction semantics in
;;;; src/isa/sm89/ via symexec, priced by ISA.SM89:SM89-INSN-COST-UNITS on
;;;; the DocumentSASS SM89-SASS cost model. Defines the :sm89 scalar host
;;;; table, SM89-INSN-HOST for DEFINSN covering, and host-agnostic scalar
;;;; cover/CEGIS matching helpers shared by CUDA<->SM89 pairs.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(*sm89-neutral-fields* *sm89-scalar-tile-specs*
            sm89-operand-value sm89-tile-cost sm89-scalar-tile-cost
            sm89-scalar-leaf-p sm89-derive-body sm89-scalar-tiles
            sm89-insn-tiles sm89-insn-host
            sm89-strip-undef sm89-core-alternatives
            sm89-prove-scalar-plan sm89-match-scalar)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *sm89-neutral-fields*
    '((isa.sm89::p . 7) (isa.sm89::q . 7) (isa.sm89::pred-d . 7) (isa.sm89::pred-dn . 7)
      (isa.sm89::pred-s . 7) (isa.sm89::pred-s-not . 0) (isa.sm89::pred-s-all . 15)
      (isa.sm89::pred-x . 7) (isa.sm89::pred-x-not . 1) (isa.sm89::lanes . 15)
      (isa.sm89::mode . 0) (isa.sm89::cbuf-cx . 0) (isa.sm89::carry-0 . 7)
      (isa.sm89::carry-0-not . 0) (isa.sm89::carry-1 . 7) (isa.sm89::carry-1-not . 0)
      (isa.sm89::x . 0) (isa.sm89::a-neg . 0) (isa.sm89::b-neg . 0) (isa.sm89::c-neg . 0)
      (isa.sm89::neg . 0) (isa.sm89::pand . 0) (isa.sm89::bop . 0) (isa.sm89::ex . 0)
      (isa.sm89::pred-lo . 7) (isa.sm89::pred-lo-not . 0) (isa.sm89::pred-c . 7)
      (isa.sm89::pred-c-not . 0) (isa.sm89::pred-a-not . 0) (isa.sm89::pred-b-not . 0)
      (isa.sm89::c-uniform . 0) (isa.sm89::sr . 255) (isa.sm89::wide . 0))
    "Neutral SM89 field defaults that disable side predicate writes, carry-ins, negations, and raises.")

  (defun sm89-operand-value (kind expr)
    "Value view of an SM89 operand of KIND: 32-bit GPRs, 1-bit predicates, or field bits."
    (case kind
      ((:u32 :i32 :i64) `(wrap 32 ,expr))
      (:bool `(wrap 1 ,expr))
      (t (if (and (consp kind) (eq (car kind) :field))
             `(wrap ,(second kind) ,expr)
             expr))))

  (defun sm89-tile-cost (op &optional kind)
    "Instruction cost in DocumentSASS SM89-SASS cost units for OP (symbol or (symbol . fields))."
    (declare (ignore kind))
    (or (isa.sm89:sm89-insn-cost-units (if (consp op) (car op) op) 'isa.sm89::sm89-sass)
        1000000))

  (defun sm89-scalar-tile-cost (op kind)
    (sm89-tile-cost op kind))

  (defun sm89-scalar-leaf-p (expr kind leaves)
    "True when EXPR is a valid SM89 scalar leaf of KIND (:u32 GPR/32-bit imm or :bool predicate)."
    (or (and (eq kind :u32)
             (or (member expr leaves)
                 (and (integerp expr) (<= (- #x80000000) expr) (< expr #x100000000))))
        (and (eq kind :bool)
             (or (member expr leaves) (eql expr 0) (eql expr 1)))))

  (defun sm89-find-insn (name)
    (let ((isa (core:find-isa 'isa.sm89::sm89)))
      (or (find name (core::isa-insns isa) :key #'core::insn-name)
          (error "sm89-find-insn: unknown SM89 instruction ~S" name))))

  (defun sm89-fold-const (e pred-p)
    "Fold constant bitwise/wrap expressions and identity zeros in derived core expressions."
    (if (atom e)
        e
        (let* ((op (car e))
               (args (mapcar (lambda (x) (sm89-fold-const x pred-p)) (cdr e))))
          (cond
            ((and (eq op 'lognot) (= (length args) 1) (integerp (first args)))
             (lognot (first args)))
            ((and (eq op 'wrap) (= (length args) 2) (integerp (first args)) (integerp (second args)))
             (ldb (byte (first args) 0) (second args)))
            ((and (eq op 'wrap) (= (length args) 2) (eql (first args) 64) (equal (second args) '(sext 32 0)))
             0)
            ((and (eq op 'wrap) (= (length args) 2) (eql (first args) 32)
                  (symbolp (second args)) (member (second args) '(a b c)))
             (second args))
            ((and (eq op 'bit-field) (= (length args) 3) (integerp (second args)) (integerp (third args))
                  (consp (first args)) (eq (car (first args)) 'wrap) (integerp (second (first args)))
                  (<= (+ (second args) (third args)) (second (first args))))
             (list 'bit-field (third (first args)) (second args) (third args)))
            ((and (eq op 'logxor) (= (length args) 2) (eql (second args) 0)) (first args))
            ((and (eq op 'logand) (member 0 args :test #'eql)) 0)
            ((and pred-p (eq op 'logand))
             (let ((kept (remove 1 args :test #'eql)))
               (cond ((null kept) 1) ((null (cdr kept)) (car kept)) (t (cons 'logand kept)))))
            ((eq op 'logior)
             (let ((kept (remove 0 args :test #'eql)))
               (cond ((null kept) 0) ((null (cdr kept)) (car kept)) (t (cons 'logior kept)))))
            (t (cons op args))))))

  (defun sm89-simplify-pred-expr (expr &optional pred-p)
    "Normalize derived core body: constant-fold, canonicalize, and reduce 1-bit predicate SOPs."
    (let ((b (sm89-fold-const (simp (canon (sm89-fold-const expr pred-p))) pred-p)))
      (if (and pred-p (consp b))
          (let ((vars (remove-duplicates
                       (remove-if-not (lambda (s) (member s '(pa pb)))
                                      (labels ((atoms (x) (if (consp x) (mapcan #'atoms x) (list x))))
                                        (atoms b))))))
            (cond
              ((equal vars '(pa pb))
               (let ((tt (loop for va in '(0 1) append
                               (loop for vb in '(0 1)
                                     collect (ldb (byte 1 0) (eval (sublis (list (cons 'pa va) (cons 'pb vb)) b)))))))
                 (cond ((equal tt '(0 0 0 1)) '(logand pa pb))
                       ((equal tt '(0 1 1 1)) '(logior pa pb))
                       ((equal tt '(0 1 1 0)) '(logxor pa pb))
                       (t b))))
              ((equal vars '(pa))
               (let ((tt (loop for va in '(0 1) collect (ldb (byte 1 0) (eval (sublis (list (cons 'pa va)) b))))))
                 (if (equal tt '(1 0)) '(logxor pa 1) b)))
              (t b)))
          b)))

  (defun sm89-derive-body (insn-name assume params-map &key pred)
    "Derive clean core-vocabulary tile body directly from INSN-NAME's DEFSM89 semantics."
    (let* ((insn (sm89-find-insn insn-name))
           (fields (mapcar #'car (core::insn-fields insn)))
           (extra (append assume
                          (and pred '((isa.sm89::pred-d . 1)))
                          (and (not pred) (member 'isa.sm89::rd fields) '((isa.sm89::rd . 0)))
                          (when (eq insn-name 'isa.sm89::sel-rr) '((isa.sm89::pred-s . 1)))
                          (when (eq insn-name 'isa.sm89::plop3)
                            '((isa.sm89::pred-a . 1) (isa.sm89::pred-b . 2)))))
           (defaults (remove-if-not (lambda (p) (member (car p) fields)) *sm89-neutral-fields*))
           (asm (let ((out nil))
                  (dolist (p (append extra defaults) (nreverse out))
                    (unless (assoc (car p) out) (push p out)))))
           (ws (guest-writes insn asm))
           (target (find-if (lambda (w)
                              (equal (car w) (if pred
                                                 '(:place (:flag isa.sm89::pr isa.sm89::p isa.sm89::pred-d))
                                                 '(:reg isa.sm89::rd))))
                            ws)))
      (unless target
        (error "sm89-derive-body: no target write for ~S under ~S" insn-name asm))
      (sm89-simplify-pred-expr
       (sublis params-map (subst 0 '(:reg 255) (sublis asm (cdr target) :test #'equal) :test #'equal) :test #'equal)
       pred)))

  (defun sm89-make-spec (op insn assume rkind params okinds map &key pred)
    (list :op op :insn insn :assume assume :rkind rkind
          :params params :okinds okinds :map map :pred pred))

  (defparameter *sm89-scalar-tile-specs*
    (let* ((mab '(((:reg isa.sm89::ra) . a) ((:reg isa.sm89::rb) . b)))
           (mabc '(((:reg isa.sm89::ra) . a) ((:reg isa.sm89::rb) . b) ((:reg isa.sm89::rc) . c)))
           (ma '(((:reg isa.sm89::ra) . a)))
           (mb '(((:reg isa.sm89::rb) . b)))
           (mcb '(((:reg isa.sm89::rc) . a) ((:reg isa.sm89::rb) . b)))
           (mpab '(((:flag isa.sm89::pr isa.sm89::p 1) . pa)
                   ((:flag isa.sm89::pr isa.sm89::p 2) . pb))))
      (append
       (list
        (sm89-make-spec 'isa.sm89::cs2r 'isa.sm89::cs2r nil :u32 nil nil nil)
        (sm89-make-spec 'isa.sm89::mov-rr 'isa.sm89::mov-rr nil :u32 '(b) '(:u32) mb)
        (sm89-make-spec '(isa.sm89::iadd3-rr (:rc . 255)) 'isa.sm89::iadd3-rr
                        '((isa.sm89::rc . 255)) :u32 '(a b) '(:u32 :u32) mab)
        (sm89-make-spec '(isa.sm89::iadd3-rr (:rc . 255) (:b-neg . 1)) 'isa.sm89::iadd3-rr
                        '((isa.sm89::rc . 255) (isa.sm89::b-neg . 1)) :u32 '(a b) '(:u32 :u32) mab)
        (sm89-make-spec '(isa.sm89::iadd3-rr (:ra . 255) (:rc . 255) (:b-neg . 1)) 'isa.sm89::iadd3-rr
                        '((isa.sm89::ra . 255) (isa.sm89::rc . 255) (isa.sm89::b-neg . 1)) :u32 '(b) '(:u32) mb)
        (sm89-make-spec 'isa.sm89::iadd3-rr 'isa.sm89::iadd3-rr nil :u32 '(a b c) '(:u32 :u32 :u32) mabc)
        (sm89-make-spec '(isa.sm89::imad-rr (:rc . 255)) 'isa.sm89::imad-rr
                        '((isa.sm89::rc . 255)) :u32 '(a b) '(:u32 :u32) mab)
        (sm89-make-spec 'isa.sm89::imad-rr 'isa.sm89::imad-rr nil :u32 '(a b c) '(:u32 :u32 :u32) mabc)
        (sm89-make-spec '(isa.sm89::imad-hi-rr (:rc . 255) (:signed . 0)) 'isa.sm89::imad-hi-rr
                        '((isa.sm89::rc . 255) (isa.sm89::signed . 0)) :u32 '(a b) '(:u32 :u32) mab)
        (sm89-make-spec '(isa.sm89::imad-hi-rr (:rc . 255) (:signed . 1)) 'isa.sm89::imad-hi-rr
                        '((isa.sm89::rc . 255) (isa.sm89::signed . 1)) :u32 '(a b) '(:u32 :u32) mab)
        (sm89-make-spec 'isa.sm89::iabs-rr 'isa.sm89::iabs-rr nil :u32 '(b) '(:u32) mb))
       (loop for s in '(0 1) append
             (loop for pnot in '(0 1)
                   collect (sm89-make-spec `(isa.sm89::imnmx-rr (:signed . ,s) (:pred-s-not . ,pnot))
                                           'isa.sm89::imnmx-rr
                                           `((isa.sm89::signed . ,s) (isa.sm89::pred-s-not . ,pnot))
                                           :u32 '(a b) '(:u32 :u32) mab)))
       (loop for (lut . unary) in '((#xC0) (#xFC) (#x3C) (#x0F . t))
             collect (sm89-make-spec
                      (if unary
                          `(isa.sm89::lop3-rr (:lut . ,lut) (:rb . 255) (:rc . 255))
                          `(isa.sm89::lop3-rr (:lut . ,lut) (:rc . 255)))
                      'isa.sm89::lop3-rr
                      (if unary
                          `((isa.sm89::lut . ,lut) (isa.sm89::rb . 255) (isa.sm89::rc . 255))
                          `((isa.sm89::lut . ,lut) (isa.sm89::rc . 255)))
                      :u32 (if unary '(a) '(a b)) (if unary '(:u32) '(:u32 :u32)) (if unary ma mab)))
       (list
        (sm89-make-spec '(isa.sm89::shf-rr (:dtype . 2) (:right . 0) (:hi . 0) (:w . 0) (:rc . 255))
                        'isa.sm89::shf-rr
                        '((isa.sm89::dtype . 2) (isa.sm89::right . 0) (isa.sm89::hi . 0)
                          (isa.sm89::w . 0) (isa.sm89::rc . 255))
                        :u32 '(a b) '(:u32 :u32) mab)
        (sm89-make-spec '(isa.sm89::shf-rr (:dtype . 3) (:right . 1) (:hi . 1) (:w . 0) (:ra . 255))
                        'isa.sm89::shf-rr
                        '((isa.sm89::dtype . 3) (isa.sm89::right . 1) (isa.sm89::hi . 1)
                          (isa.sm89::w . 0) (isa.sm89::ra . 255))
                        :u32 '(a b) '(:u32 :u32) mcb)
        (sm89-make-spec '(isa.sm89::shf-rr (:dtype . 0) (:right . 1) (:hi . 1) (:w . 0) (:ra . 255))
                        'isa.sm89::shf-rr
                        '((isa.sm89::dtype . 0) (isa.sm89::right . 1) (isa.sm89::hi . 1)
                          (isa.sm89::w . 0) (isa.sm89::ra . 255))
                        :u32 '(a b) '(:u32 :u32) mcb)
        (sm89-make-spec 'isa.sm89::brev-rr 'isa.sm89::brev-rr nil :u32 '(b) '(:u32) mb)
        (sm89-make-spec '(isa.sm89::popc-rr (:inv . 0)) 'isa.sm89::popc-rr
                        '((isa.sm89::inv . 0)) :u32 '(b) '(:u32) mb)
        (sm89-make-spec '(isa.sm89::flo-rr (:sh . 0) (:signed . 0) (:inv . 0)) 'isa.sm89::flo-rr
                        '((isa.sm89::sh . 0) (isa.sm89::signed . 0) (isa.sm89::inv . 0)) :u32 '(b) '(:u32) mb)
        (sm89-make-spec '(isa.sm89::flo-rr (:sh . 0) (:signed . 1) (:inv . 0)) 'isa.sm89::flo-rr
                        '((isa.sm89::sh . 0) (isa.sm89::signed . 1) (isa.sm89::inv . 0)) :u32 '(b) '(:u32) mb)
        (sm89-make-spec '(isa.sm89::flo-rr (:sh . 1) (:signed . 0) (:inv . 0)) 'isa.sm89::flo-rr
                        '((isa.sm89::sh . 1) (isa.sm89::signed . 0) (isa.sm89::inv . 0)) :u32 '(b) '(:u32) mb)
        (sm89-make-spec '(isa.sm89::sgxt-rr (:signed . 0)) 'isa.sm89::sgxt-rr
                        '((isa.sm89::signed . 0)) :u32 '(a b) '(:u32 :u32) mab)
        (sm89-make-spec '(isa.sm89::sgxt-rr (:signed . 1)) 'isa.sm89::sgxt-rr
                        '((isa.sm89::signed . 1)) :u32 '(a b) '(:u32 :u32) mab)
        (sm89-make-spec 'isa.sm89::sel-rr 'isa.sm89::sel-rr nil
                        :u32 '(a b ps) '(:u32 :u32 :bool)
                        '(((:reg isa.sm89::ra) . a) ((:reg isa.sm89::rb) . b)
                          ((:flag isa.sm89::pr isa.sm89::p 1) . ps))))
       (loop for s in '(0 1) append
             (loop for c in '(1 2 3 4 5 6)
                   collect (sm89-make-spec `(isa.sm89::isetp-rr (:cmp . ,c) (:signed . ,s))
                                           'isa.sm89::isetp-rr
                                           `((isa.sm89::cmp . ,c) (isa.sm89::signed . ,s))
                                           :bool '(a b) '(:u32 :u32) mab :pred t)))
       (list
        ;; Unary not.pred before binary plop3 so (logxor x 1) prefers unary PLOP3
        (sm89-make-spec '(isa.sm89::plop3 (:lut0-lo . 7) (:lut0-hi . 1) (:lut1 . 0) (:pred-b . 7) (:pred-c . 7))
                        'isa.sm89::plop3
                        '((isa.sm89::lut0-lo . 7) (isa.sm89::lut0-hi . 1) (isa.sm89::lut1 . 0)
                          (isa.sm89::pred-b . 7) (isa.sm89::pred-c . 7))
                        :bool '(pa) '(:bool) '(((:flag isa.sm89::pr isa.sm89::p 1) . pa)) :pred t)
        (sm89-make-spec '(isa.sm89::plop3 (:lut0-lo . 0) (:lut0-hi . #x18) (:lut1 . 0) (:pred-c . 7))
                        'isa.sm89::plop3
                        '((isa.sm89::lut0-lo . 0) (isa.sm89::lut0-hi . #x18) (isa.sm89::lut1 . 0)
                          (isa.sm89::pred-c . 7))
                        :bool '(pa pb) '(:bool :bool) mpab :pred t)
        (sm89-make-spec '(isa.sm89::plop3 (:lut0-lo . 4) (:lut0-hi . #x1F) (:lut1 . 0) (:pred-c . 7))
                        'isa.sm89::plop3
                        '((isa.sm89::lut0-lo . 4) (isa.sm89::lut0-hi . #x1F) (isa.sm89::lut1 . 0)
                          (isa.sm89::pred-c . 7))
                        :bool '(pa pb) '(:bool :bool) mpab :pred t)
        (sm89-make-spec '(isa.sm89::plop3 (:lut0-lo . 4) (:lut0-hi . 7) (:lut1 . 0) (:pred-c . 7))
                        'isa.sm89::plop3
                        '((isa.sm89::lut0-lo . 4) (isa.sm89::lut0-hi . 7) (isa.sm89::lut1 . 0)
                          (isa.sm89::pred-c . 7))
                        :bool '(pa pb) '(:bool :bool) mpab :pred t)))))

  (defvar *sm89-scalar-tiles* nil)

  (defun sm89-scalar-tiles ()
    "Build and cache the SM89 scalar (:u32 / :bool) tiles derived from DEFSM89."
    (or *sm89-scalar-tiles*
        (setq *sm89-scalar-tiles*
              (mapcar (lambda (spec)
                        (list :op (getf spec :op)
                              :rkind (getf spec :rkind)
                              :params (getf spec :params)
                              :okinds (getf spec :okinds)
                              :body (sm89-derive-body (getf spec :insn) (getf spec :assume)
                                                      (getf spec :map) :pred (getf spec :pred))
                              :lanes 1))
                      *sm89-scalar-tile-specs*))))

  (define-isel-host :sm89
    :tiles sm89-scalar-tiles
    :leaf-p sm89-scalar-leaf-p
    :cost sm89-scalar-tile-cost
    :operand sm89-operand-value)

  (defvar *sm89-insn-tiles* nil)

  (defun sm89-insn-tiles ()
    "Single-GPR DEFINSN tiles of SM89 for identity pair covering."
    (or *sm89-insn-tiles*
        (setq *sm89-insn-tiles* (insn-tiles 'isa.sm89::sm89))))

  (defun sm89-insn-host ()
    "SM89 DEFINSN host plist priced by DocumentSASS SM89-SASS cost model."
    (insn-host 'isa.sm89::sm89 :tiles #'sm89-insn-tiles :cost #'sm89-tile-cost :operand #'sm89-operand-value))

  ;; ---- Host-agnostic scalar core equivalences + SAT-verified CEGIS matcher ----

  (defun sm89-strip-undef (body)
    "If BODY is (if GUARD (undefined[-behavior] ...) DEFINED), return (values DEFINED (not GUARD))."
    (if (and (consp body) (eq (car body) 'if) (= (length body) 4)
             (consp (third body)) (member (car (third body)) '(undefined undefined-behavior)))
        (values (fourth body) `(not ,(second body)))
        (values body nil)))

  (defun sm89-core-alternatives (expr kind)
    "Pure core-vocabulary equivalences (two's complement, min/max/abs, associativity, dpb)
     extending VOCABULARY-ALTERNATIVES for BURS COVER."
    (let ((base (vocabulary-alternatives expr kind))
          (extra nil))
      (cond
        ((and (consp expr) (eq (car expr) 'wrap) (eql (second expr) 32) (consp (third expr)))
         (let ((s (third expr)))
           (cond
             ((and (eq (car s) '-) (= (length s) 3))
              (push `(wrap 32 (+ ,(second s) (+ (logxor ,(third s) #xFFFFFFFF) 1))) extra))
             ((and (eq (car s) '-) (= (length s) 2))
              (let ((x (if (and (consp (second s)) (eq (car (second s)) 'sext) (eql (second (second s)) 32))
                           (third (second s)) (second s))))
                (push `(wrap 32 (+ (logxor ,x #xFFFFFFFF) 1)) extra)))
             ((and (eq (car s) '+) (= (length s) 3)
                   (consp (third s)) (eq (car (third s)) '+) (= (length (third s)) 3)
                   (eql (third (third s)) 1)
                   (consp (second (third s))) (eq (car (second (third s))) 'logxor)
                   (eql (third (second (third s))) #xFFFFFFFF))
              (push `(wrap 32 (- ,(second s) ,(second (second (third s))))) extra))
             ((and (eq (car s) '+) (= (length s) 3) (eql (third s) 1)
                   (consp (second s)) (eq (car (second s)) 'logxor)
                   (eql (third (second s)) #xFFFFFFFF))
              (push `(wrap 32 (- (sext 32 ,(second (second s))))) extra))
             ((and (eq (car s) '+) (= (length s) 4))
              (push `(wrap 32 (+ (wrap 32 (+ ,(second s) ,(third s))) ,(fourth s))) extra))
             ((and (eq (car s) 'abs) (= (length s) 2)
                   (consp (second s)) (eq (car (second s)) 'sext) (eql (second (second s)) 32))
              (let ((x (third (second s))))
                (push `(if (= (bit-at ,x 31) 1) (wrap 32 (- ,x)) ,x) extra)))
             ((and (member (car s) '(min max)) (= (length s) 3)
                   (consp (second s)) (eq (car (second s)) 'sext)
                   (consp (third s)) (eq (car (third s)) 'sext))
              (if (eq (car s) 'min)
                  (push `(if (< ,(third s) ,(second s)) ,(third (third s)) ,(third (second s))) extra)
                  (push `(if (< ,(second s) ,(third s)) ,(third (third s)) ,(third (second s))) extra))))))
        ((and (consp expr) (member (car expr) '(min max)) (= (length expr) 3))
         (if (eq (car expr) 'min)
             (push `(if (< ,(third expr) ,(second expr)) ,(third expr) ,(second expr)) extra)
             (push `(if (< ,(second expr) ,(third expr)) ,(third expr) ,(second expr)) extra)))
        ((and (consp expr) (eq (car expr) 'if) (= (length expr) 4))
         (let ((test (second expr)) (tb (third expr)) (fb (fourth expr)))
           (cond
             ((and (consp test) (eq (car test) '=) (eql (third test) 1)
                   (consp (second test)) (eq (car (second test)) 'bit-at) (eql (third (second test)) 31)
                   (consp tb) (eq (car tb) 'wrap) (eql (second tb) 32)
                   (consp (third tb)) (eq (car (third tb)) '-))
              (push `(wrap 32 (abs (sext 32 ,fb))) extra))
             ((and (consp test) (eq (car test) '=) (eql (third test) 1)
                   (consp (second test)) (eq (car (second test)) 'b2i)
                   (consp (second (second test))) (eq (car (second (second test))) '<))
              (let* ((cmp (second (second test))) (l (second cmp)) (r (third cmp)))
                (when (and (consp l) (eq (car l) 'sext) (consp r) (eq (car r) 'sext))
                  (cond ((and (equal tb (third l)) (equal fb (third r)))
                         (push `(wrap 32 (min ,r ,l)) extra))
                        ((and (equal tb (third r)) (equal fb (third l)))
                         (push `(wrap 32 (max ,l ,r)) extra))))
                (when (and (equal tb l) (equal fb r)) (push `(min ,r ,l) extra))
                (when (and (equal tb r) (equal fb l)) (push `(max ,l ,r) extra)))))))
        ((and (consp expr) (eq (car expr) 'dpb) (= (length expr) 4)
              (consp (third expr)) (eq (car (third expr)) 'byte))
         (let* ((f (second expr)) (c (second (third expr))) (b (third (third expr))) (a (fourth expr))
                (m `(if (= (min ,b 32) 64) 0 (wrap 32 (ash (wrap (min ,c 32) #xFFFFFFFF) (min ,b 32)))))
                (v `(if (= (min ,b 32) 64) 0 (wrap 32 (ash (wrap (min ,c 32) ,f) (min ,b 32))))))
           (push `(logior (logand ,a (wrap 32 (lognot ,m))) ,v) extra))))
      (append extra base)))

  (defun sm89-kind-width (k) (ecase k (:u32 32) (:bool 1)))

  (defun sm89-prove-scalar-plan (def-body plan host rkind fields &optional assume)
    "Verify all tile undefinedness guards in PLAN and prove (wrap W DEF-BODY) = PLAN via PROVE-SAME."
    (let* ((tiles (funcall (host-entry host :tiles)))
           (w (sm89-kind-width rkind)))
      (labels ((raw-expr (pl)
                 (if (eq (car pl) :leaf) (second pl)
                     (let ((tl (find-if (lambda (x)
                                          (and (equal (getf x :op) (second pl))
                                               (eq (getf x :rkind) (third pl))
                                               (equal (getf x :okinds) (fourth pl))))
                                        tiles)))
                       (unless tl (error "no tile for ~S" pl))
                       (sublis (mapcar #'cons (getf tl :params) (mapcar #'raw-expr (cddddr pl)))
                               (tile-defined-body tl)))))
               (guards-ok (pl)
                 (if (eq (car pl) :leaf) t
                     (let* ((tl (find-if (lambda (x)
                                           (and (equal (getf x :op) (second pl))
                                                (eq (getf x :rkind) (third pl))
                                                (equal (getf x :okinds) (fourth pl))))
                                         tiles))
                            (g (and tl (nth-value 1 (tile-defined-body tl)))))
                       (and (every #'guards-ok (cddddr pl))
                            (or (null g)
                                (let* ((ce (mapcar #'raw-expr (cddddr pl)))
                                       (gs (sublis (mapcar #'cons (getf tl :params) ce) g)))
                                  (eq (car (prove-same `(b2i ,gs) 0 :fields fields :assume assume)) :proved))))))))
        (when (guards-ok plan)
          (prove-same `(wrap ,w ,def-body) `(wrap ,w ,(raw-expr plan)) :fields fields :assume assume)))))

  (defun sm89-cegis-match (def-body rkind params okinds assume host)
    "Shape-blind depth-2 bottom-up CEGIS search over HOST tiles, verified by PROVE-SAME."
    (let* ((pool32 '(0 4 31 32 33 8 #x7FFFFFFF #x80000000 16 #xFFFFFFFE #xFFFFFFFF #x12345678))
           (tiles (funcall (host-entry host :tiles)))
           (cost-fn (host-entry host :cost))
           (fields (mapcar (lambda (p k) (cons p (sm89-kind-width k))) params okinds))
           (samples
            (let ((seed 135792468) (out nil))
              (dotimes (attempt 120 (nreverse out))
                (when (>= (length out) 6) (return (nreverse out)))
                (let* ((vals (loop for k in okinds for j from 0
                                   collect (cond
                                             ((eq k :bool) (logand (+ attempt (* j 5)) 1))
                                             ((and (= (length okinds) 3) (eq (nth 2 okinds) :u32) (< attempt 6))
                                              (nth j (list #xABCDEF01 (nth (mod attempt 5) '(0 4 8 16 28))
                                                           (nth (mod attempt 4) '(0 1 4 8)))))
                                             (t (let ((idx (+ attempt (* j 5))))
                                                  (if (< idx (length pool32)) (nth idx pool32)
                                                      (progn (setq seed (ldb (byte 32 0) (+ (* seed 1664525) 1013904223)))
                                                             seed)))))))
                       (env (mapcar #'cons params vals)))
                  (when (or (null assume) (eval (sublis env assume)))
                    (push vals out)))))))
      (when (null samples) (return-from sm89-cegis-match (values nil nil)))
      (let* ((nsamp (length samples))
             (tw (sm89-kind-width rkind))
             (target-fn (eval `(lambda ,params ,def-body)))
             (target-vec (coerce (loop for sv in samples collect (ldb (byte tw 0) (apply target-fn sv))) 'vector))
             (compiled (loop for tl in tiles
                             for tb = (tile-defined-body tl)
                             for tg = (nth-value 1 (tile-defined-body tl))
                             for fn = (and (not (and (consp tb) (member (car tb) '(undefined undefined-behavior))))
                                           (eval `(lambda ,(getf tl :params) ,tb)))
                             for gfn = (and tg (eval `(lambda ,(getf tl :params) ,tg)))
                             when fn collect (list tl fn gfn (funcall cost-fn (getf tl :op) (getf tl :rkind)))))
             (seen (make-hash-table :test 'equal))
             (l0 nil) (l1 nil) (best-cost nil) (best-plan nil))
        (labels ((match-vec-p (fn w gfn args)
                   (let ((v0 (first args)) (v1 (second args)) (v2 (third args)))
                     (case (length args)
                       (1 (and (or (null gfn) (not (funcall gfn (svref v0 0))))
                               (eql (ldb (byte w 0) (funcall fn (svref v0 0))) (svref target-vec 0))
                               (loop for j from 1 below nsamp
                                     always (and (or (null gfn) (not (funcall gfn (svref v0 j))))
                                                 (eql (ldb (byte w 0) (funcall fn (svref v0 j))) (svref target-vec j))))))
                       (2 (and (or (null gfn) (not (funcall gfn (svref v0 0) (svref v1 0))))
                               (eql (ldb (byte w 0) (funcall fn (svref v0 0) (svref v1 0))) (svref target-vec 0))
                               (loop for j from 1 below nsamp
                                     always (and (or (null gfn) (not (funcall gfn (svref v0 j) (svref v1 j))))
                                                 (eql (ldb (byte w 0) (funcall fn (svref v0 j) (svref v1 j))) (svref target-vec j))))))
                       (3 (and (or (null gfn) (not (funcall gfn (svref v0 0) (svref v1 0) (svref v2 0))))
                               (eql (ldb (byte w 0) (funcall fn (svref v0 0) (svref v1 0) (svref v2 0))) (svref target-vec 0))
                               (loop for j from 1 below nsamp
                                     always (and (or (null gfn) (not (funcall gfn (svref v0 j) (svref v1 j) (svref v2 j))))
                                                 (eql (ldb (byte w 0) (funcall fn (svref v0 j) (svref v1 j) (svref v2 j))) (svref target-vec j)))))))))
                 (add-seen (lvl rk vec cost plan const-p &optional simple-p)
                   (let* ((key (cons rk (coerce vec 'list))) (old (gethash key seen)))
                     (when (or (null old) (< cost (first old)))
                       (setf (gethash key seen) (list cost plan const-p simple-p))
                       (unless old
                         (let ((e (list rk vec cost plan const-p simple-p)))
                           (if (= lvl 0) (push e l0) (push e l1)))))))
                 (try-match (tl tr tk plans cost)
                   (when (or (null best-cost) (< cost best-cost))
                     (let* ((cand (list* :op (getf tl :op) tr tk plans))
                            (res (sm89-prove-scalar-plan def-body cand host rkind fields assume)))
                       (when (and res (eq (car res) :proved))
                         (setq best-cost cost best-plan cand))))))
          (loop for p in params for k in okinds for i from 0
                do (add-seen 0 k (coerce (mapcar (lambda (sv) (nth i sv)) samples) 'vector) 0 (list :leaf p) nil t))
          (dolist (c '(0 1 31 32 #xFFFFFFFF))
            (add-seen 0 :u32 (coerce (make-list nsamp :initial-element (ldb (byte 32 0) c)) 'vector)
                      0 (list :leaf c) t t))
          (dolist (item compiled)
            (destructuring-bind (tl fn gfn tcost) item
              (let ((tk (getf tl :okinds)) (tr (getf tl :rkind)))
                (when (<= 1 (length tk) 3)
                  (let ((w (sm89-kind-width tr))
                        (buckets (mapcar (lambda (k) (remove-if-not (lambda (e) (eq (first e) k)) l0)) tk)))
                    (labels ((pick1 (i acc has-var csum)
                               (if (= i (length tk))
                                   (when has-var
                                     (let* ((args (reverse acc))
                                            (av (mapcar #'second args))
                                            (cost (+ tcost csum)))
                                       (when (or (null gfn)
                                                 (loop for j from 0 below nsamp
                                                       always (not (apply gfn (mapcar (lambda (v) (svref v j)) av)))))
                                         (let ((vec (coerce (loop for j from 0 below nsamp
                                                                  collect (ldb (byte w 0) (apply fn (mapcar (lambda (v) (svref v j)) av))))
                                                            'vector)))
                                           (when (and (eq tr rkind) (equalp vec target-vec))
                                             (try-match tl tr tk (mapcar #'fourth args) cost))
                                           (add-seen 1 tr vec cost (list* :op (getf tl :op) tr tk (mapcar #'fourth args))
                                                     nil (or (= (length tk) 1)
                                                             (and (= (length tk) 2) (some #'fifth args))))))))
                                   (dolist (e (nth i buckets))
                                     (pick1 (1+ i) (cons e acc) (or has-var (not (fifth e))) (+ csum (third e)))))))
                      (pick1 0 nil nil 0)))))))
          (when best-plan (return-from sm89-cegis-match (values best-cost best-plan)))
          (let ((pool (append l1 l0)))
            (dolist (item compiled)
              (destructuring-bind (tl fn gfn tcost) item
                (let ((tk (getf tl :okinds)) (tr (getf tl :rkind)))
                  (when (and (eq tr rkind) (<= 1 (length tk) 3))
                    (let* ((arity (length tk)) (w (sm89-kind-width tr))
                           (b-all (mapcar (lambda (k)
                                            (remove-if-not (lambda (e)
                                                             (and (eq (first e) k)
                                                                  (or (< arity 3) (= (third e) 0) (sixth e))))
                                                           pool))
                                          tk)))
                      (case arity
                        (1 (dolist (e0 (first b-all))
                             (when (> (third e0) 0)
                               (let ((cost (+ tcost (third e0))))
                                 (when (and (or (null best-cost) (< cost best-cost))
                                            (match-vec-p fn w gfn (list (second e0))))
                                   (try-match tl tr tk (list (fourth e0)) cost))))))
                        (2 (dolist (e0 (first b-all))
                             (dolist (e1 (second b-all))
                               (when (or (> (third e0) 0) (> (third e1) 0))
                                 (let ((cost (+ tcost (third e0) (third e1))))
                                   (when (and (or (null best-cost) (< cost best-cost))
                                              (match-vec-p fn w gfn (list (second e0) (second e1))))
                                     (try-match tl tr tk (list (fourth e0) (fourth e1)) cost)))))))
                        (3 (dolist (e0 (first b-all))
                             (let ((c0 (third e0)) (l0p (> (third e0) 0)))
                               (dolist (e1 (second b-all))
                                 (let ((c1 (+ c0 (third e1))) (n1 (+ (if l0p 1 0) (if (> (third e1) 0) 1 0))))
                                   (when (and (<= n1 2) (or (null best-cost) (< (+ tcost c1) best-cost)))
                                     (dolist (e2 (third b-all))
                                       (let ((n2 (+ n1 (if (> (third e2) 0) 1 0))))
                                         (when (and (<= 1 n2 2)
                                                    (or (null best-cost) (< (+ tcost c1 (third e2)) best-cost))
                                                    (match-vec-p fn w gfn (list (second e0) (second e1) (second e2))))
                                           (try-match tl tr tk (list (fourth e0) (fourth e1) (fourth e2))
                                                      (+ tcost c1 (third e2)))))))))))))))))))
          (values best-cost best-plan)))))

  (defun sm89-match-scalar (def-body rkind params okinds assume host &key skip-cegis)
    "Match DEF-BODY onto HOST via BURS COVER (with core alternatives) then CEGIS fallback,
     returning (values cost plan proof-status)."
    (let ((fields (mapcar (lambda (p k) (cons p (sm89-kind-width k))) params okinds)))
      (multiple-value-bind (cost plan)
          (with-isel-host (host)
            (let ((*alternatives* #'sm89-core-alternatives))
              (cover (explicit-conditions def-body) rkind params (make-hash-table :test 'equal))))
        (when plan
          (let ((res (sm89-prove-scalar-plan def-body plan host rkind fields assume)))
            (when (and res (eq (car res) :proved))
              (return-from sm89-match-scalar (values cost plan :proved))))))
      (unless skip-cegis
        (multiple-value-bind (scost splan)
            (sm89-cegis-match def-body rkind params okinds assume host)
          (when splan
            (return-from sm89-match-scalar (values scost splan :proved)))))
      (values nil nil :unmatched))))

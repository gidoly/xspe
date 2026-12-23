;;;; sm89.lisp - SM89 (Ada Lovelace) host layer, body normalization, and generic scalar matcher.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Builds SM89 host tiles directly from DEFSM89 instruction semantics in
;;;; src/isa/nvsass/ via symexec, priced by ISA.NVSASS:NVSASS-INSN-COST-UNITS on
;;;; the DocumentSASS SM89-SASS cost model. Defines the :sm89 scalar host
;;;; table, SM89-INSN-HOST for DEFINSN covering, and host-agnostic scalar
;;;; cover/CEGIS matching helpers shared by CUDA<->SM89 pairs.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(*sm89-neutral-fields* *sm89-scalar-tile-specs*
            sm89-gpr-width sm89-zero-reg
            sm89-operand-value sm89-tile-cost sm89-scalar-tile-cost
            sm89-scalar-leaf-p sm89-derive-body sm89-derive-scalar-tiles
            sm89-scalar-tiles sm89-tile-of
            sm89-insn-tiles sm89-insn-tile-of sm89-insn-host
            sm89-strip-undef sm89-core-alternatives
            sm89-prove-scalar-plan sm89-match-scalar
            *sm89-float-neutral-fields* sm89-float-tiles sm89-float-host
            sm89-float-normalize sm89-match-float sm89-grv-coverage
            *sm89-f64-tiles* sm89-f64-tiles sm89-f64-host sm89-match-f64
            *sm89-grv-ext-specs* sm89-grv-ext-coverage
            sm89-finite-f32-assumes sm89-pair-assume sm89-pair-tilings
            sm89-op-lambda *sm89-grv-rewrites*
            verify-sm89-scalar-tiles prove-sm89-scalar-tiles)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *sm89-neutral-fields*
    '((isa.nvsass::p . 7) (isa.nvsass::q . 7) (isa.nvsass::pred-d . 7) (isa.nvsass::pred-dn . 7)
      (isa.nvsass::pred-s . 7) (isa.nvsass::pred-s-not . 0) (isa.nvsass::pred-s-all . 15)
      (isa.nvsass::pred-x . 7) (isa.nvsass::pred-x-not . 1) (isa.nvsass::lanes . 15)
      (isa.nvsass::mode . 0) (isa.nvsass::cbuf-cx . 0) (isa.nvsass::carry-0 . 7)
      (isa.nvsass::carry-0-not . 0) (isa.nvsass::carry-1 . 7) (isa.nvsass::carry-1-not . 0)
      (isa.nvsass::x . 0) (isa.nvsass::a-neg . 0) (isa.nvsass::b-neg . 0) (isa.nvsass::c-neg . 0)
      (isa.nvsass::neg . 0) (isa.nvsass::pand . 0) (isa.nvsass::bop . 0) (isa.nvsass::ex . 0)
      (isa.nvsass::pred-lo . 7) (isa.nvsass::pred-lo-not . 0) (isa.nvsass::pred-c . 7)
      (isa.nvsass::pred-c-not . 0) (isa.nvsass::pred-a-not . 0) (isa.nvsass::pred-b-not . 0)
      (isa.nvsass::c-uniform . 0) (isa.nvsass::sr . 255) (isa.nvsass::wide . 0))
    "Neutral SM89 field defaults that disable side predicate writes, carry-ins, negations, and raises.")

  (defparameter *sm89-float-neutral-fields*
    '((isa.nvsass::ftz . 0) (isa.nvsass::sat . 0) (isa.nvsass::fmz . 0) (isa.nvsass::scale . 0)
      (isa.nvsass::a-abs . 0) (isa.nvsass::b-abs . 0) (isa.nvsass::c-abs . 0)
      (isa.nvsass::nan . 0) (isa.nvsass::xorsign . 0) (isa.nvsass::b90 . 0) (isa.nvsass::f87w3 . 7)
      (isa.nvsass::hsel . 0) (isa.nvsass::ntz . 0) (isa.nvsass::rnd . 0) (isa.nvsass::width . 0))
    "Neutral FP32 SM89 field defaults applied only to float tiles during emission.")

  (defun sm89-gpr-width ()
    "GPR bit width of SM89, derived from DEFREGS (:gpr)."
    (or (host-gpr-width 'isa.nvsass::sm89) 32))

  (defun sm89-zero-reg ()
    "Hardwired zero GPR index of SM89 (RZ = 255), derived from DEFREGS (:zero)."
    (let ((f (find :gpr (core::find-regs 'isa.nvsass::sm89) :key #'core::rf-role)))
      (and f (or (core::rf-zero-reads f) (core::rf-zero f)))))

  (defun sm89-operand-value (kind expr)
    "Value view of an SM89 operand of KIND: GPRs at DEFREGS width, 1-bit predicates, or field bits."
    (let ((w (sm89-gpr-width)))
      (case kind
        ((:u32 :f32 :i32 :i64) `(wrap ,w ,expr))
        (:bool `(wrap 1 ,expr))
        (t (if (and (consp kind) (eq (car kind) :field))
               `(wrap ,(second kind) ,expr)
               expr)))))

  (defun sm89-tile-cost (op &optional kind)
    "Instruction cost in DocumentSASS SM89-SASS cost units for OP (symbol or (symbol . fields))."
    (declare (ignore kind))
    (or (isa.nvsass:nvsass-insn-cost-units (if (consp op) (car op) op) 'isa.nvsass::nvsass-sm89)
        1000000))

  (defun sm89-scalar-tile-cost (op kind)
    (sm89-tile-cost op kind))

  (defun sm89-scalar-leaf-p (expr kind leaves)
    "True when EXPR is a valid SM89 scalar leaf of KIND (:u32 GPR/imm at DEFREGS width or :bool predicate)."
    (let ((w (sm89-gpr-width)))
      (or (and (eq kind :u32)
               (or (member expr leaves)
                   (and (integerp expr) (<= (- (ash 1 (1- w))) expr) (< expr (ash 1 w)))))
          (and (eq kind :bool)
               (or (member expr leaves) (eql expr 0) (eql expr 1))))))

  (defun sm89-find-insn (name)
    (let ((isa (core:find-isa 'isa.nvsass::sm89)))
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
            ((and (eq op 'wrap) (= (length args) 2) (eql (first args) (sm89-gpr-width))
                  (symbolp (second args)) (member (second args) '(a b c)))
             (second args))
            ((and (eq op 'bit-field) (= (length args) 3) (integerp (second args)) (integerp (third args))
                  (consp (first args)) (eq (car (first args)) 'wrap) (integerp (second (first args)))
                  (<= (+ (second args) (third args)) (second (first args))))
             (list 'bit-field (third (first args)) (second args) (third args)))
            ((and (eq op 'min) (= (length args) 2) (integerp (first args)) (integerp (second args)))
             (min (first args) (second args)))
            ((and (eq op '>) (= (length args) 2) (integerp (first args)) (integerp (second args)))
             (> (first args) (second args)))
            ((and (eq op 'and) (member nil args)) nil)
            ((and (eq op 'if) (= (length args) 3) (null (first args))) (third args))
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

  (defun sm89-neutral-assumptions (fields assume pred-p)
    "Build assumption alist combining ASSUME, target dest, active predicate slots, and neutral defaults."
    (let* ((sel-pred (and (not pred-p) (member 'isa.nvsass::pred-s fields)
                          (not (member 'isa.nvsass::signed fields))
                          (not (assoc 'isa.nvsass::pred-s assume))))
           (plop-pred (and pred-p (member 'isa.nvsass::pred-a fields) (member 'isa.nvsass::pred-b fields)))
           (extra (append assume
                          (and pred-p '((isa.nvsass::pred-d . 1)))
                          (and (not pred-p) (member 'isa.nvsass::rd fields) '((isa.nvsass::rd . 0)))
                          (and sel-pred '((isa.nvsass::pred-s . 1)))
                          (and plop-pred
                               (append (unless (assoc 'isa.nvsass::pred-a assume) '((isa.nvsass::pred-a . 1)))
                                       (unless (assoc 'isa.nvsass::pred-b assume) '((isa.nvsass::pred-b . 2)))))))
           (defaults (remove-if-not (lambda (p) (member (car p) fields)) *sm89-neutral-fields*))
           (out nil))
      (dolist (p (append extra defaults) (nreverse out))
        (unless (assoc (car p) out) (push p out)))))

  (defun sm89-derive-body (insn-name assume params-map &key pred)
    "Derive clean core-vocabulary tile body directly from INSN-NAME's DEFSM89 semantics."
    (let* ((insn (sm89-find-insn insn-name))
           (fields (mapcar #'car (core::insn-fields insn)))
           (zreg (sm89-zero-reg))
           (asm (sm89-neutral-assumptions fields assume pred))
           (ws (guest-writes insn asm))
           (target (find-if (lambda (w)
                              (equal (car w) (if pred
                                                 '(:place (:flag isa.nvsass::pr isa.nvsass::p isa.nvsass::pred-d))
                                                 '(:reg isa.nvsass::rd))))
                            ws)))
      (unless target
        (error "sm89-derive-body: no target write for ~S under ~S" insn-name asm))
      (sm89-simplify-pred-expr
       (sublis params-map (subst 0 (list :reg zreg) (sublis asm (cdr target) :test #'equal) :test #'equal)
               :test #'equal)
       pred)))

  (defun sm89-pure-scalar-expr-p (expr field-syms)
    "True when EXPR is a pure scalar integer/predicate core expression with no unbound fields,
     floating-point ops, memory accesses, or unmodelled state readers."
    (cond
      ((eq expr :unknown) nil)
      ((keywordp expr) nil)
      ((symbolp expr)
       (and (not (member expr field-syms))
            (let ((nm (symbol-name expr)))
              (and (not (and (>= (length nm) 5) (string= nm "SM89-" :end1 5)))
                   (not (and (>= (length nm) 6) (string= nm "*SM89-" :end1 6)))))))
      ((atom expr) t)
      ((eq (car expr) 'quote) t)
      ((member (car expr) '(:reg :rf :flag :place mem-read mem-write aref undefined undefined-behavior
                            core::fadd core::fsub core::fmul core::fdiv core::ffma core::fsqrt
                            core::fcvt-to-int core::fcvt-from-int core::fcvt-float core::fcmp
                            core::fmin core::fmax core::fabs core::fneg))
       nil)
      (t (every (lambda (x) (sm89-pure-scalar-expr-p x field-syms)) (cdr expr)))))

  (defun sm89-scalar-candidate-p (insn fields)
    "True when SM89 DEFINSN INSN with field names FIELDS is a lane scalar register-only candidate."
    (and (not (member (insn-name insn) isa.nvsass::*sm89-ualu*))
         (or (member 'isa.nvsass::rd fields) (member 'isa.nvsass::pred-d fields))
         (not (intersection fields
                            '(isa.nvsass::imm isa.nvsass::cbuf-bank isa.nvsass::cbuf-offset
                              isa.nvsass::ub isa.nvsass::uc isa.nvsass::f32w8 isa.nvsass::f64w8
                              isa.nvsass::f72w8 isa.nvsass::mode)))))

  (defun sm89-scalar-specializations (fields pred-p zreg)
    "Derive mode and zero-register specialization alists from an instruction's DEFINSN field signature."
    (cond
      ;; 3-input GPR LUT: AND/OR/XOR (rc=RZ) and NOT (rb=rc=RZ)
      ((member 'isa.nvsass::lut fields)
       (loop for (lut . unary) in '((#xC0) (#xFC) (#x3C) (#x0F . t))
             collect (if unary
                         `((isa.nvsass::lut . ,lut) (isa.nvsass::rb . ,zreg) (isa.nvsass::rc . ,zreg))
                         `((isa.nvsass::lut . ,lut) (isa.nvsass::rc . ,zreg)))))
      ;; 3-input predicate LUT: unary NOT first so (logxor x 1) prefers unary PLOP3, then AND/OR/XOR
      ((and (member 'isa.nvsass::lut0-lo fields) (member 'isa.nvsass::lut0-hi fields) (member 'isa.nvsass::lut1 fields))
       (loop for (lut . unary) in '((#x0F . t) (#xC0) (#xFC) (#x3C))
             for lo = (ldb (byte 3 0) lut)
             for hi = (ash lut -3)
             collect (if unary
                         `((isa.nvsass::lut0-lo . ,lo) (isa.nvsass::lut0-hi . ,hi) (isa.nvsass::lut1 . 0)
                           (isa.nvsass::pred-b . 7) (isa.nvsass::pred-c . 7))
                         `((isa.nvsass::lut0-lo . ,lo) (isa.nvsass::lut0-hi . ,hi) (isa.nvsass::lut1 . 0)
                           (isa.nvsass::pred-c . 7)))))
      ;; Funnel shift: clamped 32-bit SHL (rc=RZ), SHR.U (ra=RZ), SHR.S (ra=RZ)
      ((and (member 'isa.nvsass::dtype fields) (member 'isa.nvsass::right fields)
            (member 'isa.nvsass::hi fields) (member 'isa.nvsass::w fields))
       (list `((isa.nvsass::dtype . 2) (isa.nvsass::right . 0) (isa.nvsass::hi . 0) (isa.nvsass::w . 0) (isa.nvsass::rc . ,zreg))
             `((isa.nvsass::dtype . 3) (isa.nvsass::right . 1) (isa.nvsass::hi . 1) (isa.nvsass::w . 0) (isa.nvsass::ra . ,zreg))
             `((isa.nvsass::dtype . 0) (isa.nvsass::right . 1) (isa.nvsass::hi . 1) (isa.nvsass::w . 0) (isa.nvsass::ra . ,zreg))))
      ;; Predicate integer comparison: signed in {0,1} x non-constant cmp in {1..6}
      ((and pred-p (member 'isa.nvsass::cmp fields) (member 'isa.nvsass::signed fields))
       (loop for s in '(0 1) append
             (loop for c in '(1 2 3 4 5 6)
                   collect `((isa.nvsass::cmp . ,c) (isa.nvsass::signed . ,s)))))
      ;; Leading-bit / CLZ: sh=0 unsigned/signed, sh=1 unsigned
      ((and (member 'isa.nvsass::sh fields) (member 'isa.nvsass::signed fields) (member 'isa.nvsass::inv fields))
       '(((isa.nvsass::sh . 0) (isa.nvsass::signed . 0) (isa.nvsass::inv . 0))
         ((isa.nvsass::sh . 0) (isa.nvsass::signed . 1) (isa.nvsass::inv . 0))
         ((isa.nvsass::sh . 1) (isa.nvsass::signed . 0) (isa.nvsass::inv . 0))))
      ;; Popcount with non-inverted input
      ((member 'isa.nvsass::inv fields)
       '(((isa.nvsass::inv . 0))))
      ;; Min/Max with signedness and predicate sense
      ((and (member 'isa.nvsass::signed fields) (member 'isa.nvsass::pred-s fields) (member 'isa.nvsass::pred-s-not fields))
       (loop for s in '(0 1) append
             (loop for pnot in '(0 1)
                   collect `((isa.nvsass::signed . ,s) (isa.nvsass::pred-s-not . ,pnot)))))
      ;; Signed 3-operand high multiply: rc=RZ, signed in {0,1}
      ((and (member 'isa.nvsass::signed fields) (member 'isa.nvsass::rc fields))
       (loop for s in '(0 1)
             collect `((isa.nvsass::rc . ,zreg) (isa.nvsass::signed . ,s))))
      ;; Signed/unsigned bitfield extend
      ((member 'isa.nvsass::signed fields)
       '(((isa.nvsass::signed . 0))
         ((isa.nvsass::signed . 1))))
      ;; 3-input adder with b-neg and dual carry-out: ADD, SUB, NEG via RZ + base 3-add
      ((and (member 'isa.nvsass::ra fields) (member 'isa.nvsass::rb fields) (member 'isa.nvsass::rc fields)
            (member 'isa.nvsass::b-neg fields) (member 'isa.nvsass::q fields))
       (list `((isa.nvsass::rc . ,zreg))
             `((isa.nvsass::rc . ,zreg) (isa.nvsass::b-neg . 1))
             `((isa.nvsass::ra . ,zreg) (isa.nvsass::rc . ,zreg) (isa.nvsass::b-neg . 1))
             nil))
      ;; 3-input multiply-add: MUL via rc=RZ + base MAD
      ((and (member 'isa.nvsass::ra fields) (member 'isa.nvsass::rb fields) (member 'isa.nvsass::rc fields))
       (list `((isa.nvsass::rc . ,zreg))
             nil))
      ;; Base instruction without mode/zero-reg specializations
      (t (list nil))))

  (defun sm89-trap-dead-p (tr asm)
    "True when trap condition TR is statically false under ASM."
    (and (not (eq tr :unknown))
         (let ((v (simp (sublis asm tr :test #'equal))))
           (cond ((or (null v) (eql v 0)) t)
                 ((sm89-pure-scalar-expr-p v nil)
                  (let ((has-var nil))
                    (labels ((scan (x)
                               (cond ((consp x) (unless (eq (car x) 'quote) (mapc #'scan (cdr x))))
                                     ((and (symbolp x) (not (member x '(t nil)))) (setq has-var t)))))
                      (scan v))
                    (and (not has-var)
                         (let ((r (eval v))) (or (null r) (eql r 0))))))
                 (t nil)))))

  (defun sm89-build-scalar-tile (insn fields assume pred-p zreg)
    "Derive one SM89 scalar tile from DEFINSN INSN under ASSUME via GUEST-WRITES, or NIL."
    (let* ((asm (sm89-neutral-assumptions fields assume pred-p))
           (dest-key (if pred-p
                         '(:place (:flag isa.nvsass::pr isa.nvsass::p isa.nvsass::pred-d))
                         '(:reg isa.nvsass::rd))))
      (multiple-value-bind (w0 traps) (tile-writes insn asm)
        (let* ((w (latest-writes w0))
               (target (and (= (length w) 1) (equal (caar w) dest-key) (car w))))
          (when (and target (every (lambda (tr) (sm89-trap-dead-p tr asm)) traps)
                     (not (eq (cdr target) :unknown)))
            (let* ((e0 (subst 0 (list :reg zreg) (sublis asm (cdr target) :test #'equal) :test #'equal))
                   (ra-zero-p (and (eql (cdr (assoc 'isa.nvsass::ra assume)) zreg)
                                   (tree-has '(:reg isa.nvsass::rc) e0)))
                   (params nil) (okinds nil) (op-fields nil) (pmap nil))
              (flet ((add-op (place param kind field)
                       (when (tree-has place e0)
                         (push param params)
                         (push kind okinds)
                         (push field op-fields)
                         (push (cons place param) pmap))))
                (if ra-zero-p
                    (progn
                      (add-op '(:reg isa.nvsass::rc) 'a :u32 'isa.nvsass::rc)
                      (add-op '(:reg isa.nvsass::rb) 'b :u32 'isa.nvsass::rb))
                    (progn
                      (add-op '(:reg isa.nvsass::ra) 'a :u32 'isa.nvsass::ra)
                      (add-op '(:reg isa.nvsass::rb) 'b :u32 'isa.nvsass::rb)
                      (add-op '(:reg isa.nvsass::rc) 'c :u32 'isa.nvsass::rc)))
                (when (eql (cdr (assoc 'isa.nvsass::pred-s asm)) 1)
                  (add-op '(:flag isa.nvsass::pr isa.nvsass::p 1) 'ps :bool 'isa.nvsass::pred-s))
                (when (eql (cdr (assoc 'isa.nvsass::pred-a asm)) 1)
                  (add-op '(:flag isa.nvsass::pr isa.nvsass::p 1) 'pa :bool 'isa.nvsass::pred-a))
                (when (eql (cdr (assoc 'isa.nvsass::pred-b asm)) 2)
                  (add-op '(:flag isa.nvsass::pr isa.nvsass::p 2) 'pb :bool 'isa.nvsass::pred-b)))
              (setq params (nreverse params)
                    okinds (nreverse okinds)
                    op-fields (nreverse op-fields)
                    pmap (nreverse pmap))
              (let ((raw (sublis pmap e0 :test #'equal)))
                (when (sm89-pure-scalar-expr-p raw fields)
                  (let ((body (sm89-simplify-pred-expr raw pred-p)))
                    (when (sm89-pure-scalar-expr-p body fields)
                      (let ((op (if assume
                                    (cons (insn-name insn)
                                          (mapcar (lambda (p)
                                                    (cons (intern (symbol-name (car p)) :keyword) (cdr p)))
                                                  assume))
                                    (insn-name insn))))
                        (list :op op
                              :rkind (if pred-p :bool :u32)
                              :params params
                              :okinds okinds
                              :body body
                              :raw raw
                              :insn (insn-name insn)
                              :dest (if pred-p 'isa.nvsass::pred-d 'isa.nvsass::rd)
                              :fields op-fields
                              :fixed assume
                              :assume assume
                              :map pmap
                              :pred pred-p
                              :lanes 1))))))))))))

  (defvar *sm89-scalar-tile-specs* nil
    "Automatically derived SM89 scalar tile specifications (populated by SM89-SCALAR-TILES).")
  (defvar *sm89-scalar-tiles* nil)
  (defvar *sm89-scalar-tile-index* nil "O(1) hash table mapping SM89 scalar tile :op -> tile.")

  (defun sm89-derive-scalar-tiles ()
    "Derive all SM89 scalar (:u32 / :bool) host tiles automatically from (ISA-INSN-LIST 'ISA.NVSASS::SM89)."
    (let ((zreg (sm89-zero-reg))
          (out nil))
      (dolist (insn (isa-insn-list 'isa.nvsass::sm89) (nreverse out))
        (let ((fields (mapcar #'car (insn-fields insn))))
          (when (sm89-scalar-candidate-p insn fields)
            (let ((pred-p (and (member 'isa.nvsass::pred-d fields)
                               (not (member 'isa.nvsass::rd fields)))))
              (dolist (assume (sm89-scalar-specializations fields pred-p zreg))
                (let ((tl (sm89-build-scalar-tile insn fields assume pred-p zreg)))
                  (when tl (push tl out))))))))))

  (defun sm89-scalar-tiles ()
    "Build and cache the SM89 scalar (:u32 / :bool) tiles derived automatically from DEFSM89."
    (or *sm89-scalar-tiles*
        (let ((tiles (sm89-derive-scalar-tiles))
              (idx (make-hash-table :test 'equal)))
          (dolist (tl tiles)
            (setf (gethash (getf tl :op) idx) tl))
          (setq *sm89-scalar-tile-index* idx
                *sm89-scalar-tile-specs* tiles
                *sm89-scalar-tiles* tiles))))

  (defun sm89-tile-of (op)
    "O(1) lookup of an SM89 scalar tile by :op."
    (sm89-scalar-tiles)
    (gethash op *sm89-scalar-tile-index*))

  (dolist (key '(:sm89 :sm89-float :sm89-f64)) (register-host-bytes key 'isa.nvsass::sm89))
  (define-isel-host :sm89
    :tiles sm89-scalar-tiles
    :leaf-p sm89-scalar-leaf-p
    :cost sm89-scalar-tile-cost
    :operand sm89-operand-value)

  (defvar *sm89-insn-tiles* nil)
  (defvar *sm89-insn-tile-index* nil "O(1) hash table mapping SM89 DEFINSN tile :op -> tile.")

  (defun sm89-build-insn-tile (insn)
    "Derive one single-result DEFINSN tile for SM89 with :insn, :dest, :tied, :fields, and :raw metadata."
    (let* ((isa 'isa.nvsass::sm89)
           (assume (guest-assumptions insn)))
      (multiple-value-bind (w0 traps) (tile-writes insn assume)
        (let* ((w (latest-writes w0))
               (key (and w (result-key (first w) isa)))
               (e (and w (cdr (first w)))))
          (when (and (= (length w) 1) (not (eq e :unknown)) (consp key) (not (member :unknown traps))
                     (not (reads-other-state-p e isa))
                     (notany (lambda (tr) (reads-other-state-p tr isa)) traps)
                     (result-key-p key e))
            (let* ((store (eq (car key) :effect))
                   (files (operand-files isa))
                   (body (width-normal e insn key))
                   (tr (mapcar (lambda (x) (width-normal `(b2i ,x) insn)) traps))
                   (regs (loop for f in (insn-fields insn)
                               when (or (tree-has (list :reg (first f)) body)
                                        (tree-has (list :reg (first f)) tr))
                                 collect (first f)))
                   (fregs (loop for f in (insn-fields insn)
                                for file = (and (not (member (first f) regs))
                                                (find-if (lambda (fl)
                                                           (or (tree-has (list :rf fl (first f)) body)
                                                               (tree-has (list :rf fl (first f)) tr)))
                                                         files))
                                when file collect (cons (first f) file)))
                   (imms (loop for f in (insn-fields insn)
                               when (and (not (member (first f) regs))
                                         (not (assoc (first f) fregs))
                                         (or (tree-has (first f) body) (tree-has (first f) tr)))
                                 collect f))
                   (vars (append (mapcar (lambda (r) (cons (list :reg r) r)) regs)
                                 (mapcar (lambda (r) (cons (list :rf (cdr r) (car r)) (car r))) fregs)))
                   (dest (and (eq (car key) :reg) (second key)))
                   (tied (and dest (position dest regs)))
                   (params (append regs (mapcar #'car fregs) (mapcar #'first imms))))
              (list :op (insn-name insn)
                    :rkind (cond (store :effect) ((eq (car key) :rf) (file-kind (second key) isa)) (t :i64))
                    :params params
                    :okinds (append (mapcar (lambda (r) (declare (ignore r)) :i64) regs)
                                    (mapcar (lambda (r) (file-kind (cdr r) isa)) fregs)
                                    (mapcar (lambda (f) (list :field (third f))) imms))
                    :body (sublis vars body :test #'equal)
                    :raw (sublis vars e :test #'equal)
                    :traps (sublis vars tr :test #'equal)
                    :insn (insn-name insn)
                    :dest dest
                    :tied tied
                    :fixed assume
                    :fields params)))))))

  (defun sm89-insn-tiles ()
    "Single-GPR DEFINSN tiles of SM89 for identity pair covering, with metadata and O(1) index."
    (or *sm89-insn-tiles*
        (let ((tiles (remove nil (mapcar #'sm89-build-insn-tile (isa-insn-list 'isa.nvsass::sm89))))
              (idx (make-hash-table :test 'equal)))
          (dolist (tl tiles)
            (setf (gethash (getf tl :op) idx) tl))
          (setq *sm89-insn-tile-index* idx
                *sm89-insn-tiles* tiles))))

  (defun sm89-insn-tile-of (op)
    "O(1) lookup of an SM89 DEFINSN tile by :op."
    (sm89-insn-tiles)
    (gethash op *sm89-insn-tile-index*))

  (defun sm89-insn-host ()
    "SM89 DEFINSN host plist priced by DocumentSASS SM89-SASS cost model."
    (insn-host 'isa.nvsass::sm89
               :tiles #'sm89-insn-tiles
               :cost #'sm89-tile-cost
               :bind-target (width-bind-target (sm89-gpr-width))
               :operand #'sm89-operand-value))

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

  (defun sm89-kind-width (k) (ecase k (:u32 (sm89-gpr-width)) (:f32 (sm89-gpr-width)) (:bool 1)))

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
          (prove-same `(wrap ,w ,def-body) `(wrap ,w ,(sm89-fold-const (simp (raw-expr plan)) (eq rkind :bool)))
                      :fields fields :assume assume)))))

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

  ;; ---- SM89 FP32 float tiles (:sm89-float host, derived from DEFSM89 FPU semantics) ----

  (defparameter *sm89-float-rules*
    `((sm89-frcp-approx (k n b) (fapprox :f32 k n (fdiv :f32 :rne #x3F800000 b))
                        (fdiv :f32 :rne #x3F800000 b))
      (sm89-fdiv-approx (k n a b) (fapprox :f32 k n (fdiv :f32 :rne a b))
                        (fmul :f32 :rne a (fdiv :f32 :rne #x3F800000 b)))
      (sm89-fpow-approx (k n a b) (fapprox :f32 k n (fpow :f32 a b))
                        (fexp2 :f32 (fmul :f32 :rne b (flog2 :f32 a))))
      (sm89-fapprox (k n x) (fapprox :f32 k n x) x)
      (sm89-fsub (a b) (fsub :f32 :rne a b) (fadd :f32 :rne a (logxor b #x80000000)))
      (sm89-fmin (a b) (cond ((fnan-p :f32 a) b) ((fnan-p :f32 b) a) ((= (flt :f32 b a) 1) b) (t a))
                 (fminnum :f32 a b))
      (sm89-fmax (a b) (cond ((fnan-p :f32 a) b) ((fnan-p :f32 b) a) ((= (flt :f32 a b) 1) b) (t a))
                 (fmaxnum :f32 a b))
      (sm89-fmin-nan-c (a b) (if (or (fnan-p :f32 a) (fnan-p :f32 b)) (fdefault-nan :f32)
                                 (if (= (flt :f32 b a) 1) b a))
                       (fminnum-nan :f32 a b))
      (sm89-fmax-nan-c (a b) (if (or (fnan-p :f32 a) (fnan-p :f32 b)) (fdefault-nan :f32)
                                 (if (= (flt :f32 a b) 1) b a))
                       (fmaxnum-nan :f32 a b))
      (sm89-fmin-nan-s (a b) (if (if (fnan-p :f32 a) (fnan-p :f32 a) (fnan-p :f32 b)) (fdefault-nan :f32)
                                 (fminnum :f32 a b))
                       (fminnum-nan :f32 a b))
      (sm89-fmax-nan-s (a b) (if (if (fnan-p :f32 a) (fnan-p :f32 a) (fnan-p :f32 b)) (fdefault-nan :f32)
                                 (fmaxnum :f32 a b))
                       (fmaxnum-nan :f32 a b))
      (sm89-f2u-lo (a) (fcvt-to-int :f32 :rtz a -1 4294967296) (fcvt-to-int :f32 :rtz a 0 4294967295))
      (sm89-f2s-lo (a) (fcvt-to-int :f32 :rtz a -2147483649 2147483648)
                   (fcvt-to-int :f32 :rtz a -2147483648 2147483647))
      (sm89-f2i-nan (a r) (if (fnan-p :f32 a) 0 r) r)
      (sm89-pred-id (x) (if (= x 1) 1 0) x)
      (sm89-pred-not (x) (if (= x 0) 1 0) (- 1 x))
      (sm89-pred-or (x y) (if (or (= x 1) (= y 1)) 1 0) (logior y x))
      (sm89-pred-or-c (x y) (if (if (= x 1) (= x 1) (= y 1)) 1 0) (logior y x))
      (sm89-pred-nor-or (x y) (if (or (= x 1) (= y 1)) 0 1) (- 1 (logior y x)))
      (sm89-pred-nor-or-c (x y) (if (if (= x 1) (= x 1) (= y 1)) 0 1) (- 1 (logior y x)))
      (sm89-pred-nor (x y) (if (and (= x 0) (= y 0)) 1 0) (- 1 (logior y x)))
      (sm89-pred-nor-c (x y) (if (if (= x 0) (= y 0) nil) 1 0) (- 1 (logior y x)))
      (sm89-logior-ord (x y) (logior (feq :f32 x y) (funord :f32 x y)) (logior (funord :f32 x y) (feq :f32 x y)))
      (sm89-f16-wrap32 (x) (wrap 32 (fcvt :f16 :f32 :rne x)) (fcvt :f16 :f32 :rne x))
      (sm89-f16-wrap16 (x) (fcvt :f32 :f16 :rne (wrap 16 x)) (fcvt :f32 :f16 :rne (logand x #xFFFF)))
      (sm89-f16-quant (x) (fcvt :f32 :f16 :rne (fcvt :f16 :f32 :rne x))
                      (fcvt :f32 :f16 :rne (logand (fcvt :f16 :f32 :rne x) #xFFFF)))
      (sm89-fsel-pred (p a b) (if (= (if (= p 7) 1 (:flag isa.nvsass::pr isa.nvsass::p p)) 1) a b)
                      (if (= p 1) a b))
      (sm89-f64-neg (a) (fneg :f64 a) (logxor a #x8000000000000000))
      (sm89-f64-sub (a b) (fsub :f64 :rne a b) (fadd :f64 :rne a (logxor b #x8000000000000000)))
      (sm89-f64-wrap32-f32 (r a) (wrap 32 (fcvt :f32 :f64 r a)) (fcvt :f32 :f64 r a))
      (sm89-f64-wrap32-u32 (a) (wrap 32 (fcvt-to-int :f64 :rtz a 0 4294967295))
                           (fcvt-to-int :f64 :rtz a 0 4294967295))
      (sm89-f64-wrap32-i2f (r a) (wrap 32 (int-to-f :f32 r a)) (int-to-f :f32 r a))
      (sm89-f64-f2u64-nan (a r) (if (fnan-p :f64 a) 0 r) r)
      (sm89-f64-logior-ord (x y) (logior (feq :f64 x y) (funord :f64 x y))
                           (logior (funord :f64 x y) (feq :f64 x y)))
      (sm89-f64-and-ord (a b) (if (and (= (feq :f64 a b) 0) (= (funord :f64 a b) 0)) 1 0)
                        (if (or (= (funord :f64 a b) 1) (= (feq :f64 a b) 1)) 0 1)))
    "Symmetric core-vocabulary normalizations bridging CUDA/PTX/GRV float forms and SM89 FPU tiles.")

  (defun sm89-float-normalize (expr)
    "Strip nested undefined-behavior guards, evaluate float literals, and normalize FP32 forms."
    (labels ((undef-p (y) (and (consp y) (member (car y) '(undefined undefined-behavior))))
             (strip-u (x)
               (cond ((and (consp x) (eq (car x) 'if) (= (length x) 4) (undef-p (third x)))
                      (strip-u (fourth x)))
                     ((and (consp x) (eq (car x) 'if) (= (length x) 4) (undef-p (fourth x)))
                      (strip-u (third x)))
                     (t x)))
             (rew (x)
               (let ((x (if (and (consp x) (not (eq (car x) 'quote))) (mapcar #'rew x) x)))
                 (dolist (r *sm89-float-rules* x)
                   (destructuring-bind (name vars pat rep) r
                     (declare (ignore name))
                     (let ((b (unify pat x vars nil)))
                       (unless (eq b :fail)
                         (return (rew (sublis b rep))))))))))
      (canon (rew (float-literals (canon (strip-u expr)))))))

  (defun sm89-float-leaf-p (expr kind leaves)
    "True when EXPR is a valid SM89 FP32/FP64/GPR/predicate leaf of KIND."
    (let ((w (sm89-gpr-width)))
      (or (and (member kind '(:u32 :f32 :u64 :f64))
               (or (member expr leaves)
                   (and (integerp expr) (<= (- (ash 1 63)) expr) (< expr (ash 1 64))
                        (or (member kind '(:u64 :f64))
                            (and (<= (- (ash 1 (1- w))) expr) (< expr (ash 1 w)))))))
          (and (eq kind :bool)
               (or (member expr leaves) (eql expr 0) (eql expr 1))))))

  (defun sm89-derive-float-tile (insn-name assume param-specs rkind &optional pred-p)
    "Derive one SM89 FP32 tile specification directly from DEFSM89 semantics."
    (let* ((fields (mapcar #'car param-specs))
           (okinds (mapcar #'cdr param-specs))
           (params (loop for f in fields collect (intern (symbol-name f) :isel)))
           (pmap (loop for f in fields for p in params for k in okinds
                       collect (cons (if (eq k :bool) '(:flag isa.nvsass::pr isa.nvsass::p 1) (list :reg f)) p)))
           (asm (sm89-neutral-assumptions fields assume pred-p))
           (raw (sm89-derive-body insn-name asm pmap :pred pred-p))
           (body (sm89-float-normalize raw))
           (op (cons insn-name
                     (mapcar (lambda (p) (cons (intern (symbol-name (car p)) :keyword) (cdr p)))
                             assume))))
      (list :op op :rkind rkind :params params :okinds okinds :body body
            :raw raw :insn insn-name :dest (if pred-p 'isa.nvsass::pred-d 'isa.nvsass::rd)
            :fields fields :fixed assume :assume assume)))

  (defvar *sm89-float-tiles* nil)

  (defun sm89-derive-float-tiles ()
    "Derive SM89 FP32 scalar tiles from FADD, FMUL, FFMA, FMNMX, FSEL, MUFU, FRND, FSETP, F2I, I2F."
    (let ((out nil))
      (dolist (spec
               `((isa.nvsass::fadd-rr ((isa.nvsass::scale . 0) (isa.nvsass::ftz . 0) (isa.nvsass::rnd . 0) (isa.nvsass::sat . 0)
                                     (isa.nvsass::c-neg . 0) (isa.nvsass::c-abs . 0) (isa.nvsass::a-abs . 0) (isa.nvsass::a-neg . 0)
                                     (isa.nvsass::rc . 255) (isa.nvsass::b-neg . 0) (isa.nvsass::b-abs . 0))
                                    ((isa.nvsass::ra . :f32) (isa.nvsass::rb . :f32)) :f32 nil)
                 (isa.nvsass::fadd-rr ((isa.nvsass::scale . 0) (isa.nvsass::ftz . 0) (isa.nvsass::rnd . 0) (isa.nvsass::sat . 0)
                                     (isa.nvsass::c-neg . 0) (isa.nvsass::c-abs . 0) (isa.nvsass::a-abs . 0) (isa.nvsass::a-neg . 0)
                                     (isa.nvsass::rc . 255) (isa.nvsass::b-neg . 1) (isa.nvsass::b-abs . 0))
                                    ((isa.nvsass::ra . :f32) (isa.nvsass::rb . :f32)) :f32 nil)
                 (isa.nvsass::fmul-rr ((isa.nvsass::scale . 4) (isa.nvsass::ftz . 0) (isa.nvsass::rnd . 0) (isa.nvsass::sat . 0)
                                     (isa.nvsass::fmz . 0) (isa.nvsass::a-abs . 0) (isa.nvsass::a-neg . 0) (isa.nvsass::b-neg . 0) (isa.nvsass::b-abs . 0))
                                    ((isa.nvsass::ra . :f32) (isa.nvsass::rb . :f32)) :f32 nil)
                 (isa.nvsass::ffma-rr ((isa.nvsass::ftz . 0) (isa.nvsass::rnd . 0) (isa.nvsass::sat . 0) (isa.nvsass::fmz . 0)
                                     (isa.nvsass::c-neg . 0) (isa.nvsass::c-abs . 0) (isa.nvsass::a-abs . 0) (isa.nvsass::a-neg . 0)
                                     (isa.nvsass::b-neg . 0) (isa.nvsass::b-abs . 0))
                                    ((isa.nvsass::ra . :f32) (isa.nvsass::rb . :f32) (isa.nvsass::rc . :f32)) :f32 nil)
                 (isa.nvsass::fmnmx-rr ((isa.nvsass::pred-s . 7) (isa.nvsass::pred-s-not . 1) (isa.nvsass::xorsign . 0)
                                      (isa.nvsass::nan . 0) (isa.nvsass::ftz . 0) (isa.nvsass::a-abs . 0) (isa.nvsass::a-neg . 0)
                                      (isa.nvsass::b-neg . 0) (isa.nvsass::b-abs . 0))
                                     ((isa.nvsass::ra . :f32) (isa.nvsass::rb . :f32)) :f32 nil)
                 (isa.nvsass::fmnmx-rr ((isa.nvsass::pred-s . 7) (isa.nvsass::pred-s-not . 0) (isa.nvsass::xorsign . 0)
                                      (isa.nvsass::nan . 0) (isa.nvsass::ftz . 0) (isa.nvsass::a-abs . 0) (isa.nvsass::a-neg . 0)
                                      (isa.nvsass::b-neg . 0) (isa.nvsass::b-abs . 0))
                                     ((isa.nvsass::ra . :f32) (isa.nvsass::rb . :f32)) :f32 nil)
                 (isa.nvsass::fmnmx-rr ((isa.nvsass::pred-s . 7) (isa.nvsass::pred-s-not . 1) (isa.nvsass::xorsign . 0)
                                      (isa.nvsass::nan . 1) (isa.nvsass::ftz . 0) (isa.nvsass::a-abs . 0) (isa.nvsass::a-neg . 0)
                                      (isa.nvsass::b-neg . 0) (isa.nvsass::b-abs . 0))
                                     ((isa.nvsass::ra . :f32) (isa.nvsass::rb . :f32)) :f32 nil)
                 (isa.nvsass::fmnmx-rr ((isa.nvsass::pred-s . 7) (isa.nvsass::pred-s-not . 0) (isa.nvsass::xorsign . 0)
                                      (isa.nvsass::nan . 1) (isa.nvsass::ftz . 0) (isa.nvsass::a-abs . 0) (isa.nvsass::a-neg . 0)
                                      (isa.nvsass::b-neg . 0) (isa.nvsass::b-abs . 0))
                                     ((isa.nvsass::ra . :f32) (isa.nvsass::rb . :f32)) :f32 nil)
                 (isa.nvsass::fsel-rr ((isa.nvsass::b90 . 0) (isa.nvsass::f87w3 . 7) (isa.nvsass::a-abs . 0)
                                     (isa.nvsass::a-neg . 1) (isa.nvsass::b-neg . 0) (isa.nvsass::b-abs . 0) (isa.nvsass::rb . 255))
                                    ((isa.nvsass::ra . :f32)) :f32 nil)
                 (isa.nvsass::fsel-rr ((isa.nvsass::b90 . 0) (isa.nvsass::f87w3 . 7) (isa.nvsass::a-abs . 1)
                                     (isa.nvsass::a-neg . 0) (isa.nvsass::b-neg . 0) (isa.nvsass::b-abs . 0) (isa.nvsass::rb . 255))
                                    ((isa.nvsass::ra . :f32)) :f32 nil)
                 (isa.nvsass::fsel-rr ((isa.nvsass::b90 . 0) (isa.nvsass::f87w3 . 1) (isa.nvsass::a-abs . 0) (isa.nvsass::a-neg . 0)
                                     (isa.nvsass::b-neg . 0) (isa.nvsass::b-abs . 0))
                                    ((isa.nvsass::ra . :f32) (isa.nvsass::rb . :f32) (isa.nvsass::f87w3 . :bool)) :f32 nil)
                 (isa.nvsass::f2i-rr ((isa.nvsass::srcfmt . 2) (isa.nvsass::ftz . 0) (isa.nvsass::rnd . 3) (isa.nvsass::ntz . 1)
                                    (isa.nvsass::dstfmt-hi . 2) (isa.nvsass::dstfmt-lo . 0)
                                    (isa.nvsass::b-neg . 0) (isa.nvsass::b-abs . 0) (isa.nvsass::hsel . 0))
                                   ((isa.nvsass::rb . :f32)) :u32 nil)
                 (isa.nvsass::f2i-rr ((isa.nvsass::srcfmt . 2) (isa.nvsass::ftz . 0) (isa.nvsass::rnd . 3) (isa.nvsass::ntz . 1)
                                    (isa.nvsass::dstfmt-hi . 2) (isa.nvsass::dstfmt-lo . 1)
                                    (isa.nvsass::b-neg . 0) (isa.nvsass::b-abs . 0) (isa.nvsass::hsel . 0))
                                   ((isa.nvsass::rb . :f32)) :u32 nil)
                 (isa.nvsass::i2f-rr ((isa.nvsass::srcfmt-hi . 2) (isa.nvsass::srcfmt-lo . 0) (isa.nvsass::rnd . 0)
                                    (isa.nvsass::dstfmt . 2) (isa.nvsass::hsel . 0))
                                   ((isa.nvsass::rb . :u32)) :f32 nil)
                 (isa.nvsass::i2f-rr ((isa.nvsass::srcfmt-hi . 2) (isa.nvsass::srcfmt-lo . 1) (isa.nvsass::rnd . 0)
                                    (isa.nvsass::dstfmt . 2) (isa.nvsass::hsel . 0))
                                   ((isa.nvsass::rb . :u32)) :f32 nil)
                 (isa.nvsass::f2f-rr ((isa.nvsass::srcfmt . 2) (isa.nvsass::dstfmt . 1) (isa.nvsass::ftz . 0)
                                    (isa.nvsass::rnd . 0) (isa.nvsass::b-neg . 0) (isa.nvsass::b-abs . 0)
                                    (isa.nvsass::hsel . 0))
                                   ((isa.nvsass::rb . :f32)) :u32 nil)
                 (isa.nvsass::f2f-rr ((isa.nvsass::srcfmt . 1) (isa.nvsass::dstfmt . 2) (isa.nvsass::ftz . 0)
                                    (isa.nvsass::rnd . 0) (isa.nvsass::b-neg . 0) (isa.nvsass::b-abs . 0)
                                    (isa.nvsass::hsel . 0))
                                   ((isa.nvsass::rb . :u32)) :f32 nil)))
        (push (apply #'sm89-derive-float-tile spec) out))
      (dolist (mufuop '(0 1 2 3 4 5 8))
        (push (sm89-derive-float-tile
               'isa.nvsass::mufu-rr
               `((isa.nvsass::mufuop . ,mufuop) (isa.nvsass::width . 0) (isa.nvsass::b-neg . 0)
                 (isa.nvsass::b-abs . 0) (isa.nvsass::hsel . 0))
               '((isa.nvsass::rb . :f32)) :f32 nil)
              out))
      (dolist (rnd '(0 1 2 3))
        (push (sm89-derive-float-tile
               'isa.nvsass::frnd-rr
               `((isa.nvsass::fmt-hi . 2) (isa.nvsass::fmt-lo . 2) (isa.nvsass::ftz . 0)
                 (isa.nvsass::rnd . ,rnd) (isa.nvsass::b-neg . 0) (isa.nvsass::b-abs . 0) (isa.nvsass::hsel . 0))
               '((isa.nvsass::rb . :f32)) :f32 nil)
              out))
      (dolist (cmp '(1 2 3 4 5 6 7 8 9 10 11 12 13 14))
        (push (sm89-derive-float-tile
               'isa.nvsass::fsetp-rr
               `((isa.nvsass::pred-s . 7) (isa.nvsass::pred-s-not . 0) (isa.nvsass::pred-dn . 7)
                 (isa.nvsass::ftz . 0) (isa.nvsass::cmp . ,cmp) (isa.nvsass::bop . 0)
                 (isa.nvsass::a-abs . 0) (isa.nvsass::a-neg . 0) (isa.nvsass::b-neg . 0) (isa.nvsass::b-abs . 0))
               '((isa.nvsass::ra . :f32) (isa.nvsass::rb . :f32)) :bool t)
              out))
      (nreverse out)))

  (defun sm89-float-tiles ()
    "Build and cache the SM89 FP32 float/predicate tiles derived from DEFSM89."
    (or *sm89-float-tiles* (setq *sm89-float-tiles* (sm89-derive-float-tiles))))

  (define-isel-host :sm89-float
    :tiles sm89-float-tiles
    :leaf-p sm89-float-leaf-p
    :cost sm89-scalar-tile-cost
    :operand sm89-operand-value)

  (defun sm89-float-host () (isel-host :sm89-float))

  (defun sm89-match-float (def-body rkind params)
    "Match normalized FP32 core body DEF-BODY onto :sm89-float via BURS COVER -> (values cost plan status)."
    (let ((host (sm89-float-host)))
      (with-isel-host (host)
        (let ((*alternatives* #'sm89-core-alternatives))
          (multiple-value-bind (cost plan)
              (cover (explicit-conditions def-body) rkind params (make-hash-table :test 'equal))
            (if plan
                (values cost plan :matched)
                (values nil nil :unmatched)))))))

  (defparameter *sm89-grv-int-specs*
    '(("add"    :u32  (:u32 :u32)   (a b)   (wrap 32 (+ a b)))
      ("sub"    :u32  (:u32 :u32)   (a b)   (wrap 32 (- a b)))
      ("mul"    :u32  (:u32 :u32)   (a b)   (wrap 32 (* a b)))
      ("and"    :u32  (:u32 :u32)   (a b)   (logand a b))
      ("or"     :u32  (:u32 :u32)   (a b)   (logior a b))
      ("xor"    :u32  (:u32 :u32)   (a b)   (logxor a b))
      ("not"    :u32  (:u32)        (a)     (wrap 32 (lognot a)))
      ("shl"    :u32  (:u32 :u32)   (a b)   (if (>= b 32) (undefined-behavior) (wrap 32 (ash a b))))
      ("shr"    :u32  (:u32 :u32)   (a b)   (if (>= b 32) (undefined-behavior) (ash a (- b))))
      ("asr"    :u32  (:u32 :u32)   (a b)   (if (>= b 32) (undefined-behavior) (wrap 32 (ash (sext 32 a) (- b)))))
      ("eq"     :bool (:u32 :u32)   (a b)   (b2i (= a b)))
      ("ne"     :bool (:u32 :u32)   (a b)   (b2i (/= a b)))
      ("ult"    :bool (:u32 :u32)   (a b)   (b2i (< a b)))
      ("ule"    :bool (:u32 :u32)   (a b)   (b2i (<= a b)))
      ("slt"    :bool (:u32 :u32)   (a b)   (b2i (< (sext 32 a) (sext 32 b))))
      ("sle"    :bool (:u32 :u32)   (a b)   (b2i (<= (sext 32 a) (sext 32 b))))
      ("popcnt" :u32  (:u32)        (a)     (logcount a))
      ("clz"    :u32  (:u32)        (a)     (- 32 (integer-length a)))
      ("select" :u32  (:bool :u32 :u32) (c a b) (if (= c 1) a b))
      ("band"   :bool (:bool :bool) (a b)   (logand a b))
      ("bor"    :bool (:bool :bool) (a b)   (logior a b))
      ("bxor"   :bool (:bool :bool) (a b)   (logxor a b))
      ("bnot"   :bool (:bool)       (a)     (logxor a 1)))
    "Core-vocabulary specs of grv.lisp's 23 non-div/rem 32-bit integer/bool kinds.")

  (defparameter *sm89-grv-float-specs*
    '(("fadd"     :f32  (a b)   (fadd :f32 :rne a b))
      ("fsub"     :f32  (a b)   (fsub :f32 :rne a b))
      ("fmul"     :f32  (a b)   (fmul :f32 :rne a b))
      ("fmad"     :f32  (a b c) (fadd :f32 :rne (fmul :f32 :rne a b) c))
      ("ffma"     :f32  (a b c) (ffma :f32 :rne a b c))
      ("fsqrt"    :f32  (a)     (fapprox :f32 0 1 (fsqrt :f32 :rne a)))
      ("fmin"     :f32  (a b)   (fminnum :f32 a b))
      ("fmax"     :f32  (a b)   (fmaxnum :f32 a b))
      ("fmin2"    :f32  (a b)   (if (= (flt :f32 b a) 1) b a))
      ("fmax2"    :f32  (a b)   (if (= (flt :f32 a b) 1) b a))
      ("frcp"     :f32  (a)     (fapprox :f32 20 1 (fdiv :f32 :rne #x3F800000 a)))
      ("frsq"     :f32  (a)     (fapprox :f32 20 1 (fdiv :f32 :rne #x3F800000 (fsqrt :f32 :rne a))))
      ("fex2"     :f32  (a)     (fapprox :f32 2 1 (fexp2 :f32 a)))
      ("flg2"     :f32  (a)     (fapprox :f32 2 1 (flog2 :f32 a)))
      ("ffloor"   :f32  (a)     (fround-int :f32 :rdn a))
      ("ftrunc"   :f32  (a)     (fround-int :f32 :rtz a))
      ("ffract"   :f32  (a)     (fsub :f32 :rne a (fround-int :f32 :rdn a)))
      ("fround"   :f32  (a)     (fround-int :f32 :rne a))
      ("flt"      :bool (a b)   (flt :f32 a b))
      ("fle"      :bool (a b)   (fle :f32 a b))
      ("feq"      :bool (a b)   (feq :f32 a b))
      ("fne"      :bool (a b)   (if (or (= (funord :f32 a b) 1) (= (feq :f32 a b) 1)) 0 1))
      ("f2i"      :u32  (a)     (wrap 32 (fcvt-to-int :f32 :rtz a -2147483648 2147483647)))
      ("f2u"      :u32  (a)     (fcvt-to-int :f32 :rtz a 0 4294967295))
      ("i2f"      :f32  (a)     (int-to-f :f32 :rne (sext 32 a)))
      ("u2f"      :f32  (a)     (int-to-f :f32 :rne a))
      ("f2h"      :u32  (a)     (fcvt :f16 :f32 :rne a))
      ("h2f"      :f32  (a)     (fcvt :f32 :f16 :rne (logand a #xFFFF)))
      ("fquant16" :f32  (a)     (fcvt :f32 :f16 :rne (fcvt :f16 :f32 :rne a))))
    "Core-vocabulary specs of grv.lisp's 32-bit FP32/FP16 kinds aligned with :sm89-float. fsin and fcos have none:
MUFU takes turns, and radians over 2 pi round, so no tile proves them (grvnv.lisp lowers them).")

  (defun sm89-grv-coverage ()
    "Verify :sm89 / :sm89-float coverage of grv base integer/bool/float kinds -> (values ok total results)."
    (let ((results nil)
          (host (isel-host :sm89)))
      (dolist (spec *sm89-grv-int-specs*)
        (destructuring-bind (name rk oks params body) spec
          (multiple-value-bind (def assume) (sm89-strip-undef (canon body))
            (multiple-value-bind (cost plan status)
                (sm89-match-scalar def rk params oks assume host :skip-cegis (eq rk :bool))
              (push (list name :int cost plan status) results)))))
      (dolist (spec *sm89-grv-float-specs*)
        (destructuring-bind (name rk params body) spec
          (multiple-value-bind (cost plan status)
              (sm89-match-float (sm89-float-normalize body) rk params)
            (push (list name :float cost plan status) results))))
      (let* ((res (nreverse results))
             (ok (count-if (lambda (r) (member (fifth r) '(:proved :matched))) res)))
        (values ok (length res) res))))

  ;; ---- SM89 FP64 / wide float & conversion tiles (:sm89-f64 host, derived from DEFSM89) ----

  (defun sm89-derive-f64-tile (insn-name assume param-specs rkind &key pred-p wide-dst)
    "Derive one SM89 FP64 or wide-conversion tile specification directly from DEFSM89 semantics."
    (let* ((fields (mapcar #'car param-specs))
           (okinds (mapcar #'cdr param-specs))
           (params (loop for f in fields collect (intern (symbol-name f) :isel)))
           (reg-asm (append (and (not pred-p) '((isa.nvsass::rd . 2)))
                            (loop for f in fields for k in okinds for r from 4 by 2
                                  when (not (eq k :bool))
                                    collect (cons f r))))
           (asm (append reg-asm (sm89-neutral-assumptions fields assume pred-p)))
           (insn (sm89-find-insn insn-name))
           (ws (guest-writes insn asm))
           (raw-expr
             (cond
               (pred-p
                (let ((w (find-if (lambda (w)
                                    (equal (car w) '(:place (:flag isa.nvsass::pr isa.nvsass::p isa.nvsass::pred-d))))
                                  ws)))
                  (unless w (error "sm89-derive-f64-tile: no pred write for ~S" insn-name))
                  (sm89-simplify-pred-expr (sublis asm (cdr w) :test #'equal) t)))
               (wide-dst
                (let* ((wlo (find-if (lambda (w) (equal (car w) '(:reg isa.nvsass::rd))) ws))
                       (whi (find-if (lambda (w) (equal (car w) '(:reg (wrap 8 (+ isa.nvsass::rd 1))))) ws))
                       (lo (and wlo (sublis asm (cdr wlo) :test #'equal)))
                       (hi (and whi (sublis asm (cdr whi) :test #'equal))))
                  (unless (and lo hi) (error "sm89-derive-f64-tile: no wide reg writes for ~S" insn-name))
                  (if (and (consp lo) (eq (car lo) 'wrap) (eql (second lo) 32)
                           (equal hi (list 'bit-field (third lo) 32 32)))
                      (third lo)
                      (list 'logior (list 'wrap 32 lo) (list 'ash hi 32)))))
               (t
                (let ((w (find-if (lambda (w) (equal (car w) '(:reg isa.nvsass::rd))) ws)))
                  (unless w (error "sm89-derive-f64-tile: no rd write for ~S" insn-name))
                  (sublis asm (cdr w) :test #'equal)))))
           (pmap (loop for f in fields for k in okinds for p in params for r from 4 by 2
                       append (cond
                                ((eq k :bool)
                                 (list (cons `(:flag isa.nvsass::pr isa.nvsass::p ,f) p)))
                                ((member k '(:f64 :u64))
                                 (list (cons `(logior (:reg ,r) (ash (:reg ,(1+ r)) 32)) p)
                                       (cons `(logior (:reg ,r) (ash (:reg (wrap 8 (+ ,r 1))) 32)) p)
                                       (cons `(logior (logand (:reg ,r) #xFFFFFFFF)
                                                      (ash (:reg ,(1+ r)) 32)) p)
                                       (cons `(logior (logand (:reg ,r) #xFFFFFFFF)
                                                      (ash (:reg (wrap 8 (+ ,r 1))) 32)) p)
                                       (cons `(logior (:reg ,f) (ash (:reg (wrap 8 (+ ,f 1))) 32)) p)))
                                (t
                                 (list (cons `(:reg ,r) p)
                                       (cons `(:reg ,f) p))))))
           (body (sm89-float-normalize (sublis pmap raw-expr :test #'equal)))
           (op (cons insn-name
                     (mapcar (lambda (p) (cons (intern (symbol-name (car p)) :keyword) (cdr p)))
                             assume))))
      (list :op op :rkind rkind :params params :okinds okinds :body body
            :raw raw-expr :insn insn-name :dest (if pred-p 'isa.nvsass::pred-d 'isa.nvsass::rd)
            :fields fields :fixed assume :assume assume)))

  (defvar *sm89-f64-tiles* nil)

  (defun sm89-derive-f64-tiles ()
    "Derive SM89 FP64 and 64-bit conversion tiles from DADD, DMUL, DFMA, DSETP, F2F64, F2I, F2I64, I2F, I2F64, FRND64."
    (let ((out nil))
      (dolist (spec
               `((isa.nvsass::dadd-rr ((isa.nvsass::rnd . 0) (isa.nvsass::a-abs . 0) (isa.nvsass::a-neg . 0)
                                     (isa.nvsass::c-abs . 0) (isa.nvsass::c-neg . 0))
                                    ((isa.nvsass::ra . :f64) (isa.nvsass::rc . :f64)) :f64 :wide-dst t)
                 (isa.nvsass::dadd-rr ((isa.nvsass::rnd . 0) (isa.nvsass::a-abs . 0) (isa.nvsass::a-neg . 0)
                                     (isa.nvsass::c-abs . 0) (isa.nvsass::c-neg . 1))
                                    ((isa.nvsass::ra . :f64) (isa.nvsass::rc . :f64)) :f64 :wide-dst t)
                 (isa.nvsass::dmul-rr ((isa.nvsass::rnd . 0) (isa.nvsass::a-abs . 0) (isa.nvsass::a-neg . 0)
                                     (isa.nvsass::b-abs . 0) (isa.nvsass::b-neg . 0))
                                    ((isa.nvsass::ra . :f64) (isa.nvsass::rb . :f64)) :f64 :wide-dst t)
                 (isa.nvsass::dfma-rr ((isa.nvsass::rnd . 0) (isa.nvsass::a-abs . 0) (isa.nvsass::a-neg . 0)
                                     (isa.nvsass::b-abs . 0) (isa.nvsass::b-neg . 0)
                                     (isa.nvsass::c-abs . 0) (isa.nvsass::c-neg . 0))
                                    ((isa.nvsass::ra . :f64) (isa.nvsass::rb . :f64) (isa.nvsass::rc . :f64)) :f64 :wide-dst t)
                 (isa.nvsass::f2f64-rr ((isa.nvsass::srcfmt . 2) (isa.nvsass::dstfmt . 3) (isa.nvsass::ftz . 0)
                                      (isa.nvsass::rnd . 0) (isa.nvsass::b-abs . 0) (isa.nvsass::b-neg . 0)
                                      (isa.nvsass::hsel . 0))
                                     ((isa.nvsass::rb . :f32)) :f64 :wide-dst t)
                 (isa.nvsass::f2f64-rr ((isa.nvsass::srcfmt . 3) (isa.nvsass::dstfmt . 2) (isa.nvsass::ftz . 0)
                                      (isa.nvsass::rnd . 0) (isa.nvsass::b-abs . 0) (isa.nvsass::b-neg . 0)
                                      (isa.nvsass::hsel . 0))
                                     ((isa.nvsass::rb . :f64)) :f32)
                 (isa.nvsass::f2i64-rr ((isa.nvsass::srcfmt . 3) (isa.nvsass::ftz . 0) (isa.nvsass::rnd . 3)
                                      (isa.nvsass::ntz . 1) (isa.nvsass::dstfmt-hi . 2) (isa.nvsass::dstfmt-lo . 0)
                                      (isa.nvsass::b-abs . 0) (isa.nvsass::b-neg . 0) (isa.nvsass::hsel . 0))
                                     ((isa.nvsass::rb . :f64)) :u32)
                 (isa.nvsass::f2i64-rr ((isa.nvsass::srcfmt . 3) (isa.nvsass::ftz . 0) (isa.nvsass::rnd . 3)
                                      (isa.nvsass::ntz . 1) (isa.nvsass::dstfmt-hi . 2) (isa.nvsass::dstfmt-lo . 1)
                                      (isa.nvsass::b-abs . 0) (isa.nvsass::b-neg . 0) (isa.nvsass::hsel . 0))
                                     ((isa.nvsass::rb . :f64)) :u32)
                 (isa.nvsass::f2i64-rr ((isa.nvsass::srcfmt . 2) (isa.nvsass::ftz . 0) (isa.nvsass::rnd . 3)
                                      (isa.nvsass::ntz . 0) (isa.nvsass::dstfmt-hi . 3) (isa.nvsass::dstfmt-lo . 0)
                                      (isa.nvsass::b-abs . 0) (isa.nvsass::b-neg . 0) (isa.nvsass::hsel . 0))
                                     ((isa.nvsass::rb . :f32)) :u64 :wide-dst t)
                 (isa.nvsass::f2i64-rr ((isa.nvsass::srcfmt . 2) (isa.nvsass::ftz . 0) (isa.nvsass::rnd . 3)
                                      (isa.nvsass::ntz . 0) (isa.nvsass::dstfmt-hi . 3) (isa.nvsass::dstfmt-lo . 1)
                                      (isa.nvsass::b-abs . 0) (isa.nvsass::b-neg . 0) (isa.nvsass::hsel . 0))
                                     ((isa.nvsass::rb . :f32)) :u64 :wide-dst t)
                 (isa.nvsass::f2i64-rr ((isa.nvsass::srcfmt . 3) (isa.nvsass::ftz . 0) (isa.nvsass::rnd . 3)
                                      (isa.nvsass::ntz . 0) (isa.nvsass::dstfmt-hi . 3) (isa.nvsass::dstfmt-lo . 0)
                                      (isa.nvsass::b-abs . 0) (isa.nvsass::b-neg . 0) (isa.nvsass::hsel . 0))
                                     ((isa.nvsass::rb . :f64)) :u64 :wide-dst t)
                 (isa.nvsass::f2i64-rr ((isa.nvsass::srcfmt . 3) (isa.nvsass::ftz . 0) (isa.nvsass::rnd . 3)
                                      (isa.nvsass::ntz . 0) (isa.nvsass::dstfmt-hi . 3) (isa.nvsass::dstfmt-lo . 1)
                                      (isa.nvsass::b-abs . 0) (isa.nvsass::b-neg . 0) (isa.nvsass::hsel . 0))
                                     ((isa.nvsass::rb . :f64)) :u64 :wide-dst t)
                 (isa.nvsass::i2f64-rr ((isa.nvsass::srcfmt-hi . 3) (isa.nvsass::srcfmt-lo . 0) (isa.nvsass::rnd . 0)
                                      (isa.nvsass::dstfmt . 2) (isa.nvsass::hsel . 0))
                                     ((isa.nvsass::rb . :u64)) :f32)
                 (isa.nvsass::i2f64-rr ((isa.nvsass::srcfmt-hi . 3) (isa.nvsass::srcfmt-lo . 1) (isa.nvsass::rnd . 0)
                                      (isa.nvsass::dstfmt . 2) (isa.nvsass::hsel . 0))
                                     ((isa.nvsass::rb . :u64)) :f32)
                 (isa.nvsass::i2f64-rr ((isa.nvsass::srcfmt-hi . 2) (isa.nvsass::srcfmt-lo . 0) (isa.nvsass::rnd . 0)
                                      (isa.nvsass::dstfmt . 3) (isa.nvsass::hsel . 0))
                                     ((isa.nvsass::rb . :u32)) :f64 :wide-dst t)
                 (isa.nvsass::i2f64-rr ((isa.nvsass::srcfmt-hi . 2) (isa.nvsass::srcfmt-lo . 1) (isa.nvsass::rnd . 0)
                                      (isa.nvsass::dstfmt . 3) (isa.nvsass::hsel . 0))
                                     ((isa.nvsass::rb . :u32)) :f64 :wide-dst t)
                 (isa.nvsass::i2f64-rr ((isa.nvsass::srcfmt-hi . 3) (isa.nvsass::srcfmt-lo . 0) (isa.nvsass::rnd . 0)
                                      (isa.nvsass::dstfmt . 3) (isa.nvsass::hsel . 0))
                                     ((isa.nvsass::rb . :u64)) :f64 :wide-dst t)
                 (isa.nvsass::i2f64-rr ((isa.nvsass::srcfmt-hi . 3) (isa.nvsass::srcfmt-lo . 1) (isa.nvsass::rnd . 0)
                                      (isa.nvsass::dstfmt . 3) (isa.nvsass::hsel . 0))
                                     ((isa.nvsass::rb . :u64)) :f64 :wide-dst t)))
        (push (apply #'sm89-derive-f64-tile spec) out))
      (dolist (rnd '(0 1 3))
        (push (sm89-derive-f64-tile
               'isa.nvsass::frnd64-rr
               `((isa.nvsass::fmt-hi . 3) (isa.nvsass::fmt-lo . 3) (isa.nvsass::ftz . 0)
                 (isa.nvsass::rnd . ,rnd) (isa.nvsass::b-abs . 0) (isa.nvsass::b-neg . 0))
               '((isa.nvsass::rb . :f64)) :f64 :wide-dst t)
              out))
      (dolist (cmp '(1 2 3 5))
        (push (sm89-derive-f64-tile
               'isa.nvsass::dsetp-rr
               `((isa.nvsass::pred-s . 7) (isa.nvsass::pred-s-not . 0) (isa.nvsass::pred-dn . 7)
                 (isa.nvsass::cmp . ,cmp) (isa.nvsass::bop . 0)
                 (isa.nvsass::a-abs . 0) (isa.nvsass::a-neg . 0) (isa.nvsass::c-abs . 0) (isa.nvsass::c-neg . 0))
               '((isa.nvsass::ra . :f64) (isa.nvsass::rb . :f64)) :bool :pred-p t)
              out))
      (nreverse out)))

  (defun sm89-f64-tiles ()
    "Build and cache the SM89 FP64 and 64-bit conversion tiles derived from DEFSM89."
    (or *sm89-f64-tiles* (setq *sm89-f64-tiles* (sm89-derive-f64-tiles))))

  (define-isel-host :sm89-f64
    :tiles sm89-f64-tiles
    :leaf-p sm89-float-leaf-p
    :cost sm89-scalar-tile-cost
    :operand sm89-operand-value)

  (defun sm89-f64-host () (isel-host :sm89-f64))

  (defun sm89-grv-tiles ()
    "Combined SM89 scalar, FP32, and FP64 tiles with float kinds mapped to u32/u64 for grvrules.lisp."
    (flet ((bits (k) (cond ((eq k :f32) :u32) ((eq k :f64) :u64) (t k))))
      (loop for tl in (append (sm89-scalar-tiles) (sm89-float-tiles) (sm89-f64-tiles))
            unless (and (consp (getf tl :op)) (eql (cdr (assoc :nan (rest (getf tl :op)))) 1))
              collect (append (list :op (getf tl :op) :rkind (bits (getf tl :rkind))
                                    :okinds (mapcar #'bits (getf tl :okinds)))
                              (when (or (mentions-p (getf tl :body) '(fapprox))
                                        (and (consp (getf tl :op)) (eq (first (getf tl :op)) 'isa.nvsass::mufu-rr)))
                                (list :approx t))
                              (loop for (k v) on tl by #'cddr unless (member k '(:op :rkind :okinds)) append (list k v))))))

  (defun sm89-match-f64 (def-body rkind params)
    "Match normalized FP64/wide core body DEF-BODY onto :sm89-f64 via BURS COVER -> (values cost plan status)."
    (let ((host (sm89-f64-host)))
      (with-isel-host (host)
        (let ((*alternatives* #'sm89-core-alternatives))
          (multiple-value-bind (cost plan)
              (cover (explicit-conditions def-body) rkind params (make-hash-table :test 'equal))
            (if plan
                (values cost plan :matched)
                (values nil nil :unmatched)))))))

  (defparameter *sm89-grv-f64-specs*
    `(("fdiv"     :f32  (a b)   (fapprox :f32 21 1 (fdiv :f32 :rne a b)) :f32)
      ("fpow"     :f32  (a b)   (fapprox :f32 4 1 (fpow :f32 a b)) :f32)
      ("fadd64"   :f64  (a b)   (fadd :f64 :rne a b) :f64)
      ("fsub64"   :f64  (a b)   (fsub :f64 :rne a b) :f64)
      ("fmul64"   :f64  (a b)   (fmul :f64 :rne a b) :f64)
      ("ffma64"   :f64  (a b c) (ffma :f64 :rne a b c) :f64)
      ("ffloor64" :f64  (a)     (fround-int :f64 :rdn a) :f64)
      ("ftrunc64" :f64  (a)     (fround-int :f64 :rtz a) :f64)
      ("fround64" :f64  (a)     (fround-int :f64 :rne a) :f64)
      ("flt64"    :bool (a b)   (flt :f64 a b) :f64)
      ("fle64"    :bool (a b)   (fle :f64 a b) :f64)
      ("feq64"    :bool (a b)   (feq :f64 a b) :f64)
      ("fne64"    :bool (a b)   (if (or (= (funord :f64 a b) 1) (= (feq :f64 a b) 1)) 0 1) :f64)
      ("f2d"      :f64  (a)     (fcvt :f64 :f32 :rne a) :f64)
      ("d2f"      :f32  (a)     (fcvt :f32 :f64 :rne a) :f64)
      ("i2d"      :f64  (a)     (int-to-f :f64 :rne (sext 32 a)) :f64)
      ("u2d"      :f64  (a)     (int-to-f :f64 :rne a) :f64)
      ("d2i"      :u32  (a)     (wrap 32 (fcvt-to-int :f64 :rtz a -2147483648 2147483647)) :f64)
      ("d2u"      :u32  (a)     (fcvt-to-int :f64 :rtz a 0 4294967295) :f64)
      ("i64-to-d" :f64  (a)     (int-to-f :f64 :rne (sext 64 a)) :f64)
      ("u64-to-d" :f64  (a)     (int-to-f :f64 :rne a) :f64)
      ("d2i64"    :u64  (a)     (fcvt-to-int :f64 :rtz a ,(- (ash 1 63)) ,(1- (ash 1 63))) :f64)
      ("d2u64"    :u64  (a)     (fcvt-to-int :f64 :rtz a 0 ,(1- (ash 1 64))) :f64)
      ("i64-to-f" :f32  (a)     (int-to-f :f32 :rne (sext 64 a)) :f64)
      ("u64-to-f" :f32  (a)     (int-to-f :f32 :rne a) :f64)
      ("f2i64"    :u64  (a)     (fcvt-to-int :f32 :rtz a ,(- (ash 1 63)) ,(1- (ash 1 63))) :f64)
      ("f2u64"    :u64  (a)     (fcvt-to-int :f32 :rtz a 0 ,(1- (ash 1 64))) :f64))
    "Extended GRV specs: unsafe FP32 approx (fdiv, fpow) plus 25 FP64 and 64-bit conversion kinds.")

  (defun sm89-grv-ext-coverage ()
    "Verify :sm89-float / :sm89-f64 coverage of extended grv FP32-approx and FP64/wide kinds -> (values ok total results)."
    (let ((results nil))
      (dolist (spec *sm89-grv-f64-specs*)
        (destructuring-bind (name rk params body mode) spec
          (multiple-value-bind (cost plan status)
              (if (eq mode :f32)
                  (sm89-match-float (sm89-float-normalize body) rk params)
                  (sm89-match-f64 (sm89-float-normalize body) rk params))
            (push (list name mode cost plan status) results))))
      (let* ((res (nreverse results))
             (ok (count-if (lambda (r) (member (fifth r) '(:proved :matched))) res)))
        (values ok (length res) res))))

  (defun sm89-tree-has-p (tree item)
    (or (equal tree item)
        (and (consp tree)
             (or (sm89-tree-has-p (car tree) item) (sm89-tree-has-p (cdr tree) item)))))

  (defun sm89-finite-f32-assumes (insn body)
    "Finite exponent guards for FP32 ops (avoids prove.lisp NaN-payload free relaxation)."
    (when (and (not (sm89-tree-has-p body :f16))
               (some (lambda (s) (sm89-tree-has-p body s)) '(core::fadd core::fmul core::ffma)))
      (let ((checks nil)
            (cbufs nil))
        (dolist (f '(isa.nvsass::ra isa.nvsass::rb isa.nvsass::rc))
          (when (sm89-tree-has-p body `(:reg ,f))
            (push `(< (bit-field (:reg ,f) 23 8) 255) checks)))
        (when (assoc 'isa.nvsass::imm (insn-fields insn))
          (push `(< (bit-field isa.nvsass::imm 23 8) 255) checks))
        (labels ((collect-cbuf (x)
                   (when (consp x)
                     (if (and (eq (car x) 'aref) (eq (second x) 'isa.nvsass::*sm89-cb*))
                         (pushnew x cbufs :test #'equal)
                         (progn (collect-cbuf (car x)) (collect-cbuf (cdr x)))))))
          (collect-cbuf body))
        (dolist (cb (nreverse cbufs))
          (push `(< (bit-field ,cb 23 8) 255) checks))
        (nreverse checks))))

  (defun sm89-pair-assume (insn traps gwrite)
    "the assumption of an SM89 -> SM89 covering's proof (PROVE-INSN-PAIR's ASSUME-FN): no trap condition
     holds, and the f32 operands SM89-FINITE-F32-ASSUMES names are finite"
    (let ((conds (append (mapcar (lambda (tr) `(= ,tr 0)) traps)
                         (sm89-finite-f32-assumes insn gwrite))))
      (and conds (if (cdr conds) (cons 'and conds) (car conds)))))

  (defun sm89-pair-tilings (&optional (host (sm89-insn-host)))
    "-> (values tilings rows): the SM89 -> SM89 identity pair's coverings on HOST (INSN-PAIR-TILINGS; an
     instruction whose covering is a leaf left out), each accepted only when its proof is not refuted
     (PROVE-GATE-TILINGS under SM89-PAIR-ASSUME); ROWS the proofs"
    (flet ((tilings (h &optional names)
             (remove-if (lambda (x) (and (second x) (consp (third x)) (eq (car (third x)) :leaf)))
                        (insn-pair-tilings 'isa.nvsass::sm89 h :names names))))
      (prove-gate-tilings 'isa.nvsass::sm89 host (tilings host)
                          :assume-fn #'sm89-pair-assume
                          :recover (lambda (names h) (tilings h names)))))

  (defun verify-sm89-scalar-tiles (&optional (samples 20))
    "Verify every SM89 scalar tile by encoding to a 128-bit word and running SM89-LANE-STEP."
    (let ((tiles (sm89-scalar-tiles))
          (passed 0) (total (length *sm89-scalar-tile-specs*)) (seed 987654321))
      (flet ((next-u32 ()
               (setq seed (ldb (byte 32 0) (+ (* seed 1664525) 1013904223)))))
        (loop for spec in *sm89-scalar-tile-specs*
              for tile in tiles
              do (let* ((insn-name (getf spec :insn))
                        (params (getf spec :params))
                        (okinds (getf spec :okinds))
                        (pred-out (eq (getf spec :rkind) :bool))
                        (rd (if pred-out 7 10))
                        (ra 1) (rb 2) (rc 3)
                        (pred-d (if pred-out 1 7)) (pred-a 2) (pred-b 3) (pred-s 1)
                        (insn-fields (mapcar #'car
                                             (core::insn-fields
                                              (find insn-name (core::isa-insns (core:find-isa 'isa.nvsass::sm89))
                                                    :key #'core::insn-name))))
                        (fields (loop for p in *sm89-neutral-fields*
                                      when (member (car p) insn-fields) collect (cons (car p) (cdr p)))))
                   (flet ((set-f (k v &optional only-if-absent)
                            (let ((c (assoc k fields)))
                              (unless (and only-if-absent c)
                                (if c (setf (cdr c) v) (push (cons k v) fields))))))
                     (dolist (p (getf spec :assume)) (set-f (car p) (cdr p)))
                     (when (member 'isa.nvsass::rd insn-fields) (set-f 'isa.nvsass::rd rd))
                     (when (and pred-out (member 'isa.nvsass::pred-d insn-fields)) (set-f 'isa.nvsass::pred-d pred-d))
                     (dolist (pair (list (cons 'isa.nvsass::ra ra) (cons 'isa.nvsass::rb rb) (cons 'isa.nvsass::rc rc)))
                       (when (and (member (car pair) insn-fields)
                                  (not (assoc (car pair) (getf spec :assume))))
                         (set-f (car pair) (cdr pair))))
                     (when (eq insn-name 'isa.nvsass::sel-rr) (set-f 'isa.nvsass::pred-s pred-s))
                     (when (eq insn-name 'isa.nvsass::plop3)
                       (set-f 'isa.nvsass::pred-a pred-a)
                       (unless (assoc 'isa.nvsass::pred-b (getf spec :assume))
                         (set-f 'isa.nvsass::pred-b pred-b))))
                   (let* ((kw-args (loop for (k . v) in fields append (list (intern (symbol-name k) :keyword) v)))
                          (word (apply #'isa.nvsass:sm89-encode-word insn-name kw-args))
                          (ok t))
                     (dotimes (s samples)
                       (declare (ignore s))
                       (let* ((cpu (isa.nvsass:make-sm89 :lane 0))
                              (vals (mapcar (lambda (k) (if (eq k :bool) (logand (next-u32) 1) (next-u32))) okinds))
                              (env (mapcar #'cons params vals)))
                         (loop for p in params for v in vals do
                           (cond ((eq p 'a) (setf (aref (isa.nvsass:sm89-r cpu) ra) v))
                                 ((eq p 'b) (setf (aref (isa.nvsass:sm89-r cpu) rb) v))
                                 ((eq p 'c) (setf (aref (isa.nvsass:sm89-r cpu) rc) v))
                                 ((eq p 'ps) (setf (isa.nvsass:sm89-pr cpu) (dpb v (byte 1 pred-s) (isa.nvsass:sm89-pr cpu))))
                                 ((eq p 'pa) (setf (isa.nvsass:sm89-pr cpu) (dpb v (byte 1 pred-a) (isa.nvsass:sm89-pr cpu))))
                                 ((eq p 'pb) (setf (isa.nvsass:sm89-pr cpu) (dpb v (byte 1 pred-b) (isa.nvsass:sm89-pr cpu))))))
                         (when (and (eq insn-name 'isa.nvsass::shf-rr)
                                    (eql (cdr (assoc 'isa.nvsass::ra (getf spec :assume))) 255))
                           (setf (aref (isa.nvsass:sm89-r cpu) rc) (cdr (assoc 'a env))))
                         (isa.nvsass:sm89-lane-step cpu word #x1000)
                         (let* ((got (if pred-out
                                         (ldb (byte 1 pred-d) (isa.nvsass:sm89-pr cpu))
                                         (aref (isa.nvsass:sm89-r cpu) rd)))
                                (want-raw (eval (sublis env (getf tile :body))))
                                (want (ldb (byte (if pred-out 1 32) 0) want-raw)))
                           (unless (eql got want)
                             (setq ok nil)
                             (format t "FAIL scalar tile ~S: got ~S want ~S env=~S~%" (getf spec :op) got want env)
                             (return)))))
                     (when ok (incf passed))))))
      (values passed total)))

  (defun prove-sm89-scalar-tiles ()
    "SAT-prove every derived SM89-CORE-ALTERNATIVES rewrite of an SM89 scalar tile against its DEFSM89 body."
    (let ((rows nil))
      (dolist (tile (sm89-scalar-tiles) (nreverse rows))
        (let* ((op (getf tile :op))
               (body (getf tile :body))
               (rkind (getf tile :rkind))
               (w (sm89-kind-width rkind))
               (env (loop for p in (getf tile :params) for k in (getf tile :okinds) for i from 0
                          collect (cons p `(wrap ,(sm89-kind-width k) (:reg ,i)))))
               (alts (remove-duplicates
                      (remove body (append (sm89-core-alternatives body rkind)
                                           (sm89-core-alternatives (explicit-conditions body) rkind))
                              :test #'equal)
                      :test #'equal)))
          (dolist (alt alts)
            (push (list op (prove-same `(wrap ,w ,(sublis env alt)) `(wrap ,w ,(sublis env body)) :reg-width 32) 0)
                  rows))))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun sm89-op-lambda (op rkind okinds)
    "SM89 scalar tile OP as a lambda in core's vocabulary, as a guest of grv (grvop.lisp)."
    (declare (ignore rkind okinds))
    (let ((tl (sm89-tile-of op))) (and tl `(lambda ,(getf tl :params) ,(getf tl :body)))))

  (defparameter *sm89-grv-rewrites*
    '((sm89-add3 (a b c) (wrap 32 (+ a b c)) (wrap 32 (+ (wrap 32 (+ a b)) c)))
      (sm89-umin (a b) (min a b) (if (= (b2i (< a b)) 1) a b))
      (sm89-umax (a b) (max a b) (if (= (b2i (< a b)) 1) b a))
      (sm89-smin (a b) (wrap 32 (min (sext 32 a) (sext 32 b))) (if (= (b2i (< (sext 32 a) (sext 32 b))) 1) a b))
      (sm89-smax (a b) (wrap 32 (max (sext 32 a) (sext 32 b))) (if (= (b2i (< (sext 32 a) (sext 32 b))) 1) b a))
      (sm89-bit-at-31 (a) (bit-at a 31) (b2i (< (sext 32 a) 0)))
      (sm89-neg (a) (wrap 32 (- a)) (wrap 32 (- 0 a)))
      (sm89-sgxt-u (a b) (wrap (min b 32) a) (bit-field a 0 (min b 32)))
      (sm89-sgxt-s (a b)
       (if (= (b2i (if (= (b2i (> (min b 32) 0)) 1) (= (bit-at (wrap (min b 32) a) (- (min b 32) 1)) 1) nil)) 1)
           (wrap 32 (logior (wrap (min b 32) a) (ash #xFFFFFFFF (min b 32)))) (wrap (min b 32) a))
       (if (= (b2i (= (min b 32) 0)) 1) 0
           (wrap 32 (- (logxor (bit-field a 0 (min b 32)) (wrap 32 (ash 1 (logand (wrap 32 (- (min b 32) 1)) 31))))
                       (wrap 32 (ash 1 (logand (wrap 32 (- (min b 32) 1)) 31)))))))
      (sm89-shl (a b) (if (= (b2i (= (min b 32) 64)) 1) 0 (wrap 32 (ash a (min b 32))))
                (if (= (b2i (< b 32)) 1) (wrap 32 (ash a (logand b 31))) 0))
      (sm89-shru (a b) (bit-field (if (= (b2i (= (min b 32) 64)) 1) 0 (ash (ash a 32) (- (min b 32)))) 32 32)
                 (if (= (b2i (< b 32)) 1) (ash a (- (logand b 31))) 0))
      (sm89-shrs (a b)
       (bit-field (if (= (b2i (= (min b 64) 64)) 1) (if (= (bit-at a 31) 1) #xFFFFFFFFFFFFFFFF 0)
                      (wrap 64 (ash (sext 64 (ash a 32)) (- (min b 64))))) 32 32)
       (if (= (b2i (< b 32)) 1) (wrap 32 (ash (sext 32 a) (- (logand b 31))))
           (if (= (b2i (< (sext 32 a) 0)) 1) #xFFFFFFFF 0))))
    "Rewrite hints for lifting SM89 scalar DEFINSN forms onto grv kinds (every resulting plan is proved by SAT)."))

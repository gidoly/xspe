;;;; seeds.lisp - a guest's seeds derived from its description: the fields of a mode register its FP rules read.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A seed (front.lisp: SLOT POS WIDTH VALUE) is a field of a state slot that a pair plans at one value: the
;;;; instruction reads the field, the plan has it folded, and the recompiled code tests it, running the
;;;; interpreter where it differs (src/rec/gen.lisp, SEEDED-EMIT). A pair file used to name its seeds (the
;;;; PowerPC's FPSCR[RN], the SPU's FPSCR rounding modes). Here a guest's seeds come from its description,
;;;; with no list:
;;;;
;;;;   - the description's functions with an expansion (a symbol's :EXPANSION: A64's FP rules,
;;;;     src/isa/a64/fp.lisp) take a mode register's value as an argument: an instruction calls them with
;;;;     (reg R), R a single register of the ISA that is no flags register (A64's FPCR);
;;;;   - the expansion reads that argument by fields, (bit-field c POS WIDTH) or (bit-at c POS): each is a
;;;;     seed of R (RMode 22-23, FZ 24, DN 25, AHP 26, FZ16 19 where the model has half precision);
;;;;   - an instruction's own body reads a field of such a register as a float rule: the rounding mode of
;;;;     a float primitive (FADD .. FCVT, and FFLAGS of one: core's float.lisp), or the test of a choice one
;;;;     of whose arms is a float primitive (a flush, FDAZ or FFTZ, or not), reads (bit-field (reg R) POS
;;;;     WIDTH), (bit-at (reg R) POS) or a named field (reg-field R F), there or through the variables it
;;;;     is bound to. Each such field is a seed of R (the SPU's double-precision rounding modes, FPSCR
;;;;     104-107: src/isa/spu/float.lisp's DP-RM; the PowerPC's FPSCR[RN] and VSCR[NJ]);
;;;;   - its value is the field's in R's start value: the one the machine's system starts a thread with
;;;;     where the machine declares it (its start.lisp, core's *START-STATE*: LV2 starts a
;;;;     PPU thread with VSCR[NJ] set), else R's reset value (the state's initial value: FPCR 0, round to
;;;;     nearest even, no flush, NaNs propagated), the mode a host's float tiles are made under (x86: MXCSR's
;;;;     reset value, x86vec.lisp). A plan holds only at its seeds' values: the recompiled code tests them
;;;;     and runs the interpreter where one differs, so a seed of another value costs speed, never a result.
;;;;
;;;; GUEST-SEEDS is GUEST-PLANS's default (autopair.lisp): every pair of the guest plans under the same seeds.

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(guest-seeds))

  (defvar *guest-seeds-memo* (make-hash-table :test 'equal)
    "((isa . start-state) -> seeds): GUEST-SEEDS's answers under the start state it read (SEED-START-STATE)")

  (defun seed-mode-register (isa x)
    "the name (in :isel) of the single register of ISA that X, a canonical form, reads whole, when it is no
     flags register; else nil"
    (when (and (consp x) (eq (car x) :rf) (symbolp (second x)) (null (cddr x)))
      (let ((f (find-if (lambda (f) (core::same-name-p (core::rf-name f) (second x))) (core::find-regs isa nil))))
        (and f (null (core::rf-count f)) (not (core::rf-scratch f)) (not (eq (core::rf-role f) :flags))
             (guest-slot-sym (core::rf-name f))))))

  (defun seed-walk (x env fn)
    "call FN on each form of X, a canonical body, with ENV ((var . value) ...) the values its LETs bind to
     the variables in scope (a variable bound to a variable, the latter's)"
    (cond ((atom x) nil)
          ((eq (car x) 'quote) nil)
          ((and (member (car x) '(let let*)) (consp (cdr x)) (listp (second x)))
           (let ((inner env))
             (dolist (b (second x))
               (when (consp b)
                 (let ((v (second b)))
                   (seed-walk v (if (eq (car x) 'let*) inner env) fn)
                   (push (cons (first b) (if (and (symbolp v) (assoc v (if (eq (car x) 'let*) inner env)))
                                             (cdr (assoc v (if (eq (car x) 'let*) inner env)))
                                             v))
                         inner))))
             (dolist (y (cddr x)) (seed-walk y inner fn))))
          ;; a form, or a list of them (a COND's clause: its test is its head)
          (t (when (symbolp (car x)) (funcall fn x env))
             (dolist (y (if (consp (car x)) x (cdr x))) (seed-walk y env fn)))))

  (defun seed-value (x env)
    "X, a symbol of ENV, as its value; any other form as it is"
    (if (and (symbolp x) (assoc x env)) (cdr (assoc x env)) x))

  (defun seed-expansion-calls (isa body)
    "(fn register nargs) for each call in BODY, a canonical body, of a function with an expansion whose first
     argument after the state is a mode register of ISA"
    (let ((out nil))
      (seed-walk body nil
                 (lambda (x env)
                   (when (and (symbolp (car x)) (get (car x) :expansion) (consp (cdr x)) (consp (cddr x)))
                     (let ((r (seed-mode-register isa (seed-value (third x) env))))
                       (when r (pushnew (list (car x) r (length (cdddr x))) out :test #'equal))))))
      out))

  (defun seed-fields-read (body mark)
    "(pos width) of each field of MARK that BODY reads: (bit-field MARK pos width), (bit-at MARK pos)"
    (let ((out nil))
      (seed-walk body nil
                 (lambda (x env)
                   (when (and (member (car x) '(bit-field bit-at)) (consp (cdr x))
                              (eq (seed-value (second x) env) mark) (integerp (third x)))
                     (let ((w (if (eq (car x) 'bit-at) 1 (fourth x))))
                       (when (integerp w) (pushnew (list (third x) w) out :test #'equal))))))
      out))

  (defun seed-rounding-operand (x)
    "the rounding mode operand of X, a call of a float primitive that rounds (core's float.lisp: the mode
     after the format, after both formats in FCVT; FFLAGS's of the primitive it names), else nil"
    (case (car x)
      ((fadd fsub fmul fdiv fsqrt ffma ffma-scale fround-int int-to-f fcvt-to-int fround-parts)
       (and (consp (cddr x)) (third x)))
      (fcvt (and (consp (cdddr x)) (fourth x)))
      (fflags (and (consp (cdr x)) (symbolp (second x)) (seed-rounding-operand (cdr x))))
      (t nil)))

  (defun seed-float-call-p (x)
    "is X a call of one of core's float primitives on a format, (op :f32 ...)?"
    (and (consp x) (symbolp (car x)) (consp (cdr x)) (keywordp (second x))
         (assoc (second x) core::*float-formats*) t))

  (defun seed-field-of (isa x env)
    "(register pos width) when X, a canonical form, reads a field of a mode register of ISA
     (SEED-MODE-REGISTER): (bit-field (:rf R) POS WIDTH), (bit-at (:rf R) POS), (:flag R F); else nil"
    (cond ((and (member (car x) '(bit-field bit-at)) (consp (cdr x)) (integerp (third x)))
           (let ((r (seed-mode-register isa (seed-value (second x) env)))
                 (w (if (eq (car x) 'bit-at) 1 (fourth x))))
             (and r (integerp w) (list r (third x) w))))
          ((and (eq (car x) :flag) (symbolp (second x)) (symbolp (third x)) (null (cdddr x)))
           (let ((r (seed-mode-register isa (list :rf (second x)))))
             (when r
               (multiple-value-bind (w pos) (field-position isa x)
                 (and (integerp w) (integerp pos) (list r pos w))))))
          (t nil)))

  (defun seed-float-mode-fields (isa body)
    "(register pos width) of each field of a mode register of ISA that BODY, a canonical body, reads as a
     float rule (the header): in the rounding operand of a float primitive that rounds, or in the test of
     an IF one of whose arms is a float primitive, itself or through the variables bound to it"
    (let ((out nil))
      (labels ((reads (x env seen)
                 ;; the fields X reads, each variable of X followed to its value once
                 (cond ((and (symbolp x) (assoc x env) (not (member x seen)))
                        (reads (cdr (assoc x env)) env (cons x seen)))
                       ((consp x)
                        (let ((f (seed-field-of isa x env)))
                          (when f (pushnew f out :test #'equal)))
                        (seed-walk x env
                                   (lambda (y inner)
                                     (let ((f (seed-field-of isa y inner)))
                                       (when f (pushnew f out :test #'equal)))
                                     (dolist (a (cdr y))
                                       (when (and (symbolp a) (assoc a inner) (not (member a seen)))
                                         (reads (cdr (assoc a inner)) inner (cons a seen))))))))))
        (seed-walk body nil
                   (lambda (x env)
                     (let ((rm (seed-rounding-operand x)))
                       (unless (or (null rm) (keywordp rm) (integerp rm))
                         (reads rm env nil)))
                     (when (and (eq (car x) 'if) (consp (cdr x))
                                (or (seed-float-call-p (third x)) (seed-float-call-p (fourth x))
                                    (mentions-p (third x) '(core:host-tsc)) (mentions-p (fourth x) '(core:host-tsc))))
                       (reads (second x) env nil)))))
      out))

  (defun seed-reset-value (isa reg)
    "the reset value of ISA's single register REG (in :isel): its state slot's initial value, 0 when the
     description gives none"
    (let* ((f (find-if (lambda (f) (core::same-name-p (core::rf-name f) reg)) (core::find-regs isa nil)))
           (acc (and f (core::rf-slot f)))
           (st (let ((info (find-isa isa))) (and info (core::isa-state info))))
           (make (and st (find-symbol (format nil "MAKE-~A" (symbol-name st)) (symbol-package st)))))
      (or (and acc make (fboundp make) (fboundp acc)
               (let ((v (funcall acc (funcall make)))) (and (integerp v) v)))
          0)))

  (defun seed-start-state ()
    "the machine's start state where the load has one (core's *START-STATE*: src/sys/ps3/start.lisp), else nil"
    (and (boundp 'core::*start-state*) (symbol-value 'core::*start-state*)))

  (defun seed-start-value (isa reg)
    "the value ISA's single register REG (in :isel) starts a thread at: the machine's start state's where it
     names ISA and REG (core's START-STATE-VALUE, src/sys/ps3/start.lisp: the one rule, by name), else REG's
     reset value (SEED-RESET-VALUE)"
    (or (and (seed-start-state) (funcall 'core::start-state-value isa reg))
        (seed-reset-value isa reg)))

  (defun guest-seeds (isa)
    "ISA's seeds, ((slot pos width value) ...): each field of a mode register that the expansions of its
     functions read, or that its instructions read as a float rule (the header), at its start value
     (SEED-START-VALUE); nil for an ISA with none. When ISA names a state type rather than a single DEFISA
     (e.g. a multi-ISA guest state), merges seeds across its ISAs"
    (let ((key (cons isa (seed-start-state))))
      (multiple-value-bind (hit found) (gethash key *guest-seeds-memo*)
        (if found hit
            (let ((seeds nil))
            (if (not (gethash isa core::*isas*))
                (maphash (lambda (k v)
                           (when (eq (core::isa-state v) isa)
                             (dolist (s (guest-seeds k))
                               (pushnew s seeds :test #'equal))))
                         core::*isas*)
                (let ((calls nil))
                  (let ((*canon-expand-calls* nil))
                    (dolist (insn (isa-insn-list isa))
                      (let ((body (cons 'progn (insn-canon insn))))
                        (dolist (c (seed-expansion-calls isa body))
                          (pushnew c calls :test #'equal))
                        (dolist (f (seed-float-mode-fields isa body))
                          (destructuring-bind (reg pos width) f
                            (pushnew (list reg pos width (ldb (byte width pos) (seed-start-value isa reg))) seeds
                                     :test #'equal))))))
                  (dolist (c calls)
                    (destructuring-bind (fn reg nargs) c
                      (let* ((mark (make-symbol "MODE"))
                             (args (loop for k below nargs collect (make-symbol (format nil "A~D" k))))
                             (body (let ((*isa-context* isa) (*canon-expand-calls* t))
                                     (canon (macroexpand-1 (list* (get fn :expansion) mark args)))))
                             (reset (seed-start-value isa reg)))
                        (dolist (fw (seed-fields-read body mark))
                          (let ((s (list reg (first fw) (second fw) (ldb (byte (second fw) (first fw)) reset))))
                            (pushnew s seeds :test #'equal))))))))
            (let ((sorted (sort seeds (lambda (a b) (or (string< (symbol-name (first a)) (symbol-name (first b)))
                                                        (and (string= (symbol-name (first a)) (symbol-name (first b)))
                                                             (< (second a) (second b))))))))
              (setf (gethash key *guest-seeds-memo*) sorted))))))))

;;;; discover.lisp - Declarative CFG, DEFABI prologue, and RTTI function discovery for AOT/pre-translation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Host-neutral, ISA-agnostic AOT function and CFG entrypoint discovery driven purely
;;;; by DEFINSN semantics, DEFABI specs (src/core/abi.lisp), and RTTI vtable methods
;;;; (src/core/rtti.lisp) with zero hardcoded opcode tables, zero guest ISA names, and
;;;; zero dynamic allocation (all work arrays are fixed-size static buffers).
;;;;
;;;; Usage:
;;;;   (define-rec-discover PREFIX :isa ISA :abi ABI :decode DECODE :fetch FETCH
;;;;     [:max-funcs 4096] [:max-blocks 16384])
;;;;
;;;; Generates pure scalar CTIL C99-safe entrypoints:
;;;;   (PREFIX-BEGIN)
;;;;   (PREFIX-SEED addr text-lo text-hi)
;;;;   (PREFIX-RTTI-SEED addr text-lo text-hi)
;;;;   (PREFIX-RUN text-lo text-hi) -> count of discovered functions
;;;;   (PREFIX-HAS-FUNC-P addr) / (PREFIX-VISITED-P addr) / (PREFIX-SATURATED-P)
;;;;   (PREFIX-CLASSIFY word pc) -> +disc-kind-*+

(in-package :rec)

(defconstant +disc-kind-other+     0 "non-control-flow instruction")
(defconstant +disc-kind-call+      1 "unconditional static direct call (writes link + static NPC)")
(defconstant +disc-kind-branch+    2 "unconditional static branch / tail-call (writes static NPC)")
(defconstant +disc-kind-cond-br+   3 "conditional static branch (static target + fall-through)")
(defconstant +disc-kind-ret+       4 "unconditional indirect return / jump (terminates CFG)")
(defconstant +disc-kind-icall+     5 "indirect call (writes link + dynamic NPC, falls through)")
(defconstant +disc-kind-prologue+  6 "strong DEFABI prologue (adjusts SP in :grows direction + saves callee-saved/FP/LR)")
(defconstant +disc-kind-sp-sub+    7 "weak SP adjustment in :grows direction (boundary-gated only)")
(defconstant +disc-kind-invalid+   8 "undecoded word or unconditional illegal/trap (stops CFG, marks boundary)")
(defconstant +disc-kind-cond-call+ 9 "conditional static call (writes link + static target + fall-through)")

(defconstant +disc-src-seed+     0 "explicit seed / symbol entrypoint")
(defconstant +disc-src-call+     1 "discovered via static direct call")
(defconstant +disc-src-rtti+     2 "discovered via RTTI vtable slot")
(defconstant +disc-src-prologue+ 3 "discovered via unvisited DEFABI prologue scan")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun disc-sym (prefix suffix)
    (intern (format nil "~A-~A" (symbol-name prefix) suffix) (symbol-package prefix)))

  (defun disc-abi-reg-opt (abi-name reg)
    (when (and reg (not (keywordp reg)))
      (ignore-errors (core::abi-reg-number abi-name reg))))

  (defun disc-strip-wrap (expr min-w)
    "Strip (WRAP n x) only when n >= MIN-W so narrow inner wraps are never discarded."
    (if (and (consp expr) (symbolp (car expr))
             (string= (symbol-name (car expr)) "WRAP")
             (= (length expr) 3)
             (integerp (second expr)) (>= (second expr) min-w))
        (disc-strip-wrap (third expr) min-w)
        expr))

  (defun disc-unswap (expr)
    "Unwrap byte-swap wrappers (BSWAP n x) around a stored register value."
    (if (and (consp expr) (symbolp (car expr))
             (string= (symbol-name (car expr)) "BSWAP")
             (= (length expr) 3))
        (disc-unswap (third expr))
        expr))

  (defun disc-mem-write-op-p (op)
    (and (symbolp op)
         (member (symbol-name op)
                 '("MEM-WRITE" "MEM-WRITE-BE" "MEM-WRITE-LE" "WMEM-WRITE" "SMEM-WRITE")
                 :test #'string=)))

  (defun disc-pure-target-p (expr field-names pc-form)
    "T when EXPR depends only on integer literals, FIELD-NAMES, PC-FORM, and pure arithmetic."
    (cond
      ((integerp expr) t)
      ((member expr '(t nil)) t)
      ((and pc-form (equal expr pc-form)) t)
      ((symbolp expr) (and (member expr field-names :test #'eq) t))
      ((consp expr)
       (and (symbolp (car expr))
            (member (symbol-name (car expr))
                    '("+" "-" "*" "ASH" "LOGAND" "LOGANDC2" "LOGIOR" "LOGXOR" "LOGNOT" "LOGBITP"
                      "SEXT" "ZEXT" "WRAP" "LDB" "BYTE" "BIT-FIELD" "BIT-AT" "IF" "=" "/=" "EQL"
                      "<" ">" "<=" ">=" "AND" "OR" "NOT" "ROTR" "POPCNT")
                    :test #'string=)
            (every (lambda (a) (disc-pure-target-p a field-names pc-form)) (cdr expr))))
      (t nil)))

  (defun disc-subst-pc (expr pc-form)
    "Replace PC-FORM with IPC and lower (POPCNT w x) -> (LOGCOUNT (LDB (BYTE w 0) x)) in EXPR."
    (cond
      ((and pc-form (equal expr pc-form)) 'ipc)
      ((and (consp expr) (symbolp (car expr)) (string= (symbol-name (car expr)) "POPCNT") (= (length expr) 3))
       `(logcount (ldb (byte ,(second expr) 0) ,(disc-subst-pc (third expr) pc-form))))
      ((consp expr) (cons (disc-subst-pc (car expr) pc-form) (disc-subst-pc (cdr expr) pc-form)))
      (t expr)))

  (defun disc-find-popcnt-field (expr field-names)
    "If EXPR contains (POPCNT w field) where FIELD is in FIELD-NAMES, return FIELD; else nil."
    (cond
      ((atom expr) nil)
      ((and (symbolp (car expr)) (string= (symbol-name (car expr)) "POPCNT")
            (= (length expr) 3) (symbolp (third expr)) (member (third expr) field-names :test #'eq))
       (third expr))
      (t (some (lambda (x) (disc-find-popcnt-field x field-names)) (cdr expr)))))

  (defun disc-unwrap-sp-guards (rd expr field-names has-raise)
    "Peel outer (IF guard (:REG rd) inner) / (IF guard inner (:REG rd)) wrappers around an SP adjustment,
     collecting pure static field guards (and stripping runtime alignment-fault no-op arms when HAS-RAISE);
     stops at any other runtime IF -> (values inner-expr static-guards)."
    (let ((guards nil)
          (cur expr))
      (loop
        (unless (and (consp cur) (eq (car cur) 'if) (= (length cur) 4))
          (return (values cur (nreverse guards))))
        (let ((c (second cur))
              (th (third cur))
              (el (fourth cur))
              (self (list :reg rd)))
          (cond
            ((and (equal th self) (disc-pure-target-p c field-names nil))
             (push `(not ,c) guards)
             (setq cur el))
            ((and (equal el self) (disc-pure-target-p c field-names nil))
             (push c guards)
             (setq cur th))
            ((and has-raise (equal th self) (disc-align-fault-cond-p c))
             (setq cur el))
            (t (return (values cur (nreverse guards)))))))))

  (defun disc-unwrap-reg (expr min-w)
    "If EXPR (stripped of BSWAP and >= MIN-W WRAP) is (:REG r), (IF (= r z) 0 (:REG r)),
     or (IF (= r pc) (+ pc bias) (:REG r)), return (values r zreg); else (values nil nil)."
    (let ((e (disc-strip-wrap (disc-unswap expr) min-w)))
      (cond
        ((and (consp e) (eq (car e) :reg)) (values (second e) nil))
        ((and (consp e) (eq (car e) 'if) (= (length e) 4)
              (consp (second e)) (symbolp (car (second e)))
              (member (symbol-name (car (second e))) '("=" "EQL") :test #'string=)
              (= (length (second e)) 3)
              (symbolp (second (second e))) (integerp (third (second e))))
         (let ((rhs (disc-strip-wrap (disc-unswap (fourth e)) min-w)))
           (if (and (consp rhs) (eq (car rhs) :reg) (eq (second rhs) (second (second e))))
               (values (second (second e)) (if (eql (third e) 0) (third (second e)) nil))
               (values nil nil))))
        (t (values nil nil)))))

  (defun disc-link-write-cond (raw link-reg link-name pc-form npc-form ib aw)
    "Inspect RAW writes for a write of (+ pc ib) or NPC-FORM to the ABI's link register (GPR, symbolic GPR,
     or special :RF). Returns :always, a pure runtime condition expression, or nil."
    (flet ((is-ret-addr-p (expr)
             (let ((e (disc-strip-wrap expr aw)))
               (or (and npc-form (equal e npc-form))
                   (and (consp e) (symbolp (car e)) (string= (symbol-name (car e)) "+")
                        (= (length e) 3)
                        (or (and (equal (second e) pc-form) (eql (third e) ib))
                            (and (equal (third e) pc-form) (eql (second e) ib)))))))
           (combine (a b)
             (cond ((eq a :always) b)
                   ((eq b :always) a)
                   (t `(and ,a ,b)))))
      (dolist (w raw nil)
        (let* ((lhs (car w)) (rhs (cdr w))
               (dst-cond
                 (cond
                   ((and link-reg (consp lhs) (eq (car lhs) :reg) (eql (second lhs) link-reg))
                    :always)
                   ((and link-reg (consp lhs) (eq (car lhs) :reg) (symbolp (second lhs)))
                    `(= ,(second lhs) ,link-reg))
                   ((and link-name (consp lhs) (eq (car lhs) :place)
                         (consp (second lhs)) (eq (car (second lhs)) :rf)
                         (symbolp (second (second lhs)))
                         (string-equal (symbol-name (second (second lhs))) link-name))
                    :always)
                   (t nil))))
          (when dst-cond
            (cond
              ((is-ret-addr-p rhs) (return dst-cond))
              ((and (consp rhs) (eq (car rhs) 'if) (= (length rhs) 4) (is-ret-addr-p (third rhs)))
               (return (combine dst-cond (second rhs))))
              ((and (consp rhs) (eq (car rhs) 'if) (= (length rhs) 4) (is-ret-addr-p (fourth rhs)))
               (return (combine dst-cond `(not ,(second rhs)))))))))))

  (defun disc-sp-adjust (regw sp-num field-names gw has-raise)
    "If REGW contains a full-width GW adjustment of SP-NUM by a static signed step expression,
     return (values rd-expr ra-expr step-expr static-guards mask-field); else nil."
    (dolist (w regw nil)
      (let* ((rd (second (car w))))
        (multiple-value-bind (raw-rhs sguards) (disc-unwrap-sp-guards rd (cdr w) field-names has-raise)
          ;; Require full-width GW write (never a narrow 32-bit wrap on a 64-bit SP)
          (when (and (or (symbolp rd) (eql rd sp-num))
                     (not (and (consp raw-rhs) (symbolp (car raw-rhs))
                               (string= (symbol-name (car raw-rhs)) "WRAP")
                               (= (length raw-rhs) 3)
                               (integerp (second raw-rhs)) (< (second raw-rhs) gw))))
            (let ((e (disc-strip-wrap raw-rhs gw)))
              (when (and (consp e) (symbolp (car e))
                         (or (and (string= (symbol-name (car e)) "+")
                                  (or (= (length e) 3) (= (length e) 4)))
                             (and (string= (symbol-name (car e)) "-")
                                  (= (length e) 3))))
                (let ((op (symbol-name (car e)))
                      (b (third e))
                      (c (and (= (length e) 4) (fourth e))))
                  (multiple-value-bind (ra ra-z) (disc-unwrap-reg (second e) gw)
                    (declare (ignore ra-z))
                    (when (and ra (or (symbolp ra) (eql ra sp-num)))
                      (let ((b-rt (disc-subst-pc b nil))
                            (mfield (disc-find-popcnt-field b field-names)))
                        (cond
                          ((and (string= op "-") (disc-pure-target-p b field-names nil))
                           (return (values rd ra `(let ((sv (sext ,gw ,b-rt)))
                                                    (declare (type (signed-byte 64) sv))
                                                    (if (= sv -9223372036854775808) 0 (- sv)))
                                           sguards mfield)))
                          ((and (string= op "+") (or (= (length e) 3) (eql c 0))
                                (disc-pure-target-p b field-names nil))
                           (return (values rd ra `(sext ,gw ,b-rt) sguards mfield)))
                          ((and (string= op "+") (eql c 1)
                                (let ((bi (disc-strip-wrap b gw)))
                                  (and (consp bi) (symbolp (car bi))
                                       (string= (symbol-name (car bi)) "LOGNOT") (= (length bi) 2)
                                       (disc-pure-target-p (second bi) field-names nil))))
                           (let ((k-rt (disc-subst-pc (second (disc-strip-wrap b gw)) nil)))
                             (return (values rd ra `(let ((sv (sext ,gw ,k-rt)))
                                                      (declare (type (signed-byte 64) sv))
                                                      (if (= sv -9223372036854775808) 0 (- sv)))
                                             sguards nil))))))))))))))))

  (defun disc-mw-saved-regs (mw gw)
    "Collect (reg . zreg) pairs stored by memory-write effects MW (unwrapping BSWAP and full-width WRAP)."
    (let ((out nil))
      (dolist (w mw (nreverse out))
        (let* ((e (cdr w))
               (val (and (consp e) (fourth e))))
          (when val
            (multiple-value-bind (r z) (disc-unwrap-reg val gw)
              (when r (push (cons r z) out))))))))

  (defun disc-always-illegal-p (raw)
    "T when RAW writes unconditionally raise :ILLEGAL (e.g. A64 UDF / permanent undefined)."
    (some (lambda (w)
            (and (consp (car w)) (eq (caar w) :effect)
                 (symbolp (second (car w)))
                 (string= (symbol-name (second (car w))) "RAISE")
                 (consp (cdr w))
                 (symbolp (cadr w))
                 (string= (symbol-name (cadr w)) "RAISE")
                 (eq (caddr w) :illegal)))
          raw))

  (defun disc-has-raise-p (raw)
    "T when RAW contains any (:effect raise) write."
    (some (lambda (w)
            (and (consp (car w)) (eq (caar w) :effect)
                 (symbolp (second (car w)))
                 (string= (symbol-name (second (car w))) "RAISE")))
          raw))

  (defun disc-align-fault-cond-p (c)
    "T when C is a runtime alignment-fault test (/= (LOGAND addr mask) 0) with mask in {1,3,7,15}."
    (and (consp c) (symbolp (car c)) (string= (symbol-name (car c)) "/=") (= (length c) 3)
         (eql (third c) 0)
         (consp (second c)) (symbolp (car (second c)))
         (string= (symbol-name (car (second c))) "LOGAND") (= (length (second c)) 3)
         (member (third (second c)) '(1 3 7 15))))

  (defun disc-strip-fault-arms (e has-raise npc-form)
    "Drop runtime alignment-fault no-op arms from NPC expression E when the instruction can raise."
    (if (and has-raise (consp e) (eq (car e) 'if) (= (length e) 4))
        (let ((c (second e))
              (th (disc-strip-fault-arms (third e) has-raise npc-form))
              (el (disc-strip-fault-arms (fourth e) has-raise npc-form)))
          (if (and (disc-align-fault-cond-p c) (equal th npc-form))
              el
              `(if ,c ,th ,el)))
        e))

  (defun disc-subst-other (form repl)
    "Replace +DISC-KIND-OTHER+ leaves in FORM with REPL."
    (cond
      ((eq form '+disc-kind-other+) repl)
      ((consp form) (cons (disc-subst-other (car form) repl) (disc-subst-other (cdr form) repl)))
      (t form)))

  (defun disc-collect-rt-leaves (e)
    "Collect leaf expressions of nested runtime IFs in E."
    (if (and (consp e) (eq (car e) 'if) (= (length e) 4))
        (append (disc-collect-rt-leaves (third e))
                (disc-collect-rt-leaves (fourth e)))
        (list e)))

  (defun disc-classify-npc-leaf (e lcond fnames pc-form npc-form aw)
    "Classify one post-static-split NPC expression E into a runtime classification form."
    (flet ((call-or-branch (call-k br-k)
             (cond ((eq lcond :always) call-k)
                   ((and lcond (disc-pure-target-p lcond fnames nil))
                    `(if ,lcond ,call-k ,br-k))
                   (t br-k))))
      (cond
        ;; Pure fall-through (no branch taken under this static predicate)
        ((equal e npc-form) '+disc-kind-other+)
        ;; Unconditional static target (direct call or branch)
        ((disc-pure-target-p e fnames pc-form)
         (let ((texpr (disc-subst-pc (disc-strip-wrap e aw) pc-form)))
           `(progn
              (setq tgt (wrap ,aw ,texpr))
              ,(call-or-branch '+disc-kind-call+ '+disc-kind-branch+))))
        ;; Runtime conditional (possibly nested IFs, e.g. PPC bc bo=0 testing CTR and CR)
        ((and (consp e) (eq (car e) 'if) (= (length e) 4))
         (let* ((leaves (disc-collect-rt-leaves e))
                (has-fall (some (lambda (x) (equal x npc-form)) leaves))
                (non-fall (remove-duplicates
                           (remove-if (lambda (x) (equal x npc-form)) leaves)
                           :test #'equal)))
           (cond
             ((null non-fall) '+disc-kind-other+)
             ((and has-fall (= (length non-fall) 1)
                   (disc-pure-target-p (first non-fall) fnames pc-form))
              (let ((texpr (disc-subst-pc (disc-strip-wrap (first non-fall) aw) pc-form)))
                `(progn
                   (setq tgt (wrap ,aw ,texpr))
                   ,(call-or-branch '+disc-kind-cond-call+ '+disc-kind-cond-br+))))
             ;; Conditional indirect transfer/return (or multi-arm conditional): falls through!
             (has-fall '+disc-kind-other+)
             ;; Runtime choice between non-fallthrough targets
             (t (call-or-branch '+disc-kind-icall+ '+disc-kind-ret+)))))
        ;; Unconditional indirect control transfer (RET / BR / BLR / BLR-uncond)
        (t (call-or-branch '+disc-kind-icall+ '+disc-kind-ret+)))))

  (defun disc-classify-npc-tree (e lcond fnames pc-form npc-form aw has-raise)
    "Emit nested runtime IF tree over isel::static-split NPC expression E."
    (if (and (consp e) (eq (car e) 'if) (= (length e) 4)
             (isel::static-p (second e)))
        `(if ,(second e)
             ,(disc-classify-npc-tree (third e) lcond fnames pc-form npc-form aw has-raise)
             ,(disc-classify-npc-tree (fourth e) lcond fnames pc-form npc-form aw has-raise))
        (disc-classify-npc-leaf (disc-strip-fault-arms e has-raise npc-form)
                                lcond fnames pc-form npc-form aw)))

  (defun disc-pred-illegal-val (canon pred-field)
    "If CANON begins with (IF (= PRED-FIELD K) (RAISE :ILLEGAL) ...), return integer K; else nil."
    (let* ((e (if (and (consp canon) (null (cdr canon)) (consp (car canon))) (car canon) canon))
           (e (if (and (consp e) (eq (car e) 'progn) (= (length e) 2)) (second e) e)))
      (when (and pred-field (consp e) (eq (car e) 'if) (= (length e) 4)
                 (consp (third e)) (symbolp (car (third e)))
                 (string= (symbol-name (car (third e))) "RAISE")
                 (eq (second (third e)) :illegal)
                 (consp (second e)) (symbolp (car (second e)))
                 (member (symbol-name (car (second e))) '("=" "EQL") :test #'string=)
                 (= (length (second e)) 3))
        (let ((a (second (second e))) (b (third (second e))))
          (cond ((and (eq a pred-field) (integerp b)) b)
                ((and (eq b pred-field) (integerp a)) a)
                (t nil))))))

  (defun disc-isa-gpr-width (isa)
    (let* ((st (core:isa-state (core:find-isa isa)))
           (gpr (find :gpr (core:find-regs st nil) :key #'core::rf-role))
           (w (and gpr (or (and (fboundp 'core::rf-static-bits) (core::rf-static-bits isa gpr))
                           (and (fboundp 'core::static-value) (ignore-errors (core::static-value (core::rf-width gpr) nil)))
                           (core::rf-width gpr)))))
      (if (integerp w) w 64)))

  (defun disc-degrade-predicated (form)
    "Transform an unconditional NPC classification FORM for predicated (cond /= uncond) execution:
     static branch -> cond-br, static call -> cond-call, indirect ret/icall -> other (falls through)."
    (cond
      ((eq form '+disc-kind-branch+) '+disc-kind-cond-br+)
      ((eq form '+disc-kind-call+) '+disc-kind-cond-call+)
      ((or (eq form '+disc-kind-ret+) (eq form '+disc-kind-icall+)) '+disc-kind-other+)
      ((consp form) (cons (disc-degrade-predicated (car form)) (disc-degrade-predicated (cdr form))))
      (t form)))

  (defun disc-compile-isa-cases (isa abi-name)
    "Derive compile-time CASE clauses classifying every instruction of ISA using DEFINSN + DEFABI + DEFPREDICATE."
    (let* ((ctrl (core:find-control isa nil))
           (pc-form (getf ctrl :pc))
           (npc-form (getf ctrl :npc))
           (ib (or (and (integerp (getf ctrl :insn-bytes)) (getf ctrl :insn-bytes))
                   (isel::guest-insn-bytes isa) 4))
           (gw (disc-isa-gpr-width isa))
           (aw (or (and (integerp (getf ctrl :addr-width)) (getf ctrl :addr-width)) gw))
           (pred (core:find-predicate isa))
           (pred-field (and pred (getf pred :field)))
           (pred-uncond (and pred (getf pred :uncond)))
           (sp-num (disc-abi-reg-opt abi-name (core:abi abi-name :sp)))
           (grows-down (eq (core:abi abi-name :grows) :down))
           (fp-num (disc-abi-reg-opt abi-name (core:abi abi-name :fp)))
           (link-name (core:abi abi-name :link))
           (link-num (disc-abi-reg-opt abi-name link-name))
           (csave (remove-duplicates
                   (remove nil (append (list sp-num fp-num link-num)
                                       (core::abi-callee-saved-numbers abi-name)))))
           (csave-bits (reduce #'logior
                               (mapcar (lambda (r) (if (and (integerp r) (< r 64)) (ash 1 r) 0))
                                       (remove sp-num csave))
                               :initial-value 0))
           (cases nil))
      (dolist (insn (core:isa-insn-list isa))
        (let* ((fields (core:insn-fields insn))
               (fnames (mapcar #'first fields))
               (has-pred (and pred-field pred-uncond (member pred-field fnames :test #'eq)
                              (not (getf (core:insn-props insn) :own-cond))))
               (isel::*pure-fns* (isel::guest-readers isa))
               (isel::*field-widths* (isel::guest-field-widths isa insn))
               (isel::*static-split-depth* 16)
               (raw-canon (isel::insn-canon insn))
               (pred-illegal (and has-pred (disc-pred-illegal-val raw-canon pred-field)))
               (canon0 (if pred (isel::guest-predicate-canon isa insn 0) raw-canon))
               (raw (ignore-errors (isel::guest-writes insn nil :canon canon0))))
          (when raw
            (let* ((fbinds (loop for (f pos w) in fields
                                 collect `(,f (ldb (byte ,w ,pos) insn))))
                   (npc (find (list :place npc-form) raw :key #'car :test #'equal))
                   (regw (remove-if-not (lambda (x) (and (consp (car x)) (eq (caar x) :reg))) raw))
                   (mw (remove-if-not (lambda (x) (and (consp (car x)) (eq (caar x) :effect)
                                                       (disc-mem-write-op-p (second (car x)))))
                                      raw))
                   (has-raise (disc-has-raise-p raw))
                   (form nil))
              (flet ((wrap-pred-illegal (body)
                       (if pred-illegal
                           `(if (= ,pred-field ,pred-illegal) +disc-kind-invalid+ ,body)
                           body)))
                (let ((sp-body nil))
                  (when sp-num
                    (multiple-value-bind (sp-rd sp-ra step-expr sguards mfield)
                        (disc-sp-adjust regw sp-num fnames gw has-raise)
                      (when sp-rd
                        (let* ((saved (disc-mw-saved-regs mw gw))
                               (dir-test (if grows-down '(< step 0) '(> step 0)))
                               (rd-ok (if (integerp sp-rd) (= sp-rd sp-num) `(= ,sp-rd ,sp-num)))
                               (ra-ok (cond ((equal sp-ra sp-rd) t)
                                            ((integerp sp-ra) (= sp-ra sp-num))
                                            (t `(= ,sp-ra ,sp-num))))
                               (sp-test (cond ((or (null rd-ok) (null ra-ok)) nil)
                                              ((eq rd-ok t) ra-ok)
                                              ((eq ra-ok t) rd-ok)
                                              (t `(and ,rd-ok ,ra-ok))))
                               ;; Exclude guarded zero registers (e.g. A64 XZR=31 in STP XZR, XZR, [SP, #-32]!)
                               (save-clauses
                                 (loop for (sr . sz) in saved
                                       for cands = (if sz (remove sz csave) csave)
                                       when cands
                                         collect (if (integerp sr)
                                                     (if (member sr cands) t nil)
                                                     `(or ,@(mapcar (lambda (c) `(= ,sr ,c)) cands)))))
                               (save-clauses (remove nil save-clauses))
                               (mask-save (when (and mfield mw (/= csave-bits 0))
                                            `(/= (logand ,mfield ,csave-bits) 0)))
                               (all-saves (remove nil (append save-clauses (when mask-save (list mask-save)))))
                               (save-test (when all-saves `(or ,@all-saves)))
                               (cond-all (append sguards (list sp-test dir-test))))
                          (unless (null sp-test)
                            (setq sp-body
                                  `(let ((step ,step-expr))
                                     (declare (type (signed-byte 64) step))
                                     (if (and ,@cond-all)
                                         ,(if save-test
                                              `(if ,save-test +disc-kind-prologue+ +disc-kind-sp-sub+)
                                              '+disc-kind-sp-sub+)
                                         +disc-kind-other+))))))))
                  (cond
                    ;; 0. Unconditional illegal / trap instruction (e.g. A64 UDF / A32 UDF)
                    ((and (null npc) (null regw) (null mw) (disc-always-illegal-p raw))
                     (setq form (if has-pred
                                    `(let ,fbinds
                                       (declare (ignorable ,@fnames))
                                       ,(wrap-pred-illegal
                                         `(if (= ,pred-field ,pred-uncond) +disc-kind-invalid+ +disc-kind-other+)))
                                    '+disc-kind-invalid+)))
                    ;; 1. Control-flow instruction (writes NPC): split static predicates, strip runtime fault arms
                    ;;    per post-split leaf, and fill +disc-kind-other+ leaves with SP-BODY when PC is a GPR.
                    (npc
                     (let* ((npc-rhs (disc-strip-fault-arms (cdr npc) has-raise npc-form))
                            (lcond (disc-link-write-cond raw link-num link-name pc-form npc-form ib aw))
                            (split (or (ignore-errors (isel::static-split npc-rhs)) npc-rhs))
                            (body (disc-classify-npc-tree split lcond fnames pc-form npc-form aw has-raise))
                            (uncond-body (if sp-body (disc-subst-other body sp-body) body))
                            (wrapped (wrap-pred-illegal
                                      (if has-pred
                                          `(if (= ,pred-field ,pred-uncond)
                                               ,uncond-body
                                               ,(disc-degrade-predicated body))
                                          uncond-body))))
                       (setq form
                             (if (and (null pred-illegal)
                                      (symbolp uncond-body) (eq uncond-body '+disc-kind-other+))
                                 nil
                                 `(let ,fbinds
                                    (declare (ignorable ,@fnames))
                                    ,wrapped)))))
                    ;; 2. DEFABI prologue / SP-adjust instruction (no NPC write)
                    (sp-body
                     (setq form
                           `(let ,fbinds
                              (declare (ignorable ,@fnames))
                              ,(wrap-pred-illegal
                                (if has-pred
                                    `(if (= ,pred-field ,pred-uncond) ,sp-body +disc-kind-other+)
                                    sp-body)))))
                    ;; 3. Predicated non-control-flow instruction with an illegal predicate encoding (e.g. NV)
                    (pred-illegal
                     (let ((pf (assoc pred-field fields :test #'eq)))
                       (when pf
                         (setq form
                               `(if (= (ldb (byte ,(third pf) ,(second pf)) insn) ,pred-illegal)
                                    +disc-kind-invalid+
                                    +disc-kind-other+))))))))
              (when form
                (push `(,(core:insn-index insn) ,form) cases))))))
      (sort cases #'< :key #'car))))

(defmacro define-rec-discover (prefix &key isa abi decode fetch (max-funcs 4096) (max-blocks 16384))
  "Generate a zero-allocation, bounded, ISA-agnostic AOT function & CFG discovery engine for ISA and ABI:
   PREFIX-BEGIN, PREFIX-SEED, PREFIX-RTTI-SEED, PREFIX-RUN, PREFIX-HAS-FUNC-P, PREFIX-VISITED-P,
   PREFIX-SATURATED-P, and PREFIX-CLASSIFY (all pure scalar CTIL C99-safe)."
  (unless (and (integerp max-funcs) (>= max-funcs 1))
    (error "define-rec-discover: :max-funcs must be a positive integer (got ~S)" max-funcs))
  (unless (and (integerp max-blocks) (>= max-blocks 1))
    (error "define-rec-discover: :max-blocks must be a positive integer (got ~S)" max-blocks))
  (let* ((ctrl (or (core:find-control isa nil)
                   (error "define-rec-discover: ISA ~A has no DEFCONTROL" isa)))
         (delay (or (and (integerp (getf ctrl :delay)) (getf ctrl :delay)) 0))
         (ib-raw (or (and (integerp (getf ctrl :insn-bytes)) (getf ctrl :insn-bytes))
                     (isel::guest-insn-bytes isa)))
         (gw (disc-isa-gpr-width isa))
         (aw (or (and (integerp (getf ctrl :addr-width)) (getf ctrl :addr-width)) gw)))
    (when (/= delay 0)
      (error "define-rec-discover: ISA ~A has :delay ~D; delay-slot ISAs are not yet supported" isa delay))
    (when (or (not (integerp ib-raw)) (< ib-raw 1) (> ib-raw 8) (/= (logand ib-raw (1- ib-raw)) 0))
      (error "define-rec-discover: ISA ~A has unsupported :insn-bytes ~S (require power-of-two 1..8)" isa ib-raw))
    (when (> aw 64)
      (error "define-rec-discover: ISA ~A has :addr-width ~D > 64" isa aw))
    (let* ((ib ib-raw)
           (align-mask (- ib 1))
           (wt (if (= ib 8) 'u64 'u32))
           (fn-ht-sz (let ((p 16)) (loop while (< p (* 2 max-funcs)) do (setq p (* p 2))) p))
           (vis-ht-sz (let ((p 16)) (loop while (< p (* 2 max-blocks)) do (setq p (* p 2))) p))
           (cases (disc-compile-isa-cases isa abi))
           (s-funcs (disc-sym prefix "FUNCS"))
           (s-fsrc (disc-sym prefix "FUNC-SRC"))
           (s-nfuncs (disc-sym prefix "NFUNCS"))
           (s-counts (disc-sym prefix "COUNTS"))
           (s-fn-ht (disc-sym prefix "FN-HT"))
           (s-vis-ht (disc-sym prefix "VIS-HT"))
           (s-nvis (disc-sym prefix "NVIS"))
           (s-work (disc-sym prefix "WORK"))
           (s-whead (disc-sym prefix "WHEAD"))
           (s-wtail (disc-sym prefix "WTAIL"))
           (s-tgt (disc-sym prefix "LAST-TGT"))
           (s-sat (disc-sym prefix "SATURATED"))
           (fn-classify (disc-sym prefix "CLASSIFY"))
           (fn-begin (disc-sym prefix "BEGIN"))
           (fn-valid-p (disc-sym prefix "VALID-P"))
           (fn-has-func (disc-sym prefix "HAS-FUNC-P"))
           (fn-add-func (disc-sym prefix "ADD-FUNC"))
           (fn-vis-p (disc-sym prefix "VISITED-P"))
           (fn-mark-vis (disc-sym prefix "MARK-VISITED"))
           (fn-push-work (disc-sym prefix "PUSH-WORK"))
           (fn-drain-cfg (disc-sym prefix "DRAIN-CFG"))
           (fn-seed (disc-sym prefix "SEED"))
           (fn-rtti-seed (disc-sym prefix "RTTI-SEED"))
           (fn-run (disc-sym prefix "RUN"))
           (fn-sat-p (disc-sym prefix "SATURATED-P")))
      `(progn
         (declaim (type (simple-array u64 (,max-funcs)) ,s-funcs)
                  (type (simple-array u8 (,max-funcs)) ,s-fsrc)
                  (type (simple-array u64 (,fn-ht-sz)) ,s-fn-ht)
                  (type (simple-array u64 (,vis-ht-sz)) ,s-vis-ht)
                  (type (simple-array u64 (,max-blocks)) ,s-work)
                  (type (simple-array u32 (5)) ,s-counts)
                  (type u32 ,s-nfuncs ,s-nvis ,s-whead ,s-wtail)
                  (type u64 ,s-tgt)
                  (type u8 ,s-sat))
         (defparameter ,s-funcs (make-array ,max-funcs :element-type '(unsigned-byte 64) :initial-element 0))
         (defparameter ,s-fsrc (make-array ,max-funcs :element-type '(unsigned-byte 8) :initial-element 0))
         (defparameter ,s-fn-ht (make-array ,fn-ht-sz :element-type '(unsigned-byte 64) :initial-element 0))
         (defparameter ,s-vis-ht (make-array ,vis-ht-sz :element-type '(unsigned-byte 64) :initial-element 0))
         (defparameter ,s-work (make-array ,max-blocks :element-type '(unsigned-byte 64) :initial-element 0))
         (defparameter ,s-counts (make-array 5 :element-type '(unsigned-byte 32) :initial-element 0))
         (defparameter ,s-nfuncs 0)
         (defparameter ,s-nvis 0)
         (defparameter ,s-whead 0)
         (defparameter ,s-wtail 0)
         (defparameter ,s-tgt 0)
         (defparameter ,s-sat 0)

         (defun ,fn-classify (insn ipc)
           "Declaratively classify one guest word INSN at IPC -> +disc-kind-*+ (sets LAST-TGT on static branch/call)."
           (declare (type ,wt insn) (type u64 ipc) (ignorable ipc))
           (let ((tgt 0)
                 (ix (,decode insn)))
             (declare (type u64 tgt) (type (signed-byte 32) ix))
             (when (< ix 0) (return-from ,fn-classify +disc-kind-invalid+))
             (let ((kind (case ix
                           ,@cases
                           (t +disc-kind-other+))))
               (declare (type u8 kind))
               (setq ,s-tgt tgt)
               kind)))

         (defun ,fn-begin ()
           "Reset all discovery tables and counters before feeding seeds."
           (setq ,s-nfuncs 0 ,s-nvis 0 ,s-whead 0 ,s-wtail 0 ,s-tgt 0 ,s-sat 0)
           (dotimes (i 5) (setf (aref ,s-counts i) 0))
           (dotimes (i ,fn-ht-sz) (setf (aref ,s-fn-ht i) 0))
           (dotimes (i ,vis-ht-sz) (setf (aref ,s-vis-ht i) 0))
           nil)

         (defun ,fn-sat-p ()
           "True when any discovery capacity (max-funcs or max-blocks) was saturated."
           (/= ,s-sat 0))

         (defun ,fn-valid-p (addr text-lo text-hi)
           (declare (type u64 addr text-lo text-hi))
           (and (>= addr text-lo) (< addr text-hi) (>= (- text-hi addr) ,ib)
                (= (logand addr ,align-mask) 0)))

         (defun ,fn-has-func (addr)
           (declare (type u64 addr))
           (let ((key (wrap 64 (+ addr 1)))
                 (idx (logand (ash (wrap 64 (* addr #x9E3779B97F4A7C15)) ,(- (integer-length (1- fn-ht-sz)) 64))
                              ,(1- fn-ht-sz))))
             (declare (type u64 key) (type u32 idx))
             (when (= key 0) (return-from ,fn-has-func nil))
             (dotimes (probe ,fn-ht-sz nil)
               (let ((cur (aref ,s-fn-ht idx)))
                 (declare (type u64 cur))
                 (when (= cur key) (return t))
                 (when (= cur 0) (return nil))
                 (setq idx (logand (+ idx 1) ,(1- fn-ht-sz)))))))

         (defun ,fn-add-func (addr src text-lo text-hi)
           (declare (type u64 addr text-lo text-hi) (type u8 src))
           (unless (,fn-valid-p addr text-lo text-hi) (return-from ,fn-add-func nil))
           (let ((key (wrap 64 (+ addr 1)))
                 (idx (logand (ash (wrap 64 (* addr #x9E3779B97F4A7C15)) ,(- (integer-length (1- fn-ht-sz)) 64))
                              ,(1- fn-ht-sz))))
             (declare (type u64 key) (type u32 idx))
             (when (= key 0) (return-from ,fn-add-func nil))
             (dotimes (probe ,fn-ht-sz nil)
               (let ((cur (aref ,s-fn-ht idx)))
                 (declare (type u64 cur))
                 (when (= cur key) (return nil))
                 (when (= cur 0)
                   (when (>= ,s-nfuncs ,max-funcs)
                     (setq ,s-sat 1)
                     (return nil))
                   (setf (aref ,s-fn-ht idx) key
                         (aref ,s-funcs ,s-nfuncs) addr
                         (aref ,s-fsrc ,s-nfuncs) src
                         (aref ,s-counts src) (+ (aref ,s-counts src) 1))
                   (setq ,s-nfuncs (+ ,s-nfuncs 1))
                   (return t))
                 (setq idx (logand (+ idx 1) ,(1- fn-ht-sz)))))))

         (defun ,fn-vis-p (addr)
           (declare (type u64 addr))
           (let ((key (wrap 64 (+ addr 1)))
                 (idx (logand (ash (wrap 64 (* addr #x9E3779B97F4A7C15)) ,(- (integer-length (1- vis-ht-sz)) 64))
                              ,(1- vis-ht-sz))))
             (declare (type u64 key) (type u32 idx))
             (when (= key 0) (return-from ,fn-vis-p nil))
             (dotimes (probe ,vis-ht-sz nil)
               (let ((cur (aref ,s-vis-ht idx)))
                 (declare (type u64 cur))
                 (when (= cur key) (return t))
                 (when (= cur 0) (return nil))
                 (setq idx (logand (+ idx 1) ,(1- vis-ht-sz)))))))

         (defun ,fn-mark-vis (addr)
           "Mark ADDR visited in fixed VIS-HT -> T if newly marked, NIL if already visited or saturated."
           (declare (type u64 addr))
           (let ((key (wrap 64 (+ addr 1)))
                 (idx (logand (ash (wrap 64 (* addr #x9E3779B97F4A7C15)) ,(- (integer-length (1- vis-ht-sz)) 64))
                              ,(1- vis-ht-sz))))
             (declare (type u64 key) (type u32 idx))
             (when (= key 0) (return-from ,fn-mark-vis nil))
             (dotimes (probe ,vis-ht-sz nil)
               (let ((cur (aref ,s-vis-ht idx)))
                 (declare (type u64 cur))
                 (when (= cur key) (return nil))
                 (when (= cur 0)
                   (when (>= ,s-nvis ,max-blocks)
                     (setq ,s-sat 1)
                     (return nil))
                   (setf (aref ,s-vis-ht idx) key)
                   (setq ,s-nvis (+ ,s-nvis 1))
                   (return t))
                 (setq idx (logand (+ idx 1) ,(1- vis-ht-sz)))))))

         (defun ,fn-push-work (addr text-lo text-hi)
           "Deduplicated enqueue: mark ADDR visited before pushing so worklist never holds duplicates."
           (declare (type u64 addr text-lo text-hi))
           (when (and (,fn-valid-p addr text-lo text-hi) (,fn-mark-vis addr))
             (if (< ,s-wtail ,max-blocks)
                 (progn
                   (setf (aref ,s-work ,s-wtail) addr)
                   (setq ,s-wtail (+ ,s-wtail 1)))
                 (setq ,s-sat 1)))
           nil)

         (defun ,fn-drain-cfg (text-lo text-hi)
           "Bounded BFS over static calls, branches, and fall-throughs within [TEXT-LO, TEXT-HI)."
           (declare (type u64 text-lo text-hi))
           (loop while (< ,s-whead ,s-wtail) do
             (let ((cur (aref ,s-work ,s-whead))
                   (first-p 1))
               (declare (type u64 cur) (type u8 first-p))
               (setq ,s-whead (+ ,s-whead 1))
               (loop while (,fn-valid-p cur text-lo text-hi) do
                 (when (and (= first-p 0) (not (,fn-mark-vis cur))) (return))
                 (setq first-p 0)
                 (let* ((w (,fetch cur))
                        (k (,fn-classify w cur))
                        (tgt ,s-tgt)
                        (next (wrap 64 (+ cur ,ib))))
                   (declare (type ,wt w) (type u8 k) (type u64 tgt next))
                   (cond
                     ((= k +disc-kind-invalid+)
                      (return))
                     ((= k +disc-kind-call+)
                      (when (,fn-add-func tgt +disc-src-call+ text-lo text-hi)
                        (,fn-push-work tgt text-lo text-hi))
                      (when (<= next cur) (return))
                      (setq cur next))
                     ((= k +disc-kind-cond-call+)
                      (when (,fn-add-func tgt +disc-src-call+ text-lo text-hi)
                        (,fn-push-work tgt text-lo text-hi))
                      (when (<= next cur) (return))
                      (setq cur next))
                     ((= k +disc-kind-branch+)
                      (,fn-push-work tgt text-lo text-hi)
                      (return))
                     ((= k +disc-kind-cond-br+)
                      (,fn-push-work tgt text-lo text-hi)
                      (when (<= next cur) (return))
                      (setq cur next))
                     ((= k +disc-kind-ret+)
                      (return))
                     (t
                      (when (<= next cur) (return))
                      (setq cur next)))))))
           nil)

         (defun ,fn-seed (addr text-lo text-hi)
           "Add one explicit seed entrypoint ADDR in [TEXT-LO, TEXT-HI)."
           (declare (type u64 addr text-lo text-hi))
           (when (,fn-add-func addr +disc-src-seed+ text-lo text-hi)
             (,fn-push-work addr text-lo text-hi))
           nil)

         (defun ,fn-rtti-seed (addr text-lo text-hi)
           "Add one RTTI vtable method entrypoint ADDR in [TEXT-LO, TEXT-HI)."
           (declare (type u64 addr text-lo text-hi))
           (when (,fn-add-func addr +disc-src-rtti+ text-lo text-hi)
             (,fn-push-work addr text-lo text-hi))
           nil)

         (defun ,fn-run (text-lo text-hi)
           "Drain static CFG BFS and run unvisited DEFABI prologue scan over [TEXT-LO, TEXT-HI) -> count."
           (declare (type u64 text-lo text-hi))
           (,fn-drain-cfg text-lo text-hi)
           (let* ((rem (logand text-lo ,align-mask))
                  (addr (if (= rem 0) text-lo (wrap 64 (+ text-lo (- ,ib rem)))))
                  (at-boundary 1))
             (declare (type u64 rem addr) (type u8 at-boundary))
             (when (or (= rem 0) (> addr text-lo))
               (loop while (and (< addr text-hi) (>= (- text-hi addr) ,ib)) do
                 (if (,fn-vis-p addr)
                     (let* ((w (,fetch addr))
                            (k (,fn-classify w addr)))
                       (declare (type ,wt w) (type u8 k))
                       (setq at-boundary (if (or (= k +disc-kind-ret+) (= k +disc-kind-branch+)
                                                 (= k +disc-kind-invalid+))
                                             1 0)))
                     (let* ((w (,fetch addr))
                            (k (,fn-classify w addr)))
                       (declare (type ,wt w) (type u8 k))
                       (cond
                         ((or (= k +disc-kind-prologue+)
                              (and (= k +disc-kind-sp-sub+) (= at-boundary 1) (= ,s-sat 0)))
                          (when (,fn-add-func addr +disc-src-prologue+ text-lo text-hi)
                            (,fn-push-work addr text-lo text-hi)
                            (,fn-drain-cfg text-lo text-hi))
                          (setq at-boundary 0))
                         ((or (= k +disc-kind-ret+) (= k +disc-kind-branch+) (= k +disc-kind-invalid+))
                          (setq at-boundary 1))
                         (t
                          (setq at-boundary 0)))))
                 (let ((next (wrap 64 (+ addr ,ib))))
                   (declare (type u64 next))
                   (when (<= next addr) (return))
                   (setq addr next)))))
           ,s-nfuncs)))))

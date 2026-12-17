;;;; frontflow.lisp - the generic front's branches with a delay slot: a condition to cover, the target static.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A guest with a branch delay slot (DEFCONTROL :delay 1: MIPS) writes no next pc a pair holds: a taken
;;;; branch writes the place after the slot (:nnpc) and the taken flag (:taken), and a branch-likely not
;;;; taken skips its slot (core's NULLIFY, flow.lisp). The recompiler does not compute those places: it
;;;; jumps. So the generic front (front.lisp, GUEST-EFFECTS) reads such an instruction's control writes
;;;; as one goal, read from DEFCONTROL alone (GUEST-BRANCH-FOLD):
;;;;
;;;;   ((:branch T delay likely) . (b2i C))
;;;;
;;;; C the condition, T the target. The fold is exact, by the forms symexec gives (no proof is needed):
;;;;
;;;;   - nnpc is (if C T nnpc) (or T: C is true), and the taken flag (if C 1 taken) (or 1), the same C;
;;;;   - a NULLIFY, when there is one, is (if C :none (nullify)): the slot runs only where C holds
;;;;     (LIKELY true);
;;;;   - the next pc is the step's default (DEFCONTROL's pc + insn-bytes), and the reads of pc, npc, nnpc
;;;;     and taken symexec records are only reads;
;;;;   - a call of the ISA's own in T (the VR4300's VR4300-PC-TARGET: a 64-bit target as its 32-bit pc
;;;;     slot, refused in an HLE build where it is not sign-extended) has its effect where T is taken, and
;;;;     nowhere else. Symexec follows such a call and NULLIFY as effects a test guards (*GUARDED-EFFECTS*);
;;;;   - T is static: it reads the pc, the fields and constants, and no register. The translator computes it
;;;;     when it translates (a call in it too, on the guest's own function: a call that raises there leaves
;;;;     the branch to the interpreter), and the plan is C's alone: a SETcc (0 or 1) the glue tests.
;;;;
;;;; A target that reads a register (MIPS's jr, jalr) is not folded: it stays a write the pair cannot take,
;;;; and its refusal says why. The rest of the instruction's writes (a link register) are planned as any
;;;; other. The condition's plan is proved by SAT against (b2i C) (PROVE-WRITE, a :branch target of 32
;;;; bits) and sampled against it (VERIFY-PLANS's :values). What the recompiler does with the goal (the
;;;; slot after the branch, its NULLIFY skip) is its glue's, from the control goals (glue.lisp).

(in-package :isel)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(guest-control-guards guest-branch-fold guest-branch-target-p guest-branch-values guest-branch-clobbered)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun guest-branch-target-p (target)
    "is TARGET a branch goal's ((:branch T delay likely) or a register jump's (:jump-reg delay),
     GUEST-BRANCH-FOLD)?"
    (and (consp target) (member (car target) '(:branch :jump-reg)) t))

  (defun flow-place-name (place)
    "the accessor's name (a string) of a place form (accessor cpu), else nil"
    (and (consp place) (symbolp (car place)) (symbol-name (car place))))

  (defun flow-control-names (ctrl)
    "the accessor names (strings) of DEFCONTROL CTRL's pc, npc, nnpc and taken places"
    (remove nil (mapcar (lambda (k) (flow-place-name (getf ctrl k))) '(:pc :npc :nnpc :taken))))

  (defun flow-calls (x)
    "the calls (f cpu ...) in X, each once"
    (let ((out nil))
      (labels ((walk (y)
                 (when (and (consp y) (not (eq (car y) 'quote)))
                   (when (and (symbolp (car y)) (eq (second y) 'cpu) (consp (cdr y)))
                     (pushnew y out :test #'equal))
                   (when (listp (cdr y)) (mapc #'walk (cdr y))))))
        (walk x))
      out))

  (defun guest-control-guards (isa w)
    "for an ISA with a delay slot: the effect names (strings) symexec should follow as guarded effects
     (*GUARDED-EFFECTS*) in W (its writes), NULLIFY and each call of the ISA's that the value of nnpc
     makes, when W holds them as values it cannot follow; nil otherwise"
    (let ((ctrl (find-control isa nil)))
      (when (and ctrl (eql (getf ctrl :delay) 1))
        (let* ((nnpc (cdr (assoc (list :place (getf ctrl :nnpc)) w :test #'equal)))
               (calls (mapcar (lambda (c) (symbol-name (car c))) (flow-calls nnpc)))
               (out nil))
          (dolist (p w (nreverse out))
            (let ((place (car p)))
              (when (and (consp place) (eq (car place) :effect) (eq (cdr p) :unknown) (symbolp (second place)))
                (let ((n (symbol-name (second place))))
                  (when (or (string= n "NULLIFY") (member n calls :test #'string=))
                    (pushnew n out :test #'string=))))))))))

  (defun flow-reads-state-p (x control-names)
    "does X read state other than the control places named CONTROL-NAMES (strings): a register, a slot
     or a place of another name?"
    (cond ((atom x) nil)
          ((eq (car x) 'quote) nil)
          ((member (car x) '(:reg :rf :slot :fpr :flag)) t)
          ((and (symbolp (car x)) (eq (second x) 'cpu) (null (cddr x)))
           (not (member (symbol-name (car x)) control-names :test #'string=)))
          (t (some (lambda (y) (flow-reads-state-p y control-names)) (cdr x)))))

  (defun guest-branch-fold (isa w)
    "W (GUEST-EFFECTS's symexec writes) of an ISA with a delay slot with its control writes folded into one
     branch goal ((:branch T 1 likely) . (b2i C)) (header); W itself when it writes no nnpc; a string, the
     reason, when it writes the control otherwise"
    (let* ((ctrl (find-control isa nil))
           (names (flow-control-names ctrl))
           (nnpc-place (getf ctrl :nnpc))
           (taken-place (getf ctrl :taken))
           (npc-place (getf ctrl :npc))
           (def-npc (let ((d (guest-default-npc isa)))
                    (if *sx-control* (guest-static-pc isa d) d)))
           (nnpc (assoc (list :place nnpc-place) w :test #'equal)))
      (when (or (null nnpc) (not (eql (getf ctrl :delay) 1)))
        (return-from guest-branch-fold w))
      (let* ((v (cdr nnpc))
             (conditional (and (consp v) (eq (car v) 'if) (= (length v) 4) (equal (fourth v) nnpc-place)))
             (c (if conditional (second v) t))
             (target (if conditional (third v) v))
             (calls (flow-calls target))
             (likely nil)
             (out nil))
        (when (or (eq v :unknown) (mentions-p v '(:unknown)))
          (return-from guest-branch-fold "a next pc symexec cannot follow"))
        (when (and conditional (flow-reads-state-p target names))
          (return-from guest-branch-fold "a branch target that reads a register under a condition"))
        (when (and (not conditional) (consp v) (eq (car v) 'if))
          (return-from guest-branch-fold "a next pc after the slot that is not one static target under one condition"))
        (dolist (p w)
          (let ((place (car p)) (x (cdr p)))
            (cond ((eq p nnpc))
                  ;; the taken flag: set where C holds
                  ((and taken-place (equal place (list :place taken-place)))
                   (unless (or (and (eq c t) (eql x 1))
                               (equal x `(if ,c 1 ,taken-place)))
                     (return-from guest-branch-fold "a taken flag that is not the branch's condition")))
                  ;; the next pc: the step's default
                  ((equal place (list :place npc-place))
                   (unless (equal x def-npc)
                     (return-from guest-branch-fold "a next pc other than the step's")))
                  ((and (consp place) (eq (car place) :effect) (symbolp (second place)))
                   (let ((n (symbol-name (second place))))
                     (cond
                       ;; a read of a control place, recorded as a call
                       ((and (member n names :test #'string=)
                             (or (equal x (list (second place) 'cpu)) (eq x :unknown))))
                       ;; the slot skipped where C does not hold
                       ((string= n "NULLIFY")
                        (if (and conditional (consp x) (eq (car x) 'if) (equal (second x) c)
                                 (eq (third x) :none) (consp (fourth x)))
                            (setq likely t)
                            (return-from guest-branch-fold "a NULLIFY that is not the branch's")))
                       ;; a call of the target's, done where the branch is taken
                       ((let ((call (if (and conditional (consp x) (eq (car x) 'if) (equal (second x) c)
                                             (eq (fourth x) :none))
                                        (third x)
                                        (and (not conditional) x))))
                          (and call (member call calls :test #'equal))))
                       (t (push p out)))))
                  (t (push p out)))))
        (cons (if (flow-reads-state-p target names)
                  ;; a register jump (MIPS's jr, jalr): the target is the plan's value, the jump the glue's
                  (cons (list :jump-reg 1) target)
                  (cons (list :branch target 1 likely) (if (eq c t) 1 `(b2i ,c))))
              (nreverse out)))))

  (defun guest-branch-clobbered (targets)
    "the slots a branch goal among TARGETS leaves to the glue, not compared by the samples: the next pc
     (a branch-likely not taken skips its slot, NULLIFY)"
    (and (some #'guest-branch-target-p targets) (list 'npc)))

  (defun guest-branch-values (isa insn assume targets &key slots files extra-readers (carried 0))
    "((target . condition) ...) for each branch goal among TARGETS, its condition (b2i C) in the pair's terms
     under ASSUME (GUEST-EFFECTS): what VERIFY-PLANS's :values holds its plan to"
    (when (some #'guest-branch-target-p targets)
      (let ((effects (guest-effects isa insn assume :memory-model #'identity :slots slots :files files
                                                    :extra-readers extra-readers :carried carried)))
        (unless (eq effects :fail)
          (loop for e in effects when (and (guest-branch-target-p (car e)) (member (car e) targets :test #'equal))
                  collect e))))))

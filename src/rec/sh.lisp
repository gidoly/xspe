;;;; sh.lisp - shared SuperH recompiler glue for machines using the auto pair.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded automatically by src/rec/files.cmake for every machine naming
;;;; XSPE_MACHINE_REC sh. Uses the zero-file automatic pair (XSPE_AUTO_PAIR_shx86
;;;; in cmake/pairplans.cmake) so every native SuperH translation (ALU, FPU,
;;;; direct RAM loads, non-delayed and delayed branches, register jumps) comes
;;;; directly from DEFSH semantics with SAT proofs and zero hand-written
;;;; translations.

(in-package :rec)

(defun rec-nnpc-off ()
  "Byte offset of sh-nnpc in ISA.SH:SH for REC-NPC-SYNC and delay-slot branches."
  (slot-offset isa.sh::sh isa.sh::nnpc))

(defun rec-taken-off ()
  "Byte offset of sh-taken in ISA.SH:SH for delay-slot branch fallbacks."
  (slot-offset isa.sh::sh isa.sh::taken))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-sh-branch-target-of (variant)
    "Return the (:branch ...) or (:jump-reg ...) target in VARIANT, or nil."
    (car (find-if (lambda (w) (isel:guest-branch-target-p (car w))) (third variant))))

  (defun rec-sh-code-watch ()
    "Find a machine DEFINE-CODE-WATCH entry for a SuperH machine in this build, or nil."
    (car core::*code-watches*))

  (defun rec-sh-variant-ok-p (variant)
    "Keep SAT-proved SH-4 register, FPU, RAM-load, guarded RAM-store, trap, and non-likely branch variants."
    (every (lambda (w)
             (let ((t0 (car w)))
               (or (member (car t0) '(:gpr :gpr-then :rf :slot :field :trap))
                   (and (eq (car t0) :store) (rec-sh-code-watch) (find :trap (third variant) :key #'caar))
                   (equal t0 '(:jump-reg 1))
                   (and (eq (car t0) :branch)
                        (member (third t0) '(0 1))
                        (null (fourth t0))))))
           (third variant)))

  (defun rec-sh-rewrite-variant (variant)
    "Lower frontflow :branch / :jump-reg goals into gen.lisp :goal / :slot targets."
    (let ((out nil))
      (dolist (w (third variant))
        (let ((t0 (car w)) (plan (cdr w)))
          (cond ((equal t0 '(:jump-reg 1))
                 (push (cons (list :slot 'isel::nnpc 32) plan) out))
                ((and (eq (car t0) :branch) (eql (third t0) 0))
                 (push (cons (list :goal 'isel::npc 32 (second t0)) plan) out))
                ((and (eq (car t0) :branch) (eql (third t0) 1))
                 (push (cons (list :goal 'isel::nnpc 32 (second t0)) plan) out)
                 ;; Conditional delayed branches (BT/S, BF/S) also record taken for fallback delay slots
                 (unless (equal plan '(:leaf 1))
                   (push (cons (list :goal 'isel::taken 8 1) plan) out)))
                (t (push w out)))))
      (list* (first variant) (second variant) (nreverse out) (cdddr variant))))

  (defun rec-sh-raw-plans ()
    "Filtered declarative SH-4 x86-64 plans before branch-goal rewriting."
    (loop for (name . variants) in (rec-host-tilings 'isa.sh::sh4 'isa.sh::sh)
          for kept = (remove-if-not #'rec-sh-variant-ok-p variants)
          when kept collect (cons name kept)))

  (defun rec-sh-plans ()
    "Filtered declarative SH-4 x86-64 plans ready for DEFINE-REC-EMITTERS."
    (loop for (name . variants) in (rec-sh-raw-plans)
          collect (cons name (mapcar #'rec-sh-rewrite-variant variants))))

  (defun rec-sh-branch-entries ()
    "((index kind target-form insn) ...) for every SAT-proved SH-4 branch:
     kind 1 = delay-0 static (BT/BF), 2 = delay-1 uncond static (BRA/BSR),
     3 = delay-1 cond static (BT/S, BF/S), 4 = delay-1 indirect (JMP/JSR/RTS/BRAF/BSRF)."
    (let ((out nil))
      (dolist (entry (rec-sh-raw-plans) (nreverse out))
        (let* ((name (car entry))
               (v (first (cdr entry)))
               (bt (rec-sh-branch-target-of v)))
          (when bt
            (let* ((insn (core:find-insn 'isa.sh::sh4 name))
                   (idx (core::insn-index insn))
                   (w (find bt (third v) :key #'car :test #'equal))
                   (kind (cond ((eq (car bt) :jump-reg) 4)
                               ((eql (third bt) 0) 1)
                               ((equal (cdr w) '(:leaf 1)) 2)
                               (t 3))))
              (push (list idx kind (and (eq (car bt) :branch) (second bt)) insn) out)))))))

  (defun rec-sh-slot-native-indices ()
    "Decoded indices of non-branch native SH-4 instructions safe to run natively in a delay slot."
    (let ((out nil))
      (dolist (entry (rec-sh-raw-plans) (nreverse out))
        (let* ((name (car entry))
               (variants (cdr entry))
               (insn (core:find-insn 'isa.sh::sh4 name)))
          (when (and (not (some #'rec-sh-branch-target-of variants))
                     (not (rec-sh-body-mentions-p (core::insn-body insn) '("OP-PC" "SLOT-ILLEGAL"))))
            (push (core::insn-index insn) out))))))

  (defun rec-sh-slot-guarded-indices ()
    "Subset of REC-SH-SLOT-NATIVE-INDICES whose plans carry a :trap or seed guard."
    (let ((out nil))
      (dolist (entry (rec-sh-raw-plans) (nreverse out))
        (let* ((name (car entry))
               (variants (cdr entry))
               (insn (core:find-insn 'isa.sh::sh4 name)))
          (when (and (not (some #'rec-sh-branch-target-of variants))
                     (not (rec-sh-body-mentions-p (core::insn-body insn) '("OP-PC" "SLOT-ILLEGAL")))
                     (some (lambda (v)
                             (or (second v)
                                 (find :trap (third v) :key #'caar)))
                           variants))
            (push (core::insn-index insn) out))))))

  (defun rec-sh-body-mentions-p (form names)
    "True when FORM contains any symbol whose name is in NAMES."
    (cond ((symbolp form) (member (symbol-name form) names :test #'string=))
          ((consp form) (or (rec-sh-body-mentions-p (car form) names)
                            (rec-sh-body-mentions-p (cdr form) names)))
          (t nil)))

  (defun rec-sh-end-indices ()
    "Decoded SH-4 instruction indices that end a basic block (control flow, SR write, stop, syscall)."
    (loop for i in (core::isa-insn-list 'isa.sh::sh4)
          when (rec-sh-body-mentions-p (core::insn-body i)
                                       '("BRANCH-TO" "BRANCH-NOW" "SET-SR" "SH-STOP" "SYSCALL" "NOT-DESCRIBED"))
            collect (core::insn-index i)))

  (defun rec-sh-no-slot-indices ()
    "Decoded SH-4 instruction indices that are illegal inside a delay slot (:no-slot)."
    (loop for i in (core::isa-insn-list 'isa.sh::sh4)
          when (rec-sh-body-mentions-p (core::insn-body i) '("SLOT-ILLEGAL"))
            collect (core::insn-index i)))

  (defun rec-sh-subst-target (form insn)
    "Compile-time form computing static branch target FORM from AT and INSN's decoded fields."
    (let* ((fields (core::insn-fields insn))
           (used (remove-if-not (lambda (f) (isel::mentions-p form (list (first f)))) fields))
           (body (subst 'at 'isel::pc form)))
      `(let ,(mapcar (lambda (f) `(,(first f) (ldb (byte ,(third f) ,(second f)) insn))) used)
         (wrap 32 ,body)))))

(defmacro define-rec-sh-emitters ()
  (let* ((cw (rec-sh-code-watch))
         (pkg (and cw (find-package (car cw))))
         (lines (and pkg (find-symbol "*CODE-LINES*" pkg)))
         (watch (and cw lines (list (getf (cdr cw) :base) (getf (cdr cw) :line-shift) lines))))
    `(progn
       ,@(when cw `((define-rec-lines-at ,(intern (car cw) :keyword))))
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setq *rec-gen-store-watch* ',watch))
       (define-rec-emitters :sh :isa isa.sh::sh4 :prefix rec :decode isa.sh::sh4-decode
         :plans (rec-sh-plans) :native-p t)
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (setq *rec-gen-store-watch* nil)))))

(define-rec-sh-emitters)

(defmacro define-rec-sh-tables ()
  (let* ((brs (rec-sh-branch-entries))
         (ends (rec-sh-end-indices))
         (noslot (rec-sh-no-slot-indices))
         (slotok (rec-sh-slot-native-indices))
         (slotgd (rec-sh-slot-guarded-indices)))
    `(progn
       (defun rec-sh-br-kind (insn)
         "0: non-branch, 1: BT/BF (delay 0), 2: BRA/BSR, 3: BT/S or BF/S, 4: JMP/JSR/RTS/BRAF/BSRF."
         (declare (type u32 insn))
         (case (isa.sh::sh4-decode insn)
           ,@(mapcar (lambda (b) `(,(first b) ,(second b))) brs)
           (t 0)))

       (defun rec-sh-br-target (insn at)
         "Static branch target address for INSN at AT (kinds 1, 2, 3), else 0."
         (declare (type u32 insn at))
         (case (isa.sh::sh4-decode insn)
           ,@(loop for b in brs
                   when (third b)
                     collect `(,(first b) ,(rec-sh-subst-target (third b) (fourth b))))
           (t 0)))

       (defun rec-sh-slot-native-p (insn)
         "True when INSN is a non-branch native instruction safe to run natively in a delay slot."
         (declare (type u32 insn))
         (case (isa.sh::sh4-decode insn)
           ((,@slotok) t)
           (t nil)))

       (defun rec-sh-slot-guarded-p (insn)
         "True when delay-slot native INSN has a :trap or seed guard."
         (declare (type u32 insn))
         (case (isa.sh::sh4-decode insn)
           ((,@slotgd) t)
           (t nil)))

       (defun rec-sh-no-slot-p (insn)
         "True when INSN is illegal in a delay slot (unknown opcode or :no-slot)."
         (declare (type u32 insn))
         (let ((idx (isa.sh::sh4-decode insn)))
           (declare (type s32 idx))
           (or (< idx 0)
               (case idx
                 ((,@noslot) t)
                 (t nil)))))

       (defun rec-ends-block-p (insn)
         "True when INSN ends a basic block (control flow, SR write, stop, syscall, unknown opcode)."
         (declare (type u32 insn))
         (let ((idx (isa.sh::sh4-decode insn)))
           (declare (type s32 idx))
           (or (< idx 0)
               (case idx
                 ((,@ends) t)
                 (t nil))))))))

(define-rec-sh-tables)

(declaim (type u8 *rec-sh-br* *rec-sh-br-kind*)
         (type u32 *rec-sh-br-pc* *rec-sh-br-target*))
(defparameter *rec-sh-br* 0 "0: none, 1: delay-0 branch, 2: awaiting delay slot, 3: native slot done, 4: fallback slot done")
(defparameter *rec-sh-br-kind* 0)
(defparameter *rec-sh-br-pc* 0)
(defparameter *rec-sh-br-target* 0)

(defun rec-insn-bytes (insn) (declare (type u32 insn) (ignore insn)) 2)
(defun rec-block-begin (key)
  (declare (type u64 key) (ignore key))
  (setq *rec-sh-br* 0 *rec-sh-br-kind* 0 *rec-sh-br-pc* 0 *rec-sh-br-target* 0)
  (rec-begin)
  nil)

(defun rec-delay-branch-p (at insn)
  "True when INSN at AT is a SAT-proved delayed branch whose delay slot is legal."
  (declare (type u64 at) (type u32 insn))
  (and (>= (rec-sh-br-kind insn) 2)
       (let ((slot (rec-fetch (wrap 64 (+ at 2)))))
         (declare (type u32 slot))
         (not (or (rec-sh-no-slot-p slot) (rec-ends-block-p slot))))))

(defun rec-hook-p (insn) (declare (type u32 insn) (ignore insn)) nil)

(defun rec-outside-p (insn)
  "Delayed branches stay outside blocks unless paired with their legal delay slot (block.lisp)."
  (declare (type u32 insn))
  (>= (rec-sh-br-kind insn) 2))

(defun rec-count-one (insn)
  (declare (type u32 insn))
  (when (> (rec-sh-br-kind insn) 0)
    (rec-need-temps 1))
  (unless (rec-native insn nil)
    (rec-note-feat +rec-feat-fallback+))
  nil)

(defun rec-sh-emit-slot-state ()
  "Materialize exact SH-4 architectural delay-slot state before an interpreted delay slot."
  (rec-flush-dirty)
  (let ((r (rec-state-in (rec-nnpc-off) 32)))
    (declare (type u8 r))
    (rec-state-out (rec-npc-off) 32 r)
    (rec-temp-free r 255))
  (when (/= *rec-sh-br-kind* 3)
    (rec-store-state-imm (rec-taken-off) 8 1))
  (setq *rec-no-sync* 1)
  nil)

(defun rec-emit-one (at i insn)
  (declare (type u64 at) (type u32 i insn))
  (let ((kind (rec-sh-br-kind insn)))
    (declare (type u8 kind))
    (cond
      ;; Delay slot after a native delayed branch
      ((= *rec-sh-br* 2)
       (if (rec-sh-slot-native-p insn)
           (let ((guarded (rec-sh-slot-guarded-p insn))
                 (saved-tcold *rec-tcold-on*))
             (declare (type u8 saved-tcold))
             (when guarded
               (let ((r (rec-state-in (rec-nnpc-off) 32)))
                 (declare (type u8 r))
                 (rec-state-out (rec-npc-off) 32 r)
                 (rec-temp-free r 255))
               (when (/= *rec-sh-br-kind* 3)
                 (rec-store-state-imm (rec-taken-off) 8 1))
               (setq *rec-tcold-on* 0 *rec-slot-exit* 1))
             (let ((ok (rec-native insn t)))
               (when guarded
                 (setq *rec-tcold-on* saved-tcold *rec-slot-exit* 0 *rec-no-sync* 0))
               (if ok
                   (progn
                     (setq *rec-sh-br* 3)
                     (cond ((= *rec-sh-br-kind* 2) (rec-note-exit-1 *rec-sh-br-target*))
                           ((= *rec-sh-br-kind* 3) (rec-note-exit-2 *rec-sh-br-target* (wrap 32 (+ *rec-sh-br-pc* 4))))
                           (t (setq *rec-exit-ntargets* 0 *rec-exit-target0* 0 *rec-exit-target1* 0)))
                     t)
                   (progn
                     (rec-sh-emit-slot-state)
                     (rec-emit-fallback at i insn)
                     (when (= *rec-chain* 1)
                       (rec-emit-chain-add-native *rec-native-before*))
                     (rec-exit-with (+ i 1))
                     (setq *rec-sh-br* 4)
                     nil))))
           (progn
             (rec-sh-emit-slot-state)
             (rec-emit-fallback at i insn)
             (when (= *rec-chain* 1)
               (rec-emit-chain-add-native *rec-native-before*))
             (rec-exit-with (+ i 1))
             (setq *rec-sh-br* 4)
             nil)))
      ;; Non-delayed conditional branch (BT, BF)
      ((= kind 1)
       (let ((target (rec-sh-br-target insn (wrap 32 at)))
             (fall (wrap 32 (+ at 2))))
         (declare (type u32 target fall))
         (rec-store-state-imm (rec-npc-off) 32 fall)
         (if (rec-native insn t)
             (progn
               (setq *rec-sh-br* 1 *rec-sh-br-kind* 1 *rec-sh-br-pc* (wrap 32 at) *rec-sh-br-target* target)
               (rec-note-exit-2 target fall)
               t)
             (progn (rec-emit-fallback at i insn) nil))))
      ;; Delayed static or indirect branch (BRA, BSR, BT/S, BF/S, BRAF, BSRF, JMP, JSR, RTS)
      ((>= kind 2)
       (let ((target (if (= kind 4) 0 (rec-sh-br-target insn (wrap 32 at))))
             (fall (wrap 32 (+ at 4))))
         (declare (type u32 target fall))
         (when (= kind 3)
           (rec-store-state-imm (rec-nnpc-off) 32 fall)
           (rec-store-state-imm (rec-taken-off) 8 0))
         (if (rec-native insn t)
             (progn
               (setq *rec-sh-br* 2 *rec-sh-br-kind* kind *rec-sh-br-pc* (wrap 32 at) *rec-sh-br-target* target)
               t)
             (progn (rec-emit-fallback at i insn) nil))))
      ;; Straight-line instruction
      (t
       (if (rec-native insn t)
           t
           (progn (rec-emit-fallback at i insn) nil))))))

(defun rec-insn-done (insn fallback) (declare (type u32 insn fallback) (ignore insn fallback)) nil)
(defun rec-block-end-sync (at) (declare (type u64 at) (ignore at)) nil)
(defun rec-block-counted (n) (declare (type u32 n)) n)

(defun rec-block-end-pc (at)
  "Finalize PC/NPC/NNPC/TAKEN after a native branch so block chaining and C exits see exact SH-4 state."
  (declare (type u64 at) (ignore at))
  (cond ((or (= *rec-sh-br* 1) (= *rec-sh-br* 3))
         (when (= *rec-sh-br* 3)
           (rec-store-state-imm (rec-taken-off) 8 0))
         (let ((r (rec-state-in (if (= *rec-sh-br* 1) (rec-npc-off) (rec-nnpc-off)) 32)))
           (declare (type u8 r))
           (rec-state-out (rec-pc-off) 32 r)
           (rec-emit-end-pc-step r 2 0)
           (rec-state-out (rec-npc-off) 32 r)
           (rec-state-out (rec-nnpc-off) 32 r)
           (rec-temp-free r 255))
         t)
        ((= *rec-sh-br* 4) t)
        (t nil)))

;;;; a64.lisp - A64 host-neutral recompiler glue: emitters, state, step entries and run loops.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The host-neutral glue of the A64 guest (src/isa/a64, the models el0 and
;;;; a78c: a program at EL0 under Horizon), paired with its derived register
;;;; map (define-auto-regmap): its DEFINE-REC-GUEST (guest.lisp), its fetch,
;;;; step body and run loops; the rest of src/rec is guest-neutral
;;;; (docs/rec.md, "A64").
;;;;
;;;; The PowerPC's glue (ppc.lisp) is its model: one instruction set of
;;;; words, so blocks keyed by their address alone, translated by one host
;;;; thread at a time and run by several (Horizon's threads on host threads),
;;;; linked through their cells. What differs is memory: A64's is the wide
;;;; space (DEFMEM :space 39), which a block reads at [membase + address]
;;;; with the base of the wide space in membase (DEFINE-REC-WIDE-SPACE,
;;;; space.lisp; host-code-run-wide), each address masked to the space's bits
;;;; by its plan, as the interpreter masks it.
;;;;
;;;; (rec-run cpu stop max) is a drop-in for (a64-run cpu stop max)
;;;; (src/isa/a64/exec.lisp): run until pc = STOP, an exception is pending, or
;;;; MAX instructions ran -> the number run. Horizon's OS-RUN
;;;; (src/os/horizon/kernel/thread.lisp: a thread's code, up to an SVC, a
;;;; fault or a jump to 0) is redefined here to run it. An SVC (Horizon's,
;;;; or the nn hooks' trap) raises :syscall in its interpreter entry, which
;;;; leaves the block with the SVC counted and the pc on it, as a64-run
;;;; leaves it, so the kernel answers it between two runs.
;;;;
;;;; The a57 model (the Switch's lle: EL0 to EL3, the MMU, interrupts between
;;;; two instructions) is declared through the same DEFINE-REC-GUEST with
;;;; :keyed, :step-pos, :stop-p and :link-ctx (following PS3 LLE in ppc.lisp),
;;;; keyed on (pc, pa-page, ns). Its loads and stores of plain memory are plans
;;;; as el0's are, through the pages that the MMU keeps (src/isa/arm/a64/mmu.lisp);
;;;; the rest goes through the interpreter's own access functions (a64-read,
;;;; a64-write).

(in-package :rec)

;; the guest's names (its state, decoder and interpreter) in REC
(eval-when (:compile-toplevel :load-toplevel :execute)
  (use-package :isa.a64 :rec))

(defmacro define-a64-space ()
  '(define-rec-wide-space isa.a64::a64))
(define-a64-space)

;;; ---- the emitters, from (rec-host-tilings 'a64 'a64) ----------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun a64-hook-p (insn)
    "no A64 instruction is a hook a run loop dispatches before a block: an SVC leaves its block by
     raising (the run returns with it pending)"
    (declare (ignore insn))
    nil)

  (defun a64-canon-calls-p (insn fns)
    "does INSN's canonical body call one of FNS?"
    (labels ((walk (x)
               (cond ((or (atom x) (eq (car x) 'quote)) nil)
                     ((member (car x) '(let let*))
                      (or (some (lambda (b) (and (consp b) (walk (second b)))) (second x))
                          (some #'walk (cddr x))))
                     ((and (symbolp (car x)) (member (car x) fns :test #'eq)) t)
                     (t (or (walk (car x)) (walk (cdr x)))))))
      (walk (isel::insn-canon insn))))

  (defun a64-canon-writes-place-p (insn accessors)
    "does INSN's canonical body contain a SETF to a place headed by one of ACCESSORS (or an AREF thereof), other than a
     system register whose write changes nothing before the next exception, ERET or MRS (SR-QUIET-WRITE-P)?"
    (labels ((place-hit (p)
               (and (consp p)
                    (not (and (eq (car p) 'aref) (symbolp (third p)) (isa.a64::sr-quiet-write-p (third p))))
                    (or (member (car p) accessors :test #'eq)
                        (and (eq (car p) 'aref) (consp (second p))
                             (member (caadr p) accessors :test #'eq)))))
             (walk (x)
               (cond ((or (atom x) (eq (car x) 'quote)) nil)
                     ((eq (car x) 'setf)
                      (loop for (p v) on (cdr x) by #'cddr
                            thereis (or (place-hit p) (walk p) (walk v))))
                     (t (or (walk (car x)) (walk (cdr x)))))))
      (walk (isel::insn-canon insn))))

  (defun a64-canon-always-raises-p (insn)
    "does every control-flow path of INSN's canonical body raise an exception?"
    (labels ((raises-forms (forms)
               (some #'raises-form forms))
             (raises-form (x)
               (cond ((or (atom x) (eq (car x) 'quote)) nil)
                     ((and (symbolp (car x)) (string= (symbol-name (car x)) "RAISE")) t)
                     ((eq (car x) 'progn) (raises-forms (cdr x)))
                     ((eq (car x) 'block) (raises-forms (cddr x)))
                     ((member (car x) '(let let*)) (raises-forms (cddr x)))
                     ((eq (car x) 'if) (and (raises-form (third x)) (raises-form (fourth x))))
                     ((eq (car x) 'cond)
                      (and (some (lambda (c) (and (consp c) (eq (car c) t))) (cdr x))
                           (every (lambda (c) (and (consp c) (raises-forms (cdr c)))) (cdr x))))
                     (t nil))))
      (raises-forms (isel::insn-canon insn))))

  (defun a64-canon-uses-fp-p (insn)
    "does INSN's canonical body read or write VREG (subject to CPACR/CPTR FP traps under a57)?"
    (labels ((walk (x)
               (cond ((or (atom x) (eq (car x) 'quote)) nil)
                     ((and (eq (car x) :rf) (eq (second x) 'isa.a64::vreg)) t)
                     ((eq (car x) 'isa.a64::a64-v) t)
                     (t (or (walk (car x)) (walk (cdr x)))))))
      (walk (isel::insn-canon insn))))

  (defun a64-canon-sys-change-p (insn)
    "under a57, does INSN write PSTATE, a system register, FPCR, wait/event, or flush TLB/code?
     Returns t, or the instruction's declared :end-guard prop (e.g. HINT WFI/WFE/SEV/SEVL), or nil."
    (when (or (a64-canon-writes-place-p insn '(isa.a64::a64-pstate isa.a64::a64-sr isa.a64::a64-fpcr
                                               isa.a64::a64-wait isa.a64::a64-event isa.a64::a64-warm-req))
              (a64-canon-calls-p insn (remove nil (list (find-symbol "A64-SET-PSTATE" :isa.a64)
                                                        (find-symbol "A64-ERET" :isa.a64)
                                                        (find-symbol "A64-TLB-FLUSH" :isa.a64)
                                                        (find-symbol "A64-TLB-SWITCH" :isa.a64)
                                                        (find-symbol "A64-TLB-SWITCH-LOWER" :isa.a64)
                                                        (find-symbol "A64-TLB-FLUSH-OTHERS" :isa.a64)
                                                        (find-symbol "A64-TLB-FLUSH-ASID" :isa.a64)
                                                        (find-symbol "A64-TLB-FLUSH-ASID-OTHERS" :isa.a64)
                                                        (find-symbol "A64-AT" :isa.a64)
                                                        (find-symbol "A64-DC-ZVA" :isa.a64)
                                                        (find-symbol "A64-SEND-EVENT" :isa.a64)
                                                        (find-symbol "A64-CODE-CHANGED" :isa.a64)
                                                        (find-symbol "CODE-LINE-GONE" :isa.a64)))))
      (or (getf (insn-props insn) :end-guard) t)))

  (defun a64-canon-mem-p (insn)
    "under a57, does INSN perform a guest memory access?"
    (a64-canon-calls-p insn (remove nil (list (find-symbol "A64-READ" :isa.a64)
                                              (find-symbol "A64-WRITE" :isa.a64)
                                              (find-symbol "A64-READ-Q" :isa.a64)
                                              (find-symbol "A64-WRITE-Q" :isa.a64)
                                              (find-symbol "A64-USER-READ" :isa.a64)
                                              (find-symbol "A64-USER-WRITE" :isa.a64)
                                              (find-symbol "A64-DC-ZVA" :isa.a64)
                                              (find-symbol "A64-BUS-READ8" :isa.a64)
                                              (find-symbol "A64-BUS-READ16" :isa.a64)
                                              (find-symbol "A64-BUS-READ32" :isa.a64)
                                              (find-symbol "A64-BUS-READ64" :isa.a64)
                                              (find-symbol "A64-BUS-WRITE8" :isa.a64)
                                              (find-symbol "A64-BUS-WRITE16" :isa.a64)
                                              (find-symbol "A64-BUS-WRITE32" :isa.a64)
                                              (find-symbol "A64-BUS-WRITE64" :isa.a64)))))

  (defun a64-ends-block-p (insn)
    "does INSN change the flow of control (writes npc or always raises), or under a57 change
     privileged/system/MMU/wait state?"
    (if (isa.a64::a64-has :el3)
        (rec-ends-or (and (or (rec-names-npc-p insn 'a64) (a64-canon-always-raises-p insn)) t)
                     (a64-canon-sys-change-p insn))
        (or (rec-names-npc-p insn 'a64) (rec-always-raises-p insn))))

  (defun a64-no-chain-p (insn)
    "under a57, an exit that always raises or changes EL/PSTATE/MMU/system state must not chain"
    (cond ((a64-canon-always-raises-p insn) t)
          (t (let ((sc (a64-canon-sys-change-p insn)))
               (cond ((eq sc t) t)
                     (sc (rec-ends-guard-form insn sc))
                     (t nil)))))))

(defmacro a64-step-body (fn)
  "Run one decoded A64 instruction. Under a57, exceptions are taken via A64-TAKE-RAISED and
   system/control changes leave the block; under el0, faults stay pending in A64-EXC."
  (multiple-value-bind (pc exc bytes) (rec-step-facts 'a64)
    (let* ((insn (find fn (isa-insn-list 'a64) :key #'insn-fn))
           (npc (rec-guest-place (getf (find-control 'a64) :npc) "npc (DEFCONTROL :npc)" 'a64))
           (el3-p (isa.a64::a64-has :el3)))
      (if el3-p
          (let* ((always-raises (and insn (a64-canon-always-raises-p insn)))
                 (names-npc (or (null insn) (rec-names-npc-p insn 'a64)))
                 (sys-change (and insn (a64-canon-sys-change-p insn)))
                 (mem-p (and insn (a64-canon-mem-p insn)))
                 (sys-leave (cond ((eq sys-change t) t)
                                  (sys-change (rec-ends-guard-form insn sys-change))
                                  (t nil)))
                 (leave-form (cond ((eq sys-leave t) t)
                                   ((and sys-leave mem-p) `(or ,sys-leave (rec-a57-mem-leave-p cpu)))
                                   (sys-leave sys-leave)
                                   (mem-p '(rec-a57-mem-leave-p cpu))
                                   (t nil))))
            (cond
              (always-raises
               `(progn
                  (setf ,npc (wrap 64 (+ ,pc ,bytes)))
                  (,fn cpu insn)
                  (when (/= ,exc 0) (isa.a64::a64-take-raised cpu insn))
                  t))
              ((not names-npc)
               `(let ((fallthrough (wrap 64 (+ ,pc ,bytes))))
                  (setf ,npc fallthrough)
                  (,fn cpu insn)
                  (if (/= ,exc 0)
                      (progn (isa.a64::a64-take-raised cpu insn) t)
                      (progn
                        (setf ,pc fallthrough)
                        ,leave-form))))
              (t
               `(let ((fallthrough (wrap 64 (+ ,pc ,bytes))))
                  (setf ,npc fallthrough)
                  (,fn cpu insn)
                  (if (/= ,exc 0)
                      (progn (isa.a64::a64-take-raised cpu insn) t)
                      (let ((next ,npc))
                        (setf ,pc next)
                        (or (/= next fallthrough) ,leave-form)))))))
          (let* ((icache-p (eq fn (insn-fn (find-insn 'a64 'isa.a64::sys))))
                 (always-raises (and insn (rec-always-raises-p insn)))
                 (names-npc (or (null insn) (rec-names-npc-p insn 'a64))))
            (cond
              (always-raises
               `(progn
                  (setf ,npc (wrap 64 (+ ,pc ,bytes)))
                  (,fn cpu insn)
                  t))
              (icache-p
               `(let ((fallthrough (wrap 64 (+ ,pc ,bytes))))
                  (setf ,npc fallthrough
                        (isa.a64::a64-code-gone cpu) 0)
                  (,fn cpu insn)
                  (if (/= ,exc 0)
                      t
                      (progn
                        (setf ,pc fallthrough)
                        (/= (isa.a64::a64-code-gone cpu) 0)))))
              ((not names-npc)
               `(let ((fallthrough (wrap 64 (+ ,pc ,bytes))))
                  (setf ,npc fallthrough)
                  (,fn cpu insn)
                  (if (/= ,exc 0)
                      t
                      (progn
                        (setf ,pc fallthrough)
                        nil))))
              (t
               `(let ((fallthrough (wrap 64 (+ ,pc ,bytes))))
                  (setf ,npc fallthrough)
                  (,fn cpu insn)
                  (if (/= ,exc 0)
                      t
                      (let ((next ,npc))
                        (setf ,pc next)
                        (/= next fallthrough)))))))))))

;;; ---- the state and the step entry ----------------------------------------------------

(defmacro define-a64-fetch-and-step ()
  (if (isa.a64::a64-has :el3)
      (let* ((cc-pkg (find-package :sys.nx.ccplex))
             (touch (and cc-pkg (find-symbol "*SOC-TOUCH-GEN*" cc-pkg)))
             (gic (and cc-pkg (find-symbol "*GIC*" cc-pkg)))
             (gic-irq (and cc-pkg (find-symbol "GIC-IRQ-OUT" cc-pkg)))
             (gic-fiq (and cc-pkg (find-symbol "GIC-FIQ-OUT" cc-pkg)))
             (cc-ok (and touch gic gic-irq gic-fiq)))
        `(progn
           (declaim (type u64 *rec-a57-pa-page* *rec-a57-touch0* *rec-a57-watch0* *rec-a57-prefix-end*)
                    (type u32 *rec-a57-dirty-pgn* *rec-a57-irq0* *rec-a57-fiq0*)
                    (type (simple-array u32 (512)) *rec-a57-dirty-pgs*)
                    (type u8 *rec-a57-ns* *rec-a57-direct* *rec-a57-code-dirty* *rec-a57-dirty-all*))
           (defparameter *rec-a57-pa-page* 0 "4 KiB physical page of the block currently being translated")
           (defparameter *rec-a57-prefix-end* 0
             "the pc a short block ends at (REC-STOP-P), 0 for a whole block (its page boundary ends it)")
           (defparameter *rec-a57-ns* 0 "security attribute (NS) of the page being translated")
           (defparameter *rec-a57-direct* 0 "1 when the page being translated is direct wide-space RAM")
           (defparameter *rec-a57-code-dirty* 0 "1 when a guest store or IC invalidated cached blocks")
           (defparameter *rec-a57-dirty-all* 0 "1 when all cached blocks must be dropped")
           (defparameter *rec-a57-dirty-pgn* 0 "queued dirty physical page buckets")
           (defparameter *rec-a57-dirty-pgs* (make-array 512 :element-type 'u32 :initial-element 0))
           (defparameter *rec-a57-touch0* 0)
           (defparameter *rec-a57-watch0* 0)
           (defparameter *rec-a57-irq0* 0)
           (defparameter *rec-a57-fiq0* 0)

           (defun rec-a57-mem-leave-p (cpu)
             "true when a memory instruction inside an a57 block must leave the block immediately"
             (declare (type a64 cpu))
             (or (/= *rec-a57-code-dirty* 0)
                 (/= (a64-interrupt-due-p cpu) 0)
                 (/= *a64-watch-n* *rec-a57-watch0*)
                 ,@(when cc-ok
                     `((/= ,touch *rec-a57-touch0*)
                       (/= (,gic-irq ,gic) *rec-a57-irq0*)
                       (/= (,gic-fiq ,gic) *rec-a57-fiq0*)))))

           (defun rec-fetch (addr)
             "instruction word at virtual ADDR on *REC-A57-PA-PAGE*"
             (declare (type u64 addr))
             (let ((pa (logior *rec-a57-pa-page* (logand addr #xFFC))))
               (declare (type u64 pa))
               (if (/= *rec-a57-direct* 0)
                   (wmem-read 32 pa :le)
                   (a64-bus-read32 pa *rec-a57-ns*))))

           (defun rec-stop-p (addr)
             "end blocks at a 4 KiB page boundary so every instruction in a block shares one physical page, and at the
              short block's end (*REC-A57-PREFIX-END*) when one is being translated"
             (declare (type u64 addr))
             (or (= (logand addr #xFFF) 0)
                 (and (/= *rec-a57-prefix-end* 0) (= addr *rec-a57-prefix-end*))))

           (define-entry rec-step "rec_step" (cpu insn pos)
             (declare (type a64 cpu) (type u32 insn pos) (ignore insn pos))
             (let ((pc (a64-pc cpu)) (pstate (isa.a64::a64-pstate cpu)))
               (declare (type u64 pc) (type u32 pstate))
               (a64-step cpu)
               (or (/= (a64-exc cpu) 0)
                   (/= (a64-pc cpu) (wrap 64 (+ pc 4)))
                   (/= (isa.a64::a64-pstate cpu) pstate)
                   (/= (a64-wait cpu) 0)
                   (rec-a57-mem-leave-p cpu))))))
      '(progn
         (defun rec-fetch (addr)
           "the instruction word at ADDR, as a64-step fetches it (the wide space, the address masked)"
           (declare (type u64 addr))
           (with-isa (a64) (mem 32 addr)))

         ;; the interpreter for one instruction, called from recompiled code for a word no instruction
         ;; decodes: one step at (a64-pc cpu), which raises :illegal; true when the block must be left
         (define-rec-step-entry a64 a64-step))))
(define-a64-fetch-and-step)

;; Wire build-time DEFINSN self-loop idiom matcher (gated in O(1) by Pass-1 *rec-blk-feats*) when idiom.lisp is loaded
(defmacro define-a64-rec-idiom ()
  (when (and (not (isa.a64::a64-has :el3))
             (macro-function 'define-rec-idiom) (macro-function 'define-rec-guest-idiom))
    '(progn
       (define-rec-idiom a64id :isa isa.a64::a64 :decode isa.a64::a64-decode)
       (define-rec-guest-idiom :a64 a64id))))
(define-a64-rec-idiom)

;; A loaded image can supply ordinary pointer slots even without a single vtable.
(defmacro define-a64-branch-image ()
  (let ((pkg (find-package :os.horizon)))
    (when (and (not (isa.a64::a64-has :el3))
               pkg (find-symbol "NX-RTTI-POINTER-KIND" pkg)
               (macro-function 'define-rec-branch-fold) (not (assoc :a64 *rec-guest-devirt*)))
      (let ((reader (find-symbol "NX-RTTI" pkg)))
        `(progn
           (define-rec-branch-fold a64-ib :isa a64 :decode a64-decode :rtti ,reader :abi aapcs64)
           (define-rec-guest-devirt :a64 a64-ib ,reader))))))
(define-a64-branch-image)

;; A64 as a guest of the recompiler (guest.lisp): its emitters from (rec-host-tilings 'a64 'a64), its block
;; ends, an interpreter entry per instruction (rec_step_<index>: a direct call the host predicts),
;; its translator and lookup. Under el0/a78c blocks are keyed by address alone with :probe t;
;; under a57 its exits probe the links' table (block.lisp) and blocks are keyed on (pc, pa-page, ns) with :keyed t, :step-pos t, :stop-p rec-stop-p,
;; :no-chain-p a64-no-chain-p, and :link-ctx isa.a64::link-ctx.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun rec-links-host-p ()
    "does the host's probe look a link's key up (emitx86.lisp, emita64.lisp)?"
    (and (member (rec-host-key) '(:x86-64 :a64)) t)))

(defmacro define-a64-guest ()
  (if (isa.a64::a64-has :el3)
      `(progn
         (defun rec-link-pc-only-p () nil)
         (defun rec-link-ctx-p () t)
         (define-rec-guest :a64 :isa a64 :prefix rec :decode a64-decode :fetch rec-fetch
           :plans (rec-host-tilings 'a64 'a64) :ends-block-p a64-ends-block-p :no-chain-p a64-no-chain-p
           :hook-p a64-hook-p :step a64-step-body :step-default rec-step
           :stop-p rec-stop-p :keyed t :step-pos t
           :chain ,(not (rec-i386-p)) :probe ,(rec-links-host-p)
           :link-ctx isa.a64::link-ctx))
      (let ((weak-call (and (find-package :os.horizon.kernel)
                            (find-symbol "OS-WEAK-CALL" :os.horizon.kernel)))
            (use-stack (and (macro-function 'define-rec-stack-subspace)
                            (getf (core::find-mem 'isa.a64::a64 nil) :stack-subspace))))
        `(progn
           ,@(when use-stack
               '((define-rec-stack-subspace rec-a64-stack-emit a64 :decode a64-decode :abi core::aapcs64)))
           (define-rec-guest :a64 :isa a64 :prefix rec :decode a64-decode :fetch rec-fetch
             :plans (rec-host-tilings 'a64 'a64) :ends-block-p a64-ends-block-p :hook-p a64-hook-p
             :step a64-step-body :step-default rec-step :chain t :probe t
             ,@(when use-stack '(:emit-stack rec-a64-stack-emit))
             ,@(when weak-call `(:weak-call ,weak-call)))))))
(define-a64-guest)

;;; ---- run loops ------------------------------------------------------------------------

(defmacro define-a64-runtime ()
  (if (isa.a64::a64-has :el3)
      (let* ((n (ash 1 (rec-slot-bits)))
             (chain-ok (not (rec-i386-p)))
             (fp-indices (loop for i in (isa-insn-list 'a64)
                               when (a64-canon-uses-fp-p i)
                                 collect (insn-index i)))
             (cc-pkg (find-package :sys.nx.ccplex))
             (touch (and cc-pkg (find-symbol "*SOC-TOUCH-GEN*" cc-pkg)))
             (gic (and cc-pkg (find-symbol "*GIC*" cc-pkg)))
             (gic-irq (and cc-pkg (find-symbol "GIC-IRQ-OUT" cc-pkg)))
             (gic-fiq (and cc-pkg (find-symbol "GIC-FIQ-OUT" cc-pkg)))
             (cc-ok (and touch gic gic-irq gic-fiq)))
        `(progn
           (define-rec-switch)

           (defun rec-a57-fp-insn-p (insn)
             "1 when decoded INSN reads or writes VREG (derived from DEFINSN canonical semantics; no encoding masks)"
             (declare (type u32 insn))
             (case (a64-decode insn)
               (,fp-indices 1)
               (t 0)))

           (defhost host-code-run-wide ((entry u32) (cpu a64)) u32
             (rec-a57-reference-run entry cpu))
           (defhost host-code-run-chain-wide ((entry u32) (cpu a64) (left u32)) u32
             (rec-a57-reference-chain entry cpu left))

           (declaim (type (simple-array u64 (,n)) *rec-a57-pc* *rec-a57-pa* *rec-a57-key*)
                    (type (simple-array u32 (,n)) *rec-a57-pg-next*)
                    (type (simple-array u8 (,n)) *rec-a57-has-fp*)
                    (type (simple-array u32 (65536)) *rec-a57-pg-head*)
                    (type (simple-array u64 (65536)) *rec-a57-pg-lines*)
                    (type (simple-array u32 (16)) *rec-a57-pend-cell* *rec-a57-pend-gen*)
                    (type (simple-array u64 (16)) *rec-a57-pend-key*)
                    (type (simple-array u64 (128)) *rec-a57-ctx-tag* *rec-a57-ctx-val*)
                    (type (simple-array u64 (2560)) *rec-a57-spaces*)
                    (type (simple-array u64 (262144)) *rec-a57-ctx-pages*)
                    (type (simple-array u32 (128)) *rec-a57-ctx-at*)
                    (type (simple-array u8 (256)) *rec-a57-ctx-full*)
                    (type (simple-array u64 (262144)) *rec-a57-found*)
                    (type u32 *rec-a57-ctx-next* *rec-a57-found-gen*))
           (defparameter *rec-a57-pc* (make-array ,n :element-type 'u64 :initial-element 0))
           (defparameter *rec-a57-pa* (make-array ,n :element-type 'u64 :initial-element #xFFFFFFFFFFFFFFFF))
           (defparameter *rec-a57-key* (make-array ,n :element-type 'u64 :initial-element 0))
           (defparameter *rec-a57-has-fp* (make-array ,n :element-type 'u8 :initial-element 0))
           (defparameter *rec-a57-pg-next* (make-array ,n :element-type 'u32 :initial-element 0))
           (defparameter *rec-a57-pg-head* (make-array 65536 :element-type 'u32 :initial-element 0))
           (defparameter *rec-a57-pg-lines* (make-array 65536 :element-type 'u64 :initial-element 0)
             "a page bucket's 64-byte lines that a block was translated from, a bit each: a store beside them drops nothing")
           (defparameter *rec-a57-pend-cell* (make-array 16 :element-type 'u32 :initial-element +code-full+))
           (defparameter *rec-a57-pend-gen* (make-array 16 :element-type 'u32 :initial-element 0))
           (defparameter *rec-a57-pend-key* (make-array 16 :element-type 'u64 :initial-element 0))
           (defparameter *rec-a57-ctx-tag* (make-array 128 :element-type 'u64 :initial-element #xFFFFFFFFFFFFFFFF))
           (defparameter *rec-a57-ctx-val* (make-array 128 :element-type 'u64 :initial-element 0))
           (defparameter *rec-a57-ctx-next* 1)
           (defparameter *rec-a57-spaces* (make-array 2560 :element-type 'u64 :initial-element 0)
             "the address spaces that have a link context, 256 by a hash: the context (0 none), then what makes the space
              (REC-A57-SPACE-CTX)")
           (defparameter *rec-a57-ctx-pages* (make-array 262144 :element-type 'u64 :initial-element 0)
             "of each space in *REC-A57-SPACES* the pages that its links go to, 512 by a hash of two words each: the
              page's address with bit 0 set (0 none) and A64-FETCH-PA's answer")
           (defparameter *rec-a57-ctx-full* (make-array 256 :element-type 'u8 :initial-element 0)
             "1 for a space whose context the next TLBI ends: a page found no room there, or was seen in two places")
           (defparameter *rec-a57-ctx-at* (make-array 128 :element-type 'u32 :initial-element 0)
             "where in *REC-A57-SPACES* the context in *REC-A57-CTX-VAL* is from")
           (defparameter *rec-a57-found* (make-array 262144 :element-type 'u64 :initial-element 0)
             "the blocks a core entered last, 4096 by address for each of 16 cores: pc, A64-FETCH-PA's answer, generation and
              entry, slot and length (bits 39-32) and whether it has FP (bit 40)")
           (defparameter *rec-a57-found-gen* 1 "raised when a block goes: no word of *REC-A57-FOUND* holds then")

           (declaim (type u8 *rec-a57-pages-ready*))
           (defparameter *rec-a57-pages-ready* 0 "1 once the tables of the data pages are there (A64-PAGES-CLEAR)")

           ,@(when (rec-links-host-p) '((define-rec-link-table)))

           (defun rec-reset-others ()
             "clear a57 per-page block lists, link contexts, pending link cells and code watch on rec-reset; the data pages'
              tables, which a state that was loaded has as they were in another run, are made afresh"
             (dotimes (i 65536) (setf (aref *rec-a57-pg-head* i) 0 (aref *rec-a57-pg-lines* i) 0))
             (dotimes (k 16)
               (setf (aref *rec-a57-pend-cell* k) +code-full+))
             (dotimes (i 128)
               (setf (aref *rec-a57-ctx-tag* i) #xFFFFFFFFFFFFFFFF))
             (dotimes (i 256) (setf (aref *rec-a57-spaces* (* 10 i)) 0))
             ,@(when (rec-links-host-p) '((rec-links-clear)))
             (setq *rec-a57-found-gen* (wrap 32 (+ *rec-a57-found-gen* 1))
                   *rec-a57-ctx-next* 1 *a64-code-watch* 0 *rec-a57-pages-ready* 0
                   *rec-a57-code-dirty* 0 *rec-a57-dirty-all* 0 *rec-a57-dirty-pgn* 0)
             nil)

           (defun rec-a57-mark-page-dirty (pg)
             "queue physical page bucket PG for block drop and unlinking"
             (declare (type u32 pg))
             (setq *rec-a57-code-dirty* 1)
             (when (= *rec-a57-dirty-all* 0)
               (let ((n *rec-a57-dirty-pgn*))
                 (declare (type u32 n))
                 (dotimes (i n)
                   (when (= (aref *rec-a57-dirty-pgs* i) pg)
                     (return-from rec-a57-mark-page-dirty nil)))
                 (if (< n 512)
                     (progn
                       (setf (aref *rec-a57-dirty-pgs* n) pg)
                       (setq *rec-a57-dirty-pgn* (+ n 1)))
                     (setq *rec-a57-dirty-all* 1))))
             nil)

           (defun rec-a57-drain-dirty ()
             "drop and unlink all blocks on dirty code pages (or reset all on IC IALLU / overflow)"
             (unless (= *rec-a57-code-dirty* 0)
               (rec-stop-world)
               (rec-lock)
               (unless (= *rec-a57-code-dirty* 0)
                 (setq *rec-a57-found-gen* (wrap 32 (+ *rec-a57-found-gen* 1)))
                 (if (/= *rec-a57-dirty-all* 0)
                     (rec-reset)
                     (progn
                       (dotimes (i *rec-a57-dirty-pgn*)
                         (let* ((pg (aref *rec-a57-dirty-pgs* i))
                                (head (aref *rec-a57-pg-head* pg)))
                           (declare (type u32 pg head))
                           (setf (aref *rec-a57-pg-head* pg) 0 (aref *rec-a57-pg-lines* pg) 0)
                           (loop
                             (when (= head 0) (return))
                             (let* ((s (- head 1))
                                    (next (aref *rec-a57-pg-next* s)))
                               (declare (type u32 s next))
                               (setf (aref *rec-a57-pg-next* s) 0)
                               (rec-drop (aref *rec-a57-key* s))
                               (setq head next)))))
                       (rec-unlink-dropped)
                       ,@(when (rec-links-host-p) '((rec-links-clear)))
                       (dotimes (k 16) (setf (aref *rec-a57-pend-cell* k) +code-full+))))
                 (setq *rec-a57-code-dirty* 0 *rec-a57-dirty-all* 0 *rec-a57-dirty-pgn* 0))
               (host-rec-unlock)
               (rec-resume-world))
             nil)

           (defun isa.a64::a64-code-written (pa bytes)
             ;; the lines first, which few stores pass, then the page's blocks: only one whose own bytes are written goes
             (declare (type u64 pa) (type u32 bytes))
             (let* ((pg (wrap 32 (logand (ash pa -12) #xFFFF))) (at (ldb (byte 12 0) pa)) (end (+ at bytes)))
               (declare (type u32 pg at end))
               (unless (= (logand (aref *rec-a57-pg-lines* pg)
                                  (logior (ash (the u64 1) (ash at -6))
                                          (ash (the u64 1) (ash (min (- end 1) #xFFF) -6))))
                          0)
                 (let ((head (aref *rec-a57-pg-head* pg)))
                   (declare (type u32 head))
                   (loop
                     (when (= head 0) (return))
                     (let* ((s (- head 1)) (from (ldb (byte 12 0) (aref *rec-a57-pc* s))))
                       (declare (type u32 s from))
                       (when (and (= (ldb (byte 36 12) (aref *rec-a57-pa* s)) (ldb (byte 36 12) pa))
                                  (< at (+ from (* 4 (aref *rec-len* s)))) (> end from))
                         (rec-a57-mark-page-dirty pg)
                         (return))
                       (setq head (aref *rec-a57-pg-next* s)))))))
             nil)

           (defun isa.a64::a64-code-page-p (pa)
             (declare (type u64 pa))
             (/= (aref *rec-a57-pg-lines* (logand (ash pa -12) #xFFFF)) 0))

           (defun isa.a64::a64-code-changed (pa)
             (declare (type u64 pa))
             (if (= pa #xFFFFFFFFFFFFFFFF)
                 (setq *rec-a57-code-dirty* 1 *rec-a57-dirty-all* 1)
                 (isa.a64::a64-code-written (logand pa #xFFFFFFFFFFFFFFC0) 64))
             nil)

           (defun rec-a57-key (pc tag-pa &optional (class 0))
             "64-bit key from virtual PC, the 4 KiB physical page + NS + direct (A64-FETCH-PA), and the short block's
              CLASS (0 whole, 1..3 of REC-SHORT-CLASS): a page whose access rules changed is another key, and a short
              block keeps its own slot beside the whole one"
             (declare (type u64 pc tag-pa) (type u32 class))
             (let ((h (logxor pc
                              (wrap 64 (ash (* (ash tag-pa -12) #xBF58476D1CE4E5B9) 2))
                              (wrap 64 (ash class 62)))))
               (declare (type u64 h))
               (if (or (= h 0) (= h #xFFFFFFFFFFFFFFFF)) (wrap 64 (+ 4 class)) h)))

           (defun rec-a57-alloc-ctx ()
             "allocate a fresh 19-bit link-context epoch in bits 58..40 (bit 59 = 0 so TTBR0 and TTBR1 never collide)"
             (loop
               (rec-lock)
               (if (>= *rec-a57-ctx-next* #x7FFFE)
                   (let ((gen *rec-gen*))
                     (declare (type u32 gen))
                     (host-rec-unlock)
                     (rec-stop-world)
                     (rec-lock)
                     (when (= *rec-gen* gen)
                       (rec-reset)
                       (setq *rec-a57-ctx-next* 1))
                     (host-rec-unlock)
                     (rec-resume-world))
                   (let ((e *rec-a57-ctx-next*))
                     (declare (type u32 e))
                     (setq *rec-a57-ctx-next* (+ e 1))
                     (host-rec-unlock)
                     (return (ash (wrap 64 e) 40))))))

           (defmacro rec-a57-ctx-idx (cpu high)
             "CPU's place, in this half and at its EL, in *REC-A57-CTX-TAG* and what goes with it"
             `(logior (ash (isa.a64::a64-core-slot ,cpu) 3) (ash ,high 2) (a64-el ,cpu)))

           (defun rec-a57-ctx-note (cpu ctx high pc fe)
             "a link in the context CTX of CPU's space goes to PC, whose page A64-FETCH-PA says is FE. Another core may have
              given the space's place to another: then CTX is no space's any more and never comes back, and the pages
              there are the other's"
             (declare (type a64 cpu) (type u32 high) (type u64 ctx pc fe))
             (let* ((e (aref *rec-a57-ctx-at* (rec-a57-ctx-idx cpu high)))
                    (page (logior (logand pc #xFFFFFFFFFFFFF000) 1))
                    (h (wrap 32 (logand (logxor (ash pc -12) (ash pc -21)) 511))))
               (declare (type u32 e h) (type u64 page))
               (unless (= (aref *rec-a57-spaces* (* 10 e)) ctx) (return-from rec-a57-ctx-note nil))
               (dotimes (i 64)
                 (let* ((at (+ (* 1024 e) (* 2 (logand (+ h i) 511)))) (there (aref *rec-a57-ctx-pages* at)))
                   (declare (type u32 at) (type u64 there))
                   (when (= there page)
                     ;; its entry changed and no TLBI came yet: links go to the old page and to the new one, and the
                     ;; next TLBI ends the context
                     (unless (= (aref *rec-a57-ctx-pages* (+ at 1)) fe) (setf (aref *rec-a57-ctx-full* e) 1))
                     (return-from rec-a57-ctx-note nil))
                   (when (= there 0)
                     (setf (aref *rec-a57-ctx-pages* at) page (aref *rec-a57-ctx-pages* (+ at 1)) fe)
                     (return-from rec-a57-ctx-note nil))))
               (setf (aref *rec-a57-ctx-full* e) 1))
             nil)

           (defun rec-a57-ctx-stands-p (cpu e)
             "1 while each page that a link in the context of space E, CPU's, goes to is mapped as it was. The tables say so,
              not CPU's TLB, which may hold what another core's TLBI retired: it empties first"
             (declare (type a64 cpu) (type u32 e))
             (when (/= (aref *rec-a57-ctx-full* e) 0) (return-from rec-a57-ctx-stands-p 0))
             (dotimes (i 64) (setf (aref (isa.a64::a64-tlb-va cpu) i) 0))
             (setf (aref isa.a64::*a64-fetch-tag* (isa.a64::a64-core-slot cpu)) 0)
             (dotimes (i 512)
               (let* ((at (+ (* 1024 e) (* 2 i))) (page (aref *rec-a57-ctx-pages* at)))
                 (declare (type u32 at) (type u64 page))
                 (unless (or (= page 0) (= (a64-fetch-pa cpu (- page 1)) (aref *rec-a57-ctx-pages* (+ at 1))))
                   (return-from rec-a57-ctx-stands-p 0))))
             1)

           (defun rec-a57-space-ctx (cpu high fp-ok)
             "the link context of CPU's address space, its upper half with HIGH 1: the same one each time that the
              translation's registers have these values, on any core. When a TLBI may have changed the space (its
              generation), it stands only if the pages that its links go to are mapped as they were: a process that maps
              and unmaps its data keeps its code's links. The kernel's half at EL1 is that of every process,
              TTBR0 no part of it, while all its pages are global (*A64-UPPER-NG*)"
             (declare (type a64 cpu) (type u32 high fp-ok))
             (let* ((el (a64-el cpu)) (sr (a64-sr cpu))
                    (kernel (and (= el 1) (= high 1) (= *a64-upper-ng* 0)))
                    (gen (if (or kernel (>= el 2)) *a64-map-gen*
                             (wrap 64 (+ *a64-map-gen* (aref *a64-asid-gen* (logand (a64-asid cpu) 255))))))
                    (t0 (case el (2 (aref sr isa.a64::+sr-ttbr0-el2+)) (3 (aref sr isa.a64::+sr-ttbr0-el3+))
                          (t (if kernel 0 (aref sr +sr-ttbr0-el1+)))))
                    (t1 (if (< el 2) (aref sr isa.a64::+sr-ttbr1-el1+) 0))
                    (tcr (case el (2 (aref sr isa.a64::+sr-tcr-el2+)) (3 (aref sr isa.a64::+sr-tcr-el3+))
                           (t (aref sr isa.a64::+sr-tcr-el1+))))
                    (sctlr (case el (2 (aref sr isa.a64::+sr-sctlr-el2+)) (3 (aref sr isa.a64::+sr-sctlr-el3+))
                             (t (aref sr isa.a64::+sr-sctlr-el1+))))
                    (scr (aref sr isa.a64::+sr-scr-el3+)) (hcr (aref sr isa.a64::+sr-hcr-el2+))
                    (mair (case el (2 (aref sr isa.a64::+sr-mair-el2+)) (3 (aref sr isa.a64::+sr-mair-el3+))
                            (t (aref sr isa.a64::+sr-mair-el1+))))
                    (how (logior (if kernel 16 0) (ash el 2) (ash high 1) fp-ok))
                    (at (* 10 (logand (logxor (ash t0 -12) (ash t0 -20) (ash t0 -48) (ash how 4)) 255))))
               (declare (type u64 gen t0 t1 tcr sctlr scr hcr mair) (type u32 el how at))
               (macrolet ((same (a)
                            `(and (/= (aref *rec-a57-spaces* ,a) 0)
                                  (= (aref *rec-a57-spaces* (+ ,a 2)) t0) (= (aref *rec-a57-spaces* (+ ,a 3)) t1)
                                  (= (aref *rec-a57-spaces* (+ ,a 4)) tcr) (= (aref *rec-a57-spaces* (+ ,a 5)) sctlr)
                                  (= (aref *rec-a57-spaces* (+ ,a 6)) scr) (= (aref *rec-a57-spaces* (+ ,a 7)) hcr)
                                  (= (aref *rec-a57-spaces* (+ ,a 8)) how) (= (aref *rec-a57-spaces* (+ ,a 9)) mair))))
                 ;; the space's place, or the first free one, of the eight from its hash on; the first when others have all
                 (let ((home (floor at 10)))
                   (declare (type u32 home))
                   (dotimes (w 8)
                     (let ((a (* 10 (logand (+ home w) 255))))
                       (declare (type u32 a))
                       (when (or (= (aref *rec-a57-spaces* a) 0) (same a))
                         (setq at a)
                         (return)))))
                 (let ((e (floor at 10)))
                   (declare (type u32 e))
                   (setf (aref *rec-a57-ctx-at* (rec-a57-ctx-idx cpu high)) e)
                   (if (and (same at)
                            (or (= (aref *rec-a57-spaces* (+ at 1)) gen) (= (rec-a57-ctx-stands-p cpu e) 1)))
                       (setf (aref *rec-a57-spaces* (+ at 1)) gen)
                       (let ((ctx (rec-a57-alloc-ctx)))
                         (declare (type u64 ctx))
                         (dotimes (i 1024) (setf (aref *rec-a57-ctx-pages* (+ (* 1024 e) i)) 0))
                         (setf (aref *rec-a57-ctx-full* e) 0
                               (aref *rec-a57-spaces* at) ctx
                               (aref *rec-a57-spaces* (+ at 1)) gen (aref *rec-a57-spaces* (+ at 2)) t0
                               (aref *rec-a57-spaces* (+ at 3)) t1 (aref *rec-a57-spaces* (+ at 4)) tcr
                               (aref *rec-a57-spaces* (+ at 5)) sctlr (aref *rec-a57-spaces* (+ at 6)) scr
                               (aref *rec-a57-spaces* (+ at 7)) hcr (aref *rec-a57-spaces* (+ at 8)) how
                               (aref *rec-a57-spaces* (+ at 9)) mair)))))
               (aref *rec-a57-spaces* at)))

           (defun rec-a57-link-ctx (cpu high)
             "the link context of CPU's address space (REC-A57-SPACE-CTX), asked again when its core's TLB emptied, its EL or its
              FP trap is another, or the upper half is no longer every process's (*A64-UPPER-NG*)"
             (declare (type a64 cpu) (type u32 high))
             (let* ((el (a64-el cpu))
                    (idx (rec-a57-ctx-idx cpu high))
                    (fp-ok (if (= (a64-fp-trap cpu) 0) 1 0))
                    (tag (logior (ash (logand (a64-mmu-gen cpu) #x3FFFFFFFFFFFFFFF) 2) (ash *a64-upper-ng* 1) fp-ok)))
               (declare (type u32 el idx fp-ok) (type u64 tag))
               (unless (= (aref *rec-a57-ctx-tag* idx) tag)
                 (let ((ctx (rec-a57-space-ctx cpu high fp-ok)))
                   (declare (type u64 ctx))
                   (setf (aref *rec-a57-ctx-tag* idx) tag (aref *rec-a57-ctx-val* idx) ctx)))
               (aref *rec-a57-ctx-val* idx)))

           (defun rec-a57-page-forget (s)
             "remove slot S from its physical page bucket list before rec-drop"
             (declare (type u32 s))
             (let* ((pg (wrap 32 (logand (ash (aref *rec-a57-pa* s) -12) #xFFFF)))
                    (at (aref *rec-a57-pg-head* pg))
                    (next (aref *rec-a57-pg-next* s)))
               (declare (type u32 pg at next))
               (if (= at (+ s 1))
                   (setf (aref *rec-a57-pg-head* pg) next)
                   (loop
                     (when (= at 0) (return))
                     (let ((after (aref *rec-a57-pg-next* (- at 1))))
                       (declare (type u32 after))
                       (when (= after (+ s 1))
                         (setf (aref *rec-a57-pg-next* (- at 1)) next)
                         (return))
                       (setq at after)))))
             (setf (aref *rec-a57-pg-next* s) 0)
             nil)

           (defun rec-a57-lookup (pc tag-pa direct &optional (class 0))
             "find or compile the block at virtual PC on physical page+NS TAG-PA; CLASS 1..3 compiles a short block of
              REC-SHORT-MOST instructions for the turn's rest (REC-SHORT-CLASS)"
             (declare (type u64 pc tag-pa) (type u8 direct) (type u32 class))
             (let* ((key (rec-a57-key pc tag-pa class))
                    (slot (rec-slot key))
                    (tag (wrap 64 (+ key 1)))
                    (pg (wrap 32 (logand (ash tag-pa -12) #xFFFF))))
               (declare (type u64 key tag) (type u32 slot pg))
               (when (and (= (host-rec-tag *rec-tag* slot) tag)
                          (= (aref *rec-a57-pc* slot) pc)
                          (= (aref *rec-a57-pa* slot) tag-pa))
                 (return-from rec-a57-lookup slot))
               (loop
                 (rec-lock)
                 (let* ((s (rec-slot key))
                        (hit (= (host-rec-tag *rec-tag* s) tag)))
                   (declare (type u32 s))
                   (cond
                     ((and hit (= (aref *rec-a57-pc* s) pc) (= (aref *rec-a57-pa* s) tag-pa))
                      (host-rec-unlock)
                      (return s))
                     (hit
                      (host-rec-unlock)
                      (rec-stop-world)
                      (rec-lock)
                      (let ((old (rec-slot key)))
                        (declare (type u32 old))
                        (when (= (host-rec-tag *rec-tag* old) tag) (rec-a57-page-forget old)))
                      (rec-drop key)
                      (setq *rec-a57-found-gen* (wrap 32 (+ *rec-a57-found-gen* 1)))
                      (rec-unlink-dropped)
                      ,@(when (rec-links-host-p) '((rec-links-clear)))
                      (dotimes (k 16) (setf (aref *rec-a57-pend-cell* k) +code-full+))
                      (host-rec-unlock)
                      (rec-resume-world))
                     (t
                      (setq *rec-a57-pa-page* (logand tag-pa #xFFFFFFFFF000)
                            *rec-a57-ns* (wrap 8 (bit-at tag-pa 48))
                            *rec-a57-direct* direct)
                      ;; the lock is held here, which the translator would take for the stub
                      ,@(when (rec-links-host-p) '((rec-probe-stub-ensure-locked)))
                      ,@(when (rec-heat-p) '((rec-heat-begin 1) (setq *rec-heat-given* 1)))
                      (when (> class 0)
                        (setq *rec-a57-prefix-end* (wrap 64 (+ pc (* 4 (rec-short-most class))))))
                      (rec-translate-compile pc)
                      (setq *rec-a57-prefix-end* 0)
                      (unless (rec-no-room-p *rec-pos* 0)
                        (let ((has-fp 0))
                          (declare (type u8 has-fp))
                          (dotimes (i *rec-blk-n*)
                            (when (= (rec-a57-fp-insn-p (rec-fetch (wrap 64 (+ pc (* 4 i))))) 1)
                              (setq has-fp 1)
                              (return)))
                          (when (= (aref *rec-a57-pg-lines* pg) 0) (isa.a64::a64-store-pages-forget))
                          (setf (aref *rec-a57-pc* s) pc
                                (aref *rec-a57-pa* s) tag-pa
                                (aref *rec-a57-key* s) key
                                (aref *rec-a57-has-fp* s) has-fp
                                (aref *rec-a57-pg-next* s) (aref *rec-a57-pg-head* pg)
                                (aref *rec-a57-pg-head* pg) (+ s 1)
                                (aref *rec-a57-pg-lines* pg)
                                (let ((lines (aref *rec-a57-pg-lines* pg)) (l0 (ldb (byte 6 6) pc))
                                      (l1 (ash (min (+ (ldb (byte 12 0) pc) (* 4 (max *rec-blk-n* 1)) -1) #xFFF) -6)))
                                  (declare (type u64 lines) (type u32 l0 l1))
                                  (loop for l of-type u32 from l0 to l1
                                        do (setq lines (logior lines (ash (the u64 1) l))))
                                  lines)
                                *a64-code-watch* 1)))
                      (let ((r (rec-translate-commit key))
                            (gen *rec-gen*) (cause *rec-room-cause*))
                        (declare (type u32 r gen) (type u8 cause))
                        (host-rec-unlock)
                        (if (= r +rec-no-room+)
                            (rec-room gen cause)
                            (return r)))))))))

           ;; Reference execution for Lisp evaluation (ctil --eval)
           (declaim (type u8 *ref-normal*))
           (defparameter *ref-normal* 0)

           (defun rec-a57-slot-of-cpu (cpu)
             (declare (type a64 cpu))
             (let ((fe (a64-fetch-pa cpu (a64-pc cpu))))
               (declare (type u64 fe))
               (rec-slot (rec-a57-key (a64-pc cpu) (logand fe #x3FFFFFFFFF000)))))

           (defun rec-a57-ref-slot (cpu entry)
             "the slot a reference run of ENTRY starts at: the whole block at the pc, or the short class block on its
              page whose entry is ENTRY (chosen for the turn's rest)"
             (declare (type a64 cpu) (type u32 entry))
             (let ((slot (rec-a57-slot-of-cpu cpu)))
               (declare (type u32 slot))
               (if (= (aref *rec-entry* slot) entry)
                   slot
                   (let* ((fe (a64-fetch-pa cpu (a64-pc cpu)))
                          (pg (wrap 32 (logand (ash (logand fe #x3FFFFFFFFF000) -12) #xFFFF)))
                          (head (aref *rec-a57-pg-head* pg)) (found slot))
                     (declare (type u64 fe) (type u32 pg head found))
                     (loop
                       (when (= head 0) (return))
                       (let ((s (- head 1)))
                         (declare (type u32 s))
                         (when (= (aref *rec-entry* s) entry) (setq found s) (return))
                         (setq head (aref *rec-a57-pg-next* s))))
                     found))))

           (defun rec-a57-reference-block (slot cpu)
             (let ((len (aref *rec-len* slot)) (mask (aref *rec-mask* slot)) (n 0))
               (setq *ref-normal* 1)
               (loop
                 (when (>= n len) (return n))
                 (let ((leave (rec-step cpu 0 (+ *ref-chain-total* n))))
                   (setq n (+ n 1))
                   (when (or (/= *rec-a57-code-dirty* 0)
                             (and leave (not (logbitp (- n 1) mask))))
                     (setq *ref-normal* 0)
                     (return n))))))

           (defun rec-a57-reference-run (entry cpu)
             (let ((slot (rec-a57-ref-slot cpu entry)))
               (unless (= (aref *rec-entry* slot) entry)
                 (error "no a57 block at ~X has entry ~D" (a64-pc cpu) entry))
               (setq *ref-chain-total* 0)
               (rec-a57-reference-block slot cpu)))

           (defun rec-a57-reference-chain (entry cpu left)
             (setq *ref-chain-total* 0 *ref-chain-left* left *ref-chain-last* +code-full+
                   *ref-chain-native* 0 *ref-chain-probed* 0)
             (let ((slot (rec-a57-ref-slot cpu entry)))
               (unless (= (aref *rec-entry* slot) entry)
                 (error "no a57 block at ~X has entry ~D" (a64-pc cpu) entry))
               (loop
                 (let* ((mask (aref *rec-mask* slot))
                        (n (rec-a57-reference-block slot cpu))
                        (native (logcount (if (>= n 64) mask (logand mask (- (ash 1 n) 1))))))
                   (when (= *ref-normal* 0)
                     (setq *ref-chain-native* (+ *ref-chain-native* native))
                     (return (+ *ref-chain-total* n)))
                   (setq *ref-chain-total* (+ *ref-chain-total* n)
                         *ref-chain-left* (- *ref-chain-left* n)
                         *ref-chain-native* (+ *ref-chain-native* native))
                   (let* ((cell (aref *rec-cell* slot))
                          (e (if (= cell +code-full+) 0 (aref *ref-link-entry* cell)))
                          (lkey (logxor (a64-pc cpu) (a64-link-ctx cpu))))
                     (cond
                       ((= cell +code-full+) (return *ref-chain-total*))
                       ((= e 0) (setq *ref-chain-last* cell) (return *ref-chain-total*))
                       ((= (aref *ref-link-pc* cell) lkey)
                        (if (<= (aref *ref-link-len* cell) *ref-chain-left*)
                            (setq slot (rec-a57-slot-of-cpu cpu))
                            (progn (setq *ref-chain-last* cell) (return *ref-chain-total*))))
                       (t (let* ((c1 (+ cell 1)) (e1 (aref *ref-link-entry* c1)))
                            (if (and (/= e1 0) (= (aref *ref-link-pc* c1) lkey)
                                     (<= (aref *ref-link-len* c1) *ref-chain-left*))
                                (setq slot (rec-a57-slot-of-cpu cpu))
                                (if ,(if (rec-links-host-p)
                                         '(and (/= e1 0) (/= (aref *ref-link-pc* c1) lkey)
                                               (rec-links-reference cell lkey *ref-chain-left*))
                                         nil)
                                    (setq slot (rec-a57-slot-of-cpu cpu))
                                    (progn (setq *ref-chain-last* c1) (return *ref-chain-total*))))))))))))

           (defun rec-a57-block (cpu stop max)
             "try to run a recompiled block (or chain within MAX, stopping before STOP) at CPU's PC ->
              instructions run, or 0 when the caller should step via A64-STEP"
             (declare (type a64 cpu) (type u64 stop) (type u32 max))
             (rec-region-following)     ; before *REC-A57-FOUND* is asked, which needs no lookup
             (when (/= *rec-a57-code-dirty* 0) (rec-a57-drain-dirty))
             (let ((k (isa.a64::a64-core-slot cpu)) (pc (a64-pc cpu)))
               (declare (type u32 k) (type u64 pc))
               (when (or (= *rec-enabled* 0) (= max 0)
                         (/= (a64-wait cpu) 0) (/= (a64-exc cpu) 0)
                         (/= (a64-interrupt-due-p cpu) 0)
                         (/= (bit-at (isa.a64::a64-pstate cpu) 20) 0))
                 (setf (aref *rec-a57-pend-cell* k) +code-full+)
                 (return-from rec-a57-block 0))
               (let ((fe (a64-fetch-pa cpu pc)))
                 (declare (type u64 fe))
                 (when (= fe +xl-fault+)
                   (setf (aref *rec-a57-pend-cell* k) +code-full+)
                   (return-from rec-a57-block 0))
                 (let* ((tag-pa (logand fe #x3FFFFFFFFF000))
                        (direct (wrap 8 (bit-at fe 49)))
                        (hi20 (ldb (byte 20 40) pc))
                        (ctx-ok (and (= stop #xFFFFFFFFFFFFFFFF)
                                     (or (= hi20 0) (= hi20 #xFFFFF))))
                        (fp-trap (a64-fp-trap cpu))
                        (ctx ,(if chain-ok '(if ctx-ok (rec-a57-link-ctx cpu (logand hi20 1)) 0) 0))
                        (at (* 4 (logior (ash k 12) (logand (logxor (ash pc -2) (ash pc -14)) 4095))))
                        (w2 (aref *rec-a57-found* (+ at 2))) (w3 (aref *rec-a57-found* (+ at 3))))
                   (declare (type u64 tag-pa ctx w2 w3) (type u8 direct) (type u32 hi20 fp-trap at))
                   (unless (and (= (aref *rec-a57-found* at) pc) (= (aref *rec-a57-found* (+ at 1)) fe)
                                (= (ash w2 -32) *rec-a57-found-gen*))
                     (let ((s (rec-a57-lookup pc tag-pa direct)))
                       (declare (type u32 s))
                       (setq w2 (logior (ash (the u64 *rec-a57-found-gen*) 32) (aref *rec-entry* s))
                             w3 (logior (ash (the u64 (aref *rec-a57-has-fp* s)) 40) (ash (the u64 (aref *rec-len* s)) 32) s))
                       (setf (aref *rec-a57-found* at) pc (aref *rec-a57-found* (+ at 1)) fe
                             (aref *rec-a57-found* (+ at 2)) w2 (aref *rec-a57-found* (+ at 3)) w3)))
                 (let ((slot (wrap 32 w3)) (entry (wrap 32 w2)) (len (ldb (byte 8 32) w3)) (has-fp (ldb (byte 1 40) w3))
                       (short 0))
                   (declare (type u32 slot entry len has-fp short))
                   ;; Block-entry CPACR/CPTR FP trap check: if FP is trapped and this block uses VREG,
                   ;; step via A64-STEP so instructions before the FP op execute and the exact FP op traps EC #x07
                   (when (or (= len 0)
                             (and (/= has-fp 0) (/= fp-trap 0))
                             (and (> stop pc) (< stop (wrap 64 (+ pc (* 4 len))))))
                     (setf (aref *rec-a57-pend-cell* k) +code-full+)
                     (return-from rec-a57-block 0))
                   ;; longer than the turn's rest: a short block of the same code under its class key, as the ADSP
                   ;; does (a32.lisp); it ends at an instruction boundary, the rest the next turn's start. No link leads
                   ;; to it: the exit before would go on into it in the turns that have room for the whole one too
                   (when (> len max)
                     (let* ((class (rec-short-class max))
                            (pslot (rec-a57-lookup pc tag-pa direct class))
                            (plen (aref *rec-len* pslot)))
                       (declare (type u32 class pslot plen))
                       (when (= plen 0)
                         (setf (aref *rec-a57-pend-cell* k) +code-full+)
                         (return-from rec-a57-block 0))
                       (setq slot pslot
                             entry (aref *rec-entry* pslot)
                             len plen
                             short 1)))
                   (when (= *rec-a57-pages-ready* 0)
                     (isa.a64::a64-data-flush-all)
                     (setq *rec-a57-pages-ready* 1))
                   (isa.a64::a64-pages-set cpu k)
                   (setq *rec-a57-watch0* *a64-watch-n*
                         ,@(when cc-ok
                             `(*rec-a57-touch0* ,touch
                               *rec-a57-irq0* (,gic-irq ,gic)
                               *rec-a57-fiq0* (,gic-fiq ,gic))))
                   ,(if chain-ok
                        `(let* ((lkey (logxor pc ctx))
                                (budget (if ctx-ok max len))
                                (pcell (aref *rec-a57-pend-cell* k)))
                           (declare (type u64 lkey) (type u32 budget pcell))
                           (when (and ctx-ok (= short 0) (/= pcell +code-full+)
                                      (= lkey (aref *rec-a57-pend-key* k))
                                      (= (aref *rec-a57-pend-gen* k) *rec-gen*))
                             (rec-a57-ctx-note cpu ctx (logand hi20 1) pc fe)
                             ,@(when (rec-links-host-p) '((rec-links-put lkey slot)))
                             (rec-link-fill pcell slot lkey len))
                           (setf (aref *rec-a57-pend-cell* k) +code-full+
                                 (a64-link-ctx cpu) ctx)
                           (let* ((el0 (a64-el cpu))
                                  (mg0 (a64-mmu-gen cpu))
                                  (fp0 (if (= fp-trap 0) 1 0))
                                  (ran (host-code-run-chain-wide entry cpu budget)))
                             (declare (type u32 el0 fp0 ran) (type u64 mg0))
                             (isa.a64::a64-excl-note cpu k)
                             (host-rec-count-add +rec-count-entered+ 1)
                             (when (> ran len) (host-rec-count-add +rec-count-linked+ 1))
                             (host-rec-count-add +rec-count-ran+ ran)
                             (host-rec-count-add +rec-count-ran-native+ (host-code-chain-native))
                             (let* ((lcell (host-code-last-cell))
                                    (npc (a64-pc cpu))
                                    (nhi20 (ldb (byte 20 40) npc)))
                               (declare (type u32 lcell nhi20) (type u64 npc))
                               (when (and ctx-ok (/= lcell +code-full+)
                                          (= nhi20 hi20)
                                          (= (a64-exc cpu) 0) (= (a64-wait cpu) 0)
                                          (= *rec-a57-code-dirty* 0)
                                          (= (a64-interrupt-due-p cpu) 0)
                                          (= (a64-el cpu) el0) (= (a64-mmu-gen cpu) mg0)
                                          (= (if (= (a64-fp-trap cpu) 0) 1 0) fp0)
                                          ,@(when cc-ok
                                              `((= ,touch *rec-a57-touch0*)
                                                (= (,gic-irq ,gic) *rec-a57-irq0*)
                                                (= (,gic-fiq ,gic) *rec-a57-fiq0*))))
                                 (setf (aref *rec-a57-pend-cell* k) lcell
                                       (aref *rec-a57-pend-key* k) (logxor npc ctx)
                                       (aref *rec-a57-pend-gen* k) *rec-gen*)))
                             ran))
                        '(let ((ran (host-code-run-wide entry cpu)))
                           (declare (type u32 ran))
                           (isa.a64::a64-excl-note cpu k)
                           (host-rec-count-add +rec-count-entered+ 1)
                           (host-rec-count-add +rec-count-ran+ ran)
                           ran)))))))

           (defun isa.a64::a64-rec-burst (cpu most)
             "a57: run a recompiled burst of up to MOST instructions on CPU"
             (declare (type a64 cpu) (type u32 most))
             (rec-a57-block cpu #xFFFFFFFFFFFFFFFF most))

           (defun rec-run (cpu stop max)
             "drop-in for A64-RUN under a57: run until PC = STOP, refusal in A64-EXC, or MAX steps -> steps run"
             (declare (type a64 cpu) (type u64 stop) (type u32 max))
             (let ((n 0))
               (declare (type u32 n))
               (loop
                 (when (or (= (a64-pc cpu) stop) (/= (a64-exc cpu) 0) (>= n max)) (return n))
                 (let ((did (rec-a57-block cpu stop (- max n))))
                   (declare (type u32 did))
                   (if (> did 0)
                       (setq n (+ n did))
                       (progn (a64-step cpu) (setq n (+ n 1))))))))))
      '(progn
         ;; a block of A64 code: uint32_t (*)(a64 *cpu, uint8_t *wmem) -> the instructions run. A Lisp
         ;; runs no machine code: the reference interprets the guest instructions the block was made
         ;; from, with the block's exit rules (rec-reference-run), which is what the code must do
         (defhost host-code-run-wide ((entry u32) (cpu a64)) u32
           (rec-reference-run entry cpu))

         ;; the block at ENTRY and those its normal exits link to, within LEFT instructions; the
         ;; reference follows the cells as the exits' code does
         (defhost host-code-run-chain-wide ((entry u32) (cpu a64) (left u32)) u32
           (rec-reference-chain entry cpu left))

         ;; the address-keyed run loops, their links and their reference (guest.lisp, DEFINE-REC-RUN-LOOPS): the
         ;; wide space's chain entry; Horizon never enters a block at 0, a thread's return (OS-RUN stops there), so a
         ;; run that stops at 0 may go on through links
         (defmacro define-a64-run-loops ()
           `(define-rec-run-loops :a64 :step a64-step :run-chain host-code-run-chain-wide :no-block-at (0)
              :fastmem ,(and (getf (core::find-mem 'isa.a64::a64 nil) :fastmem) t)))
         (define-a64-run-loops)

         ;; Declarative CFG + DEFABI prologue + RTTI pre-translation engine (100% OS-agnostic)
         (define-rec-discover rec-a64-disc :isa a64 :abi core::aapcs64
           :decode a64-decode :fetch rec-fetch :lookup rec-lookup
           :max-funcs 16384 :max-blocks 65536)

         ;; a program that writes its own code says so by IC IVAU, a line at a time (sys.lisp, CODE-LINE-GONE)
         (defmacro define-a64-icache ()
           `(progn
              (define-rec-lines-gone ,(model-prop (isa-model 'a64) :cache-line) 4)
              (defun isa.a64::code-line-gone (ea)
                (declare (type (unsigned-byte 64) ea))
                (unless (= *rec-enabled* 0) (rec-code-line-gone ea))
                (if (= *rec-stale* 0) 0 1))))
         (define-a64-icache)

         ;; the kernel's OS-RUN (src/os/horizon/kernel/thread.lisp: a thread's A64 code up to an exception,
         ;; a jump to 0 or MAX instructions) runs blocks. Without the kernel (a build with the services
         ;; switch off) nothing would run them: the CPU would be interpreted while the run's first line says
         ;; recompiled, so that build is refused. Stale-code drops use *REC-STALE* and REC-DROP-STALE (block.lisp).
         (defmacro define-os-run ()
           (let ((name (and (find-package :os.horizon.kernel) (find-symbol "OS-RUN" :os.horizon.kernel)))
                 (host-name (and (find-package :os.horizon.kernel) (find-symbol "OS-RUN-HOST" :os.horizon.kernel)))
                 (weak-call (and (find-package :os.horizon.kernel) (find-symbol "OS-WEAK-CALL" :os.horizon.kernel)))
                 (gone (and (find-package :os.horizon.kernel) (find-symbol "OS-CODE-GONE" :os.horizon.kernel)))
                 ;; the A32 programs' blocks go by the same word; a kernel that runs none has neither of these two
                 (arm-gone (and (find-package :os.horizon.kernel) (find-symbol "OS-ARM-CODE-GONE" :os.horizon.kernel)))
                 (arm-run (and (find-package :os.horizon.kernel) (find-symbol "OS-RUN-ARM" :os.horizon.kernel)))
                 (stack-sync (and (find-package :os.horizon.kernel) (find-symbol "OS-STACK-SYNC" :os.horizon.kernel)))
                 (ios  (and (find-package :sys.ios) (find-symbol "IOS-STEPS" :sys.ios))))
             (unless (or name ios)
               (error "the A64 recompiler runs Horizon's threads (OS-RUN of src/os/horizon/kernel/thread.lisp) or a ~
                       machine step hook (src/rec/<machine>.lisp), and this build has neither (services off?): ~
                       -DXSPE_MACHINE_INTERP=ON interprets"))
             (when (and arm-run (not arm-gone))
               (error "Horizon's kernel runs A32 programs (OS-RUN-ARM) and has no OS-ARM-CODE-GONE to say that their code ~
                       went (src/os/horizon/kernel/thread.lisp)"))
             (when name
               `(progn
                  ;; a thread's run first drops the blocks of code that went: it holds no lock of the kernel here, as a
                  ;; lookup that calls rec-room holds none
                  (defun ,name (cpu max)
                    (declare (type a64 cpu) (type u32 max))
                    (when (/= *rec-stale* 0) (rec-drop-stale))
                    (if (= *rec-enabled* 0)
                        (a64-run cpu 0 max)
                        (rec-run cpu 0 max)))
                  ,@(when host-name
                      `((defun ,host-name (cpu max)
                          (declare (type a64 cpu) (type u32 max))
                          (when (/= *rec-stale* 0) (rec-drop-stale))
                          (if (= *rec-enabled* 0)
                              (a64-run cpu 0 max)
                              (,(if (and weak-call (not (isa.a64::a64-has :el3))) 'rec-run-weak 'rec-run) cpu 0 max)))))
                  ;; the kernel's OS-CODE-GONE (an SVC's or a service's, with the kernel's lock held): the range's blocks
                  ;; wait for the drop before the next run; size 0 drops every block
                  ,@(when gone
                      `((defun ,gone (a size)
                          (declare (type (unsigned-byte 64) a size))
                          (unless (= *rec-enabled* 0) (rec-code-range-gone a size))
                          ,@(when arm-gone `((,arm-gone a size)))
                          nil)))
                  ,@(when (and stack-sync (macro-function 'define-rec-stack-subspace)
                               (getf (core::find-mem 'isa.a64::a64 nil) :stack-subspace))
                      `((defun ,stack-sync (cpu lo size)
                          (declare (type a64 cpu) (type (unsigned-byte 64) lo size))
                          (rec-a64-stack-sync cpu lo size)
                          nil)))))))
         (define-os-run))))
(define-a64-runtime)

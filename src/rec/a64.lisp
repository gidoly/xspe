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
;;;; two instructions) is not translated: a build of it with this pair is
;;;; refused below; src/sys/nx/machine.cmake names no recompiler in lle.

(in-package :rec)

;; the guest's names (its state, decoder and interpreter) in REC
(eval-when (:compile-toplevel :load-toplevel :execute)
  (use-package :isa.a64 :rec)
  (when (isa.a64::a64-has :el3)
    (error "the A64 recompiler (src/rec/a64.lisp) runs EL0 code in the wide space (the models el0 and a78c); ~
            this build's model is ~(~A~), with exception levels, an MMU and interrupts it does not translate: ~
            -DXSPE_MACHINE_INTERP=ON interprets it"
           (isa-model 'isa.a64::a64))))

(define-rec-wide-space isa.a64::a64)

;;; ---- the emitters, from (rec-host-tilings 'a64 'a64) ----------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun a64-hook-p (insn)
    "no A64 instruction is a hook a run loop dispatches before a block: an SVC leaves its block by
     raising (the run returns with it pending)"
    (declare (ignore insn))
    nil)

  (defun a64-ends-block-p (insn)
    "does INSN change the flow of control: may it write the next pc (a branch), or does it always raise
     (SVC, BRK, HLT, UDF)? Ending blocks there only avoids translating code past them: an instruction
     that raises for some of its fields (an undefined shift, a system register EL0 has not) leaves its
     block at run time when it does, so it ends none, and the blocks of the code around it stay whole"
    (or (rec-names-npc-p insn 'a64) (rec-always-raises-p insn))))

(defmacro a64-step-body (fn)
  "Run one decoded EL0 instruction. Leave the block on a fault, a nonsequential next PC, or IC IVAU hitting cached code."
  ;; A64 has no delay slot. Specialize on instruction control-flow facts so
  ;; non-branching fallbacks avoid dead npc writes/reads/compares and
  ;; always-raising instructions (SVC, BRK, HLT, UDF) return directly.
  (multiple-value-bind (pc exc bytes) (rec-step-facts 'a64)
    (let* ((insn (find fn (isa-insn-list 'a64) :key #'insn-fn))
           (npc (rec-guest-place (getf (find-control 'a64) :npc) "npc (DEFCONTROL :npc)" 'a64))
           (icache-p (eq fn (insn-fn (find-insn 'a64 'isa.a64::sys))))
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
                  (/= next fallthrough)))))))))

;;; ---- the state and the step entry ----------------------------------------------------

(defun rec-fetch (addr)
  "the instruction word at ADDR, as a64-step fetches it (the wide space, the address masked)"
  (declare (type u64 addr))
  (with-isa (a64) (mem 32 addr)))

;; the interpreter for one instruction, called from recompiled code for a word no instruction
;; decodes: one step at (a64-pc cpu), which raises :illegal; true when the block must be left
(define-rec-step-entry a64 a64-step)

;; Wire build-time DEFINSN self-loop idiom matcher (gated in O(1) by Pass-1 *rec-blk-feats*) when idiom.lisp is loaded
(defmacro define-a64-rec-idiom ()
  (when (and (macro-function 'define-rec-idiom) (macro-function 'define-rec-guest-idiom))
    '(progn
       (define-rec-idiom a64id :isa isa.a64::a64 :decode isa.a64::a64-decode)
       (define-rec-guest-idiom :a64 a64id))))
(define-a64-rec-idiom)

;; A64 as a guest of the recompiler (guest.lisp): its emitters from (rec-host-tilings 'a64 'a64), its block
;; ends, an interpreter entry per instruction (rec_step_<index>: a direct call the host predicts),
;; its translator and lookup, its blocks linked, and an exit after RET, BR or BLR whose cells name other blocks
;; going on through the table (its blocks are keyed by their address alone: the table probe, hosts.lisp)
(define-rec-guest :a64 :isa a64 :prefix rec :decode a64-decode :fetch rec-fetch
  :plans (rec-host-tilings 'a64 'a64) :ends-block-p a64-ends-block-p :hook-p a64-hook-p
  :step a64-step-body :step-default rec-step :chain t :probe t)

;; a block of A64 code: uint32_t (*)(a64 *cpu, uint8_t *wmem) -> the instructions run. A Lisp
;; runs no machine code: the reference interprets the guest instructions the block was made
;; from, with the block's exit rules (rec-reference-run), which is what the code must do
(defhost host-code-run-wide ((entry u32) (cpu a64)) u32
  (rec-reference-run entry cpu))

;; the block at ENTRY and those its normal exits link to, within LEFT instructions; the
;; reference follows the cells as the exits' code does
(defhost host-code-run-chain-wide ((entry u32) (cpu a64) (left u32)) u32
  (rec-reference-chain entry cpu left))

;;; ---- run loops ------------------------------------------------------------------------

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

;;; ---- Horizon's thread runs ------------------------------------------------------------

;; the kernel's OS-RUN (src/os/horizon/kernel/thread.lisp: a thread's A64 code up to an exception,
;; a jump to 0 or MAX instructions) runs blocks. Without the kernel (a build with the services
;; switch off) nothing would run them: the CPU would be interpreted while the run's first line says
;; recompiled, so that build is refused. Stale-code drops use *REC-STALE* and REC-DROP-STALE (block.lisp).
(defmacro define-os-run ()
  (let ((name (and (find-package :os.horizon.kernel) (find-symbol "OS-RUN" :os.horizon.kernel)))
        (gone (and (find-package :os.horizon.kernel) (find-symbol "OS-CODE-GONE" :os.horizon.kernel)))
        (ios  (and (find-package :sys.ios) (find-symbol "IOS-STEPS" :sys.ios))))
    (unless (or name ios)
      (error "the A64 recompiler runs Horizon's threads (OS-RUN of src/os/horizon/kernel/thread.lisp) or a ~
              machine step hook (src/rec/<machine>.lisp), and this build has neither (services off?): ~
              -DXSPE_MACHINE_INTERP=ON interprets"))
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
         ;; the kernel's OS-CODE-GONE (an SVC's or a service's, with the kernel's lock held): the range's blocks
         ;; wait for the drop before the next run; size 0 drops every block
         ,@(when gone
             `((defun ,gone (a size)
                 (declare (type (unsigned-byte 64) a size))
                 (unless (= *rec-enabled* 0) (rec-code-range-gone a size))
                 nil)))))))

(define-os-run)

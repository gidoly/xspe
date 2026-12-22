;;;; sreg.lisp - the a57 model's system registers: a table of their encodings, the exception levels that reach them, where each is kept.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each register of the Cortex-A57 at EL0-EL3 that MRS and MSR reach, by
;;;; its encoding op0:op1:CRn:CRm:op2 ([SAILARM] sysregs.sail and
;;;; v8_base.sail's register accessors, AArch64.SysRegRead/Write; the
;;;; IMPLEMENTATION DEFINED ones of [A57TRM] 4.3 *(unverified)*, as QEMU's
;;;; target/arm/cortex-regs.c has them). A line:
;;;;
;;;;   (name (op0 op1 crn crm op2) access [kind] [:reset v] [:flush t] [:ro t] [:wo t])
;;;;
;;;; ACCESS is who reaches it (sys.lisp, A64-SR-ACCESS):
;;;;
;;;;   :el1 :el2 :el3  that exception level and above; below it, UNDEFINED
;;;;   :el0            any level
;;;;   other keywords  a rule of its own: the EL0 controls (SCTLR_EL1.UCT,
;;;;                   UMA; CNTKCTL_EL1; PMUSERENR_EL0), the FP enables
;;;;                   (CPACR_EL1.FPEN, CPTR_EL2.TFP, CPTR_EL3.TFP), CNTPS
;;;;                   (Secure EL1 with SCR_EL3.ST), the A57's own
;;;;                   registers (ACTLR_EL3 and ACTLR_EL2 enables), the
;;;;                   counters at EL1 (CNTHCTL_EL2)
;;;;
;;;; KIND is where its value is: :store (the default) a slot of the array
;;;; A64-SR, index +SR-<name>+, written as it is (RES0 bits kept: what
;;;; software writes it reads back); :const a model property or 0; a
;;;; keyword of its own (:nzcv, :daif, :spsel ...), which sys.lisp reads
;;;; and writes. :flush: a write empties the TLB (mmu.lisp). :ro: MSR is
;;;; UNDEFINED; :wo: MRS is. :reset: the value at reset (A64-RESET), else 0.
;;;; Every other encoding is UNDEFINED, except the ID space op0 3, op1 0,
;;;; CRn 0, CRm 1-7, which reads as zero at EL1 [SAILARM] (the ID
;;;; registers not allocated in ARMv8.0, RAZ).
;;;;
;;;; Not here, and named: the AArch32 system registers of an EL using
;;;; AArch32 (refused, el.lisp); the GIC system registers (the A57 has the
;;;; memory-mapped GICv2 interface only, ID_AA64PFR0_EL1.GIC 0); the RAS and
;;;; PMU counting (the PMU registers are state: no event counts); the
;;;; debug registers are state, and no breakpoint, watchpoint or step is
;;;; taken.

(in-package :isa.a64)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun a64-has (&rest features)
    "does the build's A64 model have FEATURES? (a constant at transpile time)"
    (model-has-all (isa-model 'a64) features))

  (defparameter *a57-sysregs*
    '(;; identification
      (midr-el1 (3 0 0 0 0) :el1 :midr :ro t)
      (mpidr-el1 (3 0 0 0 5) :el1 :mpidr :ro t)
      (revidr-el1 (3 0 0 0 6) :el1 :const :ro t)
      (id-pfr0-el1 (3 0 0 1 0) :el1 :const :ro t)
      (id-pfr1-el1 (3 0 0 1 1) :el1 :const :ro t)
      (id-dfr0-el1 (3 0 0 1 2) :el1 :const :ro t)
      (id-afr0-el1 (3 0 0 1 3) :el1 :const :ro t)
      (id-mmfr0-el1 (3 0 0 1 4) :el1 :const :ro t)
      (id-mmfr1-el1 (3 0 0 1 5) :el1 :const :ro t)
      (id-mmfr2-el1 (3 0 0 1 6) :el1 :const :ro t)
      (id-mmfr3-el1 (3 0 0 1 7) :el1 :const :ro t)
      (id-isar0-el1 (3 0 0 2 0) :el1 :const :ro t)
      (id-isar1-el1 (3 0 0 2 1) :el1 :const :ro t)
      (id-isar2-el1 (3 0 0 2 2) :el1 :const :ro t)
      (id-isar3-el1 (3 0 0 2 3) :el1 :const :ro t)
      (id-isar4-el1 (3 0 0 2 4) :el1 :const :ro t)
      (id-isar5-el1 (3 0 0 2 5) :el1 :const :ro t)
      (mvfr0-el1 (3 0 0 3 0) :el1 :const :ro t)
      (mvfr1-el1 (3 0 0 3 1) :el1 :const :ro t)
      (mvfr2-el1 (3 0 0 3 2) :el1 :const :ro t)
      (id-aa64pfr0-el1 (3 0 0 4 0) :el1 :const :ro t)
      (id-aa64pfr1-el1 (3 0 0 4 1) :el1 :const :ro t)
      (id-aa64dfr0-el1 (3 0 0 5 0) :el1 :const :ro t)
      (id-aa64dfr1-el1 (3 0 0 5 1) :el1 :const :ro t)
      (id-aa64afr0-el1 (3 0 0 5 4) :el1 :const :ro t)
      (id-aa64afr1-el1 (3 0 0 5 5) :el1 :const :ro t)
      (id-aa64isar0-el1 (3 0 0 6 0) :el1 :const :ro t)
      (id-aa64isar1-el1 (3 0 0 6 1) :el1 :const :ro t)
      (id-aa64mmfr0-el1 (3 0 0 7 0) :el1 :const :ro t)
      (id-aa64mmfr1-el1 (3 0 0 7 1) :el1 :const :ro t)
      (ccsidr-el1 (3 1 0 0 0) :el1 :ccsidr :ro t)
      (clidr-el1 (3 1 0 0 1) :el1 :const :ro t)
      (aidr-el1 (3 1 0 0 7) :el1 :const :ro t)
      (csselr-el1 (3 2 0 0 0) :el1)
      (ctr-el0 (3 3 0 0 1) :el0-uct :const :ro t)
      (dczid-el0 (3 3 0 0 7) :el0 :dczid :ro t)
      (vpidr-el2 (3 4 0 0 0) :el2)
      (vmpidr-el2 (3 4 0 0 5) :el2)
      ;; control
      (sctlr-el1 (3 0 1 0 0) :el1 :store :flush t)
      (actlr-el1 (3 0 1 0 1) :el1)
      (cpacr-el1 (3 0 1 0 2) :el1)
      (sctlr-el2 (3 4 1 0 0) :el2 :store :flush t)
      (actlr-el2 (3 4 1 0 1) :el2)
      (hcr-el2 (3 4 1 1 0) :el2 :store :flush t)
      (mdcr-el2 (3 4 1 1 1) :el2)
      (cptr-el2 (3 4 1 1 2) :el2)
      (hstr-el2 (3 4 1 1 3) :el2)
      (hacr-el2 (3 4 1 1 7) :el2)
      (sctlr-el3 (3 6 1 0 0) :el3 :store :flush t)
      (actlr-el3 (3 6 1 0 1) :el3)
      (scr-el3 (3 6 1 1 0) :el3 :store :flush t)
      (sder32-el3 (3 6 1 1 1) :el3)
      (cptr-el3 (3 6 1 1 2) :el3)
      (mdcr-el3 (3 6 1 3 1) :el3)
      ;; translation
      (ttbr0-el1 (3 0 2 0 0) :el1 :store :flush t)
      (ttbr1-el1 (3 0 2 0 1) :el1 :store :flush t)
      (tcr-el1 (3 0 2 0 2) :el1 :store :flush t)
      (ttbr0-el2 (3 4 2 0 0) :el2 :store :flush t)
      (tcr-el2 (3 4 2 0 2) :el2 :store :flush t)
      (vttbr-el2 (3 4 2 1 0) :el2 :store :flush t)
      (vtcr-el2 (3 4 2 1 2) :el2 :store :flush t)
      (ttbr0-el3 (3 6 2 0 0) :el3 :store :flush t)
      (tcr-el3 (3 6 2 0 2) :el3 :store :flush t)
      (dacr32-el2 (3 4 3 0 0) :el2)
      ;; PSTATE and the exception state
      (spsr-el1 (3 0 4 0 0) :el1)
      (elr-el1 (3 0 4 0 1) :el1)
      (sp-el0 (3 0 4 1 0) :el1 :sp-el0)
      (spsel (3 0 4 2 0) :el1 :spsel)
      (currentel (3 0 4 2 2) :el1 :currentel :ro t)
      (nzcv (3 3 4 2 0) :el0 :nzcv)
      (daif (3 3 4 2 1) :el0-uma :daif)
      (fpcr (3 3 4 4 0) :el0-fp :fpcr)
      (fpsr (3 3 4 4 1) :el0-fp :fpsr)
      (spsr-el2 (3 4 4 0 0) :el2)
      (elr-el2 (3 4 4 0 1) :el2)
      (sp-el1 (3 4 4 1 0) :el2 :sp-el1)
      (spsr-irq (3 4 4 3 0) :el2)
      (spsr-abt (3 4 4 3 1) :el2)
      (spsr-und (3 4 4 3 2) :el2)
      (spsr-fiq (3 4 4 3 3) :el2)
      (spsr-el3 (3 6 4 0 0) :el3)
      (elr-el3 (3 6 4 0 1) :el3)
      (sp-el2 (3 6 4 1 0) :el3 :sp-el2)
      ;; faults
      (ifsr32-el2 (3 4 5 0 1) :el2)
      (afsr0-el1 (3 0 5 1 0) :el1)
      (afsr1-el1 (3 0 5 1 1) :el1)
      (esr-el1 (3 0 5 2 0) :el1)
      (afsr0-el2 (3 4 5 1 0) :el2)
      (afsr1-el2 (3 4 5 1 1) :el2)
      (esr-el2 (3 4 5 2 0) :el2)
      (fpexc32-el2 (3 4 5 3 0) :el2)
      (afsr0-el3 (3 6 5 1 0) :el3)
      (afsr1-el3 (3 6 5 1 1) :el3)
      (esr-el3 (3 6 5 2 0) :el3)
      (far-el1 (3 0 6 0 0) :el1)
      (far-el2 (3 4 6 0 0) :el2)
      (hpfar-el2 (3 4 6 0 4) :el2)
      (far-el3 (3 6 6 0 0) :el3)
      (par-el1 (3 0 7 4 0) :el1)
      ;; the PMU, as state (no events counted)
      (pmintenset-el1 (3 0 9 14 1) :el1 :pmint-set)
      (pmintenclr-el1 (3 0 9 14 2) :el1 :pmint-clr)
      (pmcr-el0 (3 3 9 12 0) :el0-pmu :pmcr :reset #x41013000)
      (pmcntenset-el0 (3 3 9 12 1) :el0-pmu :pmcnt-set)
      (pmcntenclr-el0 (3 3 9 12 2) :el0-pmu :pmcnt-clr)
      (pmovsclr-el0 (3 3 9 12 3) :el0-pmu :pmovs-clr)
      (pmswinc-el0 (3 3 9 12 4) :el0-pmu :ignore :wo t)
      (pmselr-el0 (3 3 9 12 5) :el0-pmu)
      (pmceid0-el0 (3 3 9 12 6) :el0-pmu :const :ro t)
      (pmceid1-el0 (3 3 9 12 7) :el0-pmu :const :ro t)
      (pmccntr-el0 (3 3 9 13 0) :el0-pmccntr :pmccntr)
      (pmxevtyper-el0 (3 3 9 13 1) :el0-pmu)
      (pmxevcntr-el0 (3 3 9 13 2) :el0-pmu)
      (pmuserenr-el0 (3 3 9 14 0) :el0-pmuserenr)
      (pmovsset-el0 (3 3 9 14 3) :el0-pmu :pmovs-set)
      (pmccfiltr-el0 (3 3 14 15 7) :el0-pmu)
      ;; memory attributes
      (mair-el1 (3 0 10 2 0) :el1 :store :flush t)
      (amair-el1 (3 0 10 3 0) :el1)
      (mair-el2 (3 4 10 2 0) :el2 :store :flush t)
      (amair-el2 (3 4 10 3 0) :el2)
      (mair-el3 (3 6 10 2 0) :el3 :store :flush t)
      (amair-el3 (3 6 10 3 0) :el3)
      ;; vectors, reset
      (vbar-el1 (3 0 12 0 0) :el1)
      (isr-el1 (3 0 12 1 0) :el1 :isr :ro t)
      (vbar-el2 (3 4 12 0 0) :el2)
      (vbar-el3 (3 6 12 0 0) :el3)
      (rvbar-el3 (3 6 12 0 1) :el3 :rvbar :ro t)
      (rmr-el3 (3 6 12 0 2) :el3 :rmr :reset 1)
      ;; thread and context identifiers
      (contextidr-el1 (3 0 13 0 1) :el1)
      (tpidr-el1 (3 0 13 0 4) :el1)
      (tpidr-el0 (3 3 13 0 2) :el0 :tpidr)
      (tpidrro-el0 (3 3 13 0 3) :el0-tpidrro :tpidrro)
      (tpidr-el2 (3 4 13 0 2) :el2)
      (tpidr-el3 (3 6 13 0 2) :el3)
      ;; the generic timer
      (cntkctl-el1 (3 0 14 1 0) :el1)
      (cntfrq-el0 (3 3 14 0 0) :el0-cntfrq)
      (cntpct-el0 (3 3 14 0 1) :el0-cntpct :cntpct :ro t)
      (cntvct-el0 (3 3 14 0 2) :el0-cntvct :cntvct :ro t)
      (cntp-tval-el0 (3 3 14 2 0) :el0-cntp :tval-p)
      (cntp-ctl-el0 (3 3 14 2 1) :el0-cntp :ctl-p)
      (cntp-cval-el0 (3 3 14 2 2) :el0-cntp)
      (cntv-tval-el0 (3 3 14 3 0) :el0-cntv :tval-v)
      (cntv-ctl-el0 (3 3 14 3 1) :el0-cntv :ctl-v)
      (cntv-cval-el0 (3 3 14 3 2) :el0-cntv)
      (cntvoff-el2 (3 4 14 0 3) :el2)
      (cnthctl-el2 (3 4 14 1 0) :el2 :store :reset 3)
      (cnthp-tval-el2 (3 4 14 2 0) :el2 :tval-hp)
      (cnthp-ctl-el2 (3 4 14 2 1) :el2 :ctl-hp)
      (cnthp-cval-el2 (3 4 14 2 2) :el2)
      (cntps-tval-el1 (3 7 14 2 0) :cntps :tval-ps)
      (cntps-ctl-el1 (3 7 14 2 1) :cntps :ctl-ps)
      (cntps-cval-el1 (3 7 14 2 2) :cntps)
      ;; the Cortex-A57's own ([A57TRM] 4.3 *(unverified)*): enabled below EL3 by ACTLR_EL3, below EL2 by ACTLR_EL2
      (l2ctlr-el1 (3 1 11 0 2) :actlr4)
      (l2ectlr-el1 (3 1 11 0 3) :actlr5)
      (l2actlr-el1 (3 1 15 0 0) :actlr6)
      (cpuactlr-el1 (3 1 15 2 0) :actlr0)
      (cpuectlr-el1 (3 1 15 2 1) :actlr1)
      (cpumerrsr-el1 (3 1 15 2 2) :actlr0)
      (l2merrsr-el1 (3 1 15 2 3) :actlr0)
      (cbar-el1 (3 1 15 3 0) :el1 :store :ro t)
      ;; debug, as state
      (osdtrrx-el1 (2 0 0 0 2) :el1)
      (mdccint-el1 (2 0 0 2 0) :el1)
      (mdscr-el1 (2 0 0 2 2) :el1)
      (osdtrtx-el1 (2 0 0 3 2) :el1)
      (oseccr-el1 (2 0 0 6 2) :el1)
      (dbgbvr0-el1 (2 0 0 0 4) :el1) (dbgbcr0-el1 (2 0 0 0 5) :el1)
      (dbgbvr1-el1 (2 0 0 1 4) :el1) (dbgbcr1-el1 (2 0 0 1 5) :el1)
      (dbgbvr2-el1 (2 0 0 2 4) :el1) (dbgbcr2-el1 (2 0 0 2 5) :el1)
      (dbgbvr3-el1 (2 0 0 3 4) :el1) (dbgbcr3-el1 (2 0 0 3 5) :el1)
      (dbgbvr4-el1 (2 0 0 4 4) :el1) (dbgbcr4-el1 (2 0 0 4 5) :el1)
      (dbgbvr5-el1 (2 0 0 5 4) :el1) (dbgbcr5-el1 (2 0 0 5 5) :el1)
      (dbgwvr0-el1 (2 0 0 0 6) :el1) (dbgwcr0-el1 (2 0 0 0 7) :el1)
      (dbgwvr1-el1 (2 0 0 1 6) :el1) (dbgwcr1-el1 (2 0 0 1 7) :el1)
      (dbgwvr2-el1 (2 0 0 2 6) :el1) (dbgwcr2-el1 (2 0 0 2 7) :el1)
      (dbgwvr3-el1 (2 0 0 3 6) :el1) (dbgwcr3-el1 (2 0 0 3 7) :el1)
      (mdrar-el1 (2 0 1 0 0) :el1 :const :ro t)
      (oslar-el1 (2 0 1 0 4) :el1 :oslar :wo t)
      (oslsr-el1 (2 0 1 1 4) :el1 :store :ro t :reset #xA)
      (osdlr-el1 (2 0 1 3 4) :el1)
      (dbgprcr-el1 (2 0 1 4 4) :el1)
      (dbgclaimset-el1 (2 0 7 8 6) :el1 :claim-set)
      (dbgclaimclr-el1 (2 0 7 9 6) :el1 :claim-clr)
      (dbgauthstatus-el1 (2 0 7 14 6) :el1 :const :ro t)
      (mdccsr-el0 (2 3 0 1 0) :el1 :const :ro t)
      (dbgdtr-el0 (2 3 0 4 0) :el1)
      (dbgdtrrx-el0 (2 3 0 5 0) :el1)
      (dbgvcr32-el2 (2 4 0 7 0) :el2))
    "the a57 model's system registers (the header)")

  (defun sr-key (op0 op1 crn crm op2)
    "op0:op1:CRn:CRm:op2 as MRS's o0:op1:CRn:CRm:op2 number (o0 = op0 - 2)"
    (logior (ash (- op0 2) 14) (ash op1 11) (ash crn 7) (ash crm 3) op2))

  (defun sr-has-kind (entry)
    (let ((k (fourth entry))) (and k (not (member k '(:ro :wo :reset :flush))))))
  (defun sr-kind (entry) (if (sr-has-kind entry) (fourth entry) :store))
  (defun sr-access (entry) (third entry))
  (defun sr-prop (entry key) (getf (if (sr-has-kind entry) (cddddr entry) (cdddr entry)) key))
  ;; a register with a slot of A64-SR: :store, and a timer's CTL (its ENABLE and
  ;; IMASK; ISTATUS computed when read)
  (defun sr-stored (entry) (member (sr-kind entry) '(:store :ctl-p :ctl-v :ctl-hp :ctl-ps :rmr :pmcr)))

  (defun sr-const-name (entry) (intern (format nil "+SR-~A+" (symbol-name (car entry))) :isa.a64))

  (defun a57-stored-sysregs ()
    (remove-if-not #'sr-stored *a57-sysregs*)))

;; (when-a64-has (feature...) form...): FORMS, top-level, only on a model with every FEATURE
(defmacro when-a64-has ((&rest features) &body forms)
  (if (apply #'a64-has features) `(progn ,@forms) nil))

;; +SR-<NAME>+: the index in A64-SR of each stored register, and +A57-NSR+, their count (a57 only)
(defmacro define-sr-indices ()
  (when (a64-has :el3)
    (let ((i -1))
      `(progn
         ,@(mapcar (lambda (e) `(defconstant ,(sr-const-name e) ,(incf i))) (a57-stored-sysregs))
         (defconstant +a57-nsr+ ,(+ i 1))))))
(define-sr-indices)

;; in A64-RESET: each stored register with a :reset, and SCTLR_EL1, EL2, EL3 at the model's :sctlr
(defmacro define-sr-resets ()
  `(progn
     ,@(loop for e in (a57-stored-sysregs)
             for r = (sr-prop e :reset)
             when r collect `(setf (aref (a64-sr cpu) ,(sr-const-name e)) ,r))
     (setf (aref (a64-sr cpu) +sr-sctlr-el1+) ,(first (model-prop (isa-model 'a64) :sctlr))
           (aref (a64-sr cpu) +sr-sctlr-el2+) ,(second (model-prop (isa-model 'a64) :sctlr))
           (aref (a64-sr cpu) +sr-sctlr-el3+) ,(third (model-prop (isa-model 'a64) :sctlr)))))

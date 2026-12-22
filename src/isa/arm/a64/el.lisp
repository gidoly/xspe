;;;; el.lisp - the a57 model's exception levels: PSTATE, the banked stack pointers, exception entry and return, the interrupts, WFI and WFE, the generic timer, reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; ARMv8.0-A's AArch64 at EL0-EL3, as [SAILARM]'s v8_base.sail writes it
;;;; (the function named on each part below). Nothing here is defined in
;;;; the el0 model.
;;;;
;;;; PSTATE (A64-PSTATE) holds SP, EL, D A I F, IL and SS at the places
;;;; SPSR_ELx has them (GetPSRFromPSTATE): SP 0, EL 3-2, F 6, I 7, A 8, D 9,
;;;; IL 20, SS 21; N Z C V are the flags register NZCV (state.lisp). The
;;;; Cortex-A57 has no PAN, UAO, DIT, SSBS, TCO or BTYPE (ARMv8.0).
;;;; nRW (bit 4) is 0: AArch32 at any exception level is refused
;;;; (+REFUSED-AARCH32+), named where the architecture would enter it.
;;;;
;;;; The stack pointers SP_EL0 .. SP_EL3 (A64-SP): X[31] is the one PSTATE
;;;; selects (SP_EL0 when PSTATE.SP is 0, else SP_ELx of the current EL), so
;;;; an instruction reads and writes X[31] at no cost; a change of EL or of
;;;; PSTATE.SP (A64-SET-PSTATE) exchanges it, as AArch32's bank is
;;;; (src/isa/a32/mode.lisp).
;;;;
;;;; An exception (AArch64.TakeException): an instruction raises it (the
;;;; step then takes it, A64-TAKE-RAISED), or an interrupt input is pending
;;;; and unmasked at an instruction boundary (A64-TAKE-INTERRUPT). The
;;;; entry: SPSR_ELt := PSTATE, ELR_ELt := the preferred return address,
;;;; ESR_ELt (and FAR_ELt for an abort) := the syndrome (not for IRQ and
;;;; FIQ), PSTATE.EL := t, SP := 1, D A I F := 1, IL := 0, SS := 0, the pc
;;;; := VBAR_ELt + the vector: #x000 the current EL with SP_EL0, #x200 the
;;;; current EL with SP_ELx, #x400 a lower EL (AArch64; #x600, AArch32, is
;;;; refused), + #x80 IRQ, #x100 FIQ, #x180 SError. The routing:
;;;;
;;;;   undefined, SVC, BRK, an abort, an alignment fault, a trapped access
;;;;       EL1 from EL0 and EL1 (EL2 from EL0 when HCR_EL2.TGE and EL2 is
;;;;       enabled), else the current EL (AArch64.UndefinedFault ...)
;;;;   HVC  EL2 (EL3 from EL3); UNDEFINED at EL0, at EL1 with EL2
;;;;       disabled (Secure), or with SCR_EL3.HCE 0
;;;;   SMC  EL3; UNDEFINED at EL0 or with SCR_EL3.SMD 1; trapped to EL2
;;;;       from EL1 by HCR_EL2.TSC (AArch64.CheckForSMCUndefOrTrap)
;;;;   IRQ, FIQ, SError: EL3 when SCR_EL3.IRQ, FIQ, EA; else EL2 from EL0
;;;;       and EL1 when EL2 is enabled and HCR_EL2.IMO, FMO, AMO (or TGE);
;;;;       else EL1, or the current EL above it
;;;;
;;;; EL2 is enabled when SCR_EL3.NS is 1 (the A57 has no Secure EL2). The
;;;; interrupt masks (AArch64.PendingUnmaskedPhysicalInterrupts): an
;;;; interrupt routed to a higher EL is taken whatever PSTATE.I F A say;
;;;; one routed to the current EL is masked by them; one routed to a lower
;;;; EL is not taken (it waits). The virtual ones (HCR_EL2.VI, VF, VSE, or
;;;; the GIC's virtual IRQ and FIQ inputs, ORed) at EL0 and EL1 with EL2
;;;; enabled and IMO, FMO, AMO set, masked by PSTATE.I F A, to EL1.
;;;; Priority (TakePendingInterrupts): vFIQ, vIRQ, vSError, FIQ, IRQ,
;;;; SError. The preferred return of an interrupt is the instruction not
;;;; yet run. The SError syndrome is IMPLEMENTATION DEFINED: 0 here.
;;;;
;;;; Exception return (AArch64.ExceptionReturn, IllegalExceptionReturn):
;;;; ERET at EL1-EL3 restores PSTATE from SPSR_ELx and branches to ELR_ELx.
;;;; An illegal return (the EL not implemented or above the current one,
;;;; SPSR.M[1] set, EL0 with SP 1, EL2 when Secure, EL1 when HCR_EL2.TGE
;;;; with EL2 enabled, or an AArch64 SPSR to an EL that uses AArch32:
;;;; SCR_EL3.RW 0 or HCR_EL2.RW 0) keeps the EL and SP and sets PSTATE.IL;
;;;; the next instruction then raises the Illegal State exception (EC #x0E).
;;;; An SPSR with M[4] set (a return to AArch32) is refused. ERET clears the
;;;; local exclusive monitor and sets the event register.
;;;;
;;;; WFI and WFE (Hint_WFI, Hint_WFE): WFI with an interrupt pending,
;;;; masked or not (InterruptPending), goes on; WFE with the event register
;;;; set clears it and goes on; else the traps (SCTLR_EL1.nTWI and nTWE at
;;;; EL0, HCR_EL2.TWI and TWE, SCR_EL3.TWI and TWE: EC #x01) or the wait:
;;;; A64-WAIT 1 (WFI) or 2 (WFE). The step then runs nothing until a wake:
;;;; an interrupt pending (masked or not), or for WFE the event register
;;;; (cleared). The architecture lets a wait end early, so waking WFE on
;;;; an interrupt too is allowed. SEV and SEVL set the event register; SEV
;;;; calls A64-SEND-EVENT, which a machine with more cores defines again
;;;; to set theirs. Not described: the event stream of CNTKCTL_EL1.EVNTEN.
;;;;
;;;; The generic timer (AArch64.CheckTimerConditions): the counter is
;;;; A64-COUNTER (sys.lisp), which the machine defines again. The four
;;;; timers of the A57 (EL1 physical CNTP, virtual CNTV at the counter less
;;;; CNTVOFF_EL2, EL2 physical CNTHP, Secure physical CNTPS) each have CTL
;;;; (ENABLE 0, IMASK 1, ISTATUS 2) and CVAL; ISTATUS is the counter at or
;;;; past CVAL while enabled. A64-TIMER-LINES gives the machine each
;;;; timer's output, ENABLE and ISTATUS and not IMASK.
;;;;
;;;; Reset (AArch64.TakeReset, cold): EL3, SP_EL3, D A I F set, the pc at
;;;; RVBAR_EL3 (A64-RVBAR, the machine's), SCTLR_ELx at their reset values
;;;; (the model's :sctlr), SCR_EL3 0, the TLB empty, the monitor clear.

(in-package :isa.a64)

(when-a64-has (:el3)

;;; ---- the state's parts ---------------------------------------------------------------------

;; what a refusal names (A64-REFUSED), each a thing not described yet
(defconstant +refused-aarch32+ 1)   ; an exception level, or EL0, in AArch32
(defconstant +refused-granule+ 2)   ; a 16 KiB or 64 KiB translation granule (mmu.lisp)
(defconstant +refused-stage2+ 3)    ; stage 2 translation, HCR_EL2.VM (mmu.lisp)
(defconstant +refused-bigend+ 4)    ; big-endian data, SCTLR_ELx.EE or E0E (sys.lisp)

;; the exception classes (ESR_ELx.EC, AArch64.ExceptionClass) the model raises
(defconstant +ec-unknown+ #x00)
(defconstant +ec-wfx+ #x01)
(defconstant +ec-fp+ #x07)
(defconstant +ec-illegal-state+ #x0E)
(defconstant +ec-svc+ #x15)
(defconstant +ec-hvc+ #x16)
(defconstant +ec-smc+ #x17)
(defconstant +ec-sysreg+ #x18)
(defconstant +ec-iabort+ #x20)      ; + 1 when taken to the EL it came from
(defconstant +ec-pc-align+ #x22)
(defconstant +ec-dabort+ #x24)      ; + 1 when taken to the EL it came from
(defconstant +ec-sp-align+ #x26)
(defconstant +ec-serror+ #x2F)
(defconstant +ec-hw-bp+ #x30)
(defconstant +ec-sw-step+ #x32)
(defconstant +ec-hw-wp+ #x34)
(defconstant +ec-brk+ #x3C)

;; the system register's value, by name (sreg.lisp)
(defmacro sreg (name)
  `(aref (a64-sr cpu) ,(intern (format nil "+SR-~A+" (symbol-name name)) :isa.a64)))
;; the register NAME-EL1, -EL2 or -EL3 of exception level EL (1-3)
(defmacro sreg-el (name el)
  (flet ((k (n) (intern (format nil "+SR-~A-EL~D+" (symbol-name name) n) :isa.a64)))
    `(aref (a64-sr cpu) (case ,el (1 ,(k 1)) (2 ,(k 2)) (t ,(k 3))))))

(defmacro pstate-el () `(bit-field (a64-pstate cpu) 2 2))

(defun a64-el (cpu)
  "the current exception level"
  (declare (type a64 cpu))
  (bit-field (a64-pstate cpu) 2 2))

;; the index of the SP that PSTATE P selects: 0 (SP_EL0) when P.SP is 0, else P.EL
(defmacro sp-index (p) `(if (= (logand ,p 1) 0) 0 (bit-field ,p 2 2)))

(defun a64-set-pstate (cpu p)
  "PSTATE := P (SPSR's layout, NZCV apart), X[31] exchanged for the SP it selects"
  (declare (type a64 cpu) (type (unsigned-byte 32) p))
  (let ((old (sp-index (a64-pstate cpu))) (new (sp-index p)))
    (when (/= old new)
      (setf (aref (a64-sp cpu) old) (aref (a64-x cpu) 31))
      (setf (aref (a64-x cpu) 31) (aref (a64-sp cpu) new)))
    (setf (a64-pstate cpu) (logand p #x3003CD))
    nil))

(defun a64-sp-of (cpu i)
  "SP_ELi, whichever is selected"
  (declare (type a64 cpu) (type (unsigned-byte 2) i))
  (if (= i (sp-index (a64-pstate cpu))) (aref (a64-x cpu) 31) (aref (a64-sp cpu) i)))

(defun a64-set-sp-of (cpu i v)
  (declare (type a64 cpu) (type (unsigned-byte 2) i) (type (unsigned-byte 64) v))
  (if (= i (sp-index (a64-pstate cpu)))
      (setf (aref (a64-x cpu) 31) v)
      (setf (aref (a64-sp cpu) i) v))
  nil)

;; SCR_EL3.NS: 1 Non-secure below EL3 (EL2 enabled), 0 Secure
(defmacro scr-ns () `(logand (sreg scr-el3) 1))
(defun a64-el2-enabled (cpu)
  "EL2Enabled(): SCR_EL3.NS (the A57 has no Secure EL2) -> 1 or 0"
  (declare (type a64 cpu))
  (logand (aref (a64-sr cpu) +sr-scr-el3+) 1))
(defun a64-secure (cpu)
  "the current Security state: 1 Secure (EL3, or SCR_EL3.NS 0), 0 Non-secure"
  (declare (type a64 cpu))
  (if (or (= (a64-el cpu) 3) (= (logand (aref (a64-sr cpu) +sr-scr-el3+) 1) 0)) 1 0))

;; HCR_EL2's bit N while EL2 is enabled, else 0
(defmacro hcr-bit (n) `(if (= (scr-ns) 1) (bit-at (sreg hcr-el2) ,n) 0))

;;; ---- exception entry ------------------------------------------------------------------

;; the target of an exception that goes to EL1 from EL0 and EL1 (EL2 from EL0
;; with HCR_EL2.TGE), else to the current EL (AArch64.UndefinedFault's routing)
(defun a64-route-low (cpu)
  (declare (type a64 cpu))
  (let ((el (a64-el cpu)))
    (cond ((> el 1) el)
          ((and (= el 0) (= (hcr-bit 27) 1)) 2)
          (t 1))))

;; the target of a debug exception (HW BP, SW step, HW WP, BRK): to EL2 from
;; EL0/EL1 when EL2 is enabled and MDCR_EL2.TDE (bit 8) is 1, else A64-ROUTE-LOW
(defun a64-route-debug (cpu)
  (declare (type a64 cpu))
  (let ((el (a64-el cpu)))
    (if (and (< el 2)
             (= (a64-el2-enabled cpu) 1)
             (= (bit-at (aref (a64-sr cpu) +sr-mdcr-el2+) 8) 1))
        2
        (a64-route-low cpu))))

(defun a64-take (cpu target vect ec iss far farv ret)
  "AArch64.TakeException: enter exception level TARGET at VBAR_ELtarget + the vector
   (VECT the type's offset: 0 synchronous, #x80 IRQ, #x100 FIQ, #x180 SError), ESR := EC:IL:ISS
   (EC #xFF: IRQ and FIQ, no syndrome), FAR := FAR when FARV, ELR := RET"
  (declare (type a64 cpu) (type (unsigned-byte 2) target) (type (unsigned-byte 16) vect)
           (type (unsigned-byte 8) ec) (type (unsigned-byte 32) iss) (type (unsigned-byte 64) far)
           (type (unsigned-byte 1) farv) (type (unsigned-byte 64) ret))
  (let* ((p (a64-pstate cpu))
         (el (bit-field p 2 2))
         (off (cond ((> target el) #x400) ((= (logand p 1) 1) #x200) (t 0)))
         (spsr (logior p (ash (a64-nzcv cpu) 28))))
    (when (/= ec #xFF)
      ;; aborts and the like taken to the EL they came from have the next class
      (let ((e (if (and (= target el) (or (= ec +ec-iabort+) (= ec +ec-dabort+))) (+ ec 1) ec)))
        ;; IL: 1 (a 32-bit instruction); an abort's ISS with ISV 0 has IL 1 too
        (setf (sreg-el esr target) (logior (ash e 26) (ash 1 25) (logand iss #x1FFFFFF))))
      (when (= farv 1) (setf (sreg-el far target) far)))
    (setf (sreg-el spsr target) spsr)
    (setf (sreg-el elr target) ret)
    ;; EL := target, SP := 1, D A I F := 1, IL := 0, SS := 0
    (a64-set-pstate cpu (logior (ash target 2) 1 #x3C0))
    (let ((pc (logior (logand (sreg-el vbar target) (wrap 64 (lognot #x7FF))) (+ off vect))))
      (setf (a64-pc cpu) pc (a64-npc cpu) pc))
    (setf (a64-exc cpu) 0 (a64-wait cpu) 0)
    nil))

;; the step's: take the exception the instruction at the pc raised (its A64-EXC):
;; :illegal UNDEFINED (EC 0), :syscall SVC (EC #x15, ISS imm16, to return past
;; it), :breakpoint BRK (EC #x3C, ISS imm16), :sync the record's (A64-XEC ...).
;; INSN is the instruction's word. A refusal is left for the machine.
(defun a64-take-raised (cpu insn)
  (declare (type a64 cpu) (type (unsigned-byte 32) insn))
  (let ((e (a64-exc cpu)) (pc (a64-pc cpu)))
    (cond ((= e +exc-illegal+)
           (a64-take cpu (a64-route-low cpu) 0 +ec-unknown+ 0 0 0 pc))
          ((= e +exc-syscall+)
           (a64-take cpu (a64-route-low cpu) 0 +ec-svc+ (bit-field insn 5 16) 0 0 (wrap 64 (+ pc 4))))
          ((= e +exc-breakpoint+)
           ;; to EL2 from EL0 and EL1 also with MDCR_EL2.TDE (AArch64.SoftwareBreakpoint)
           (a64-take cpu (a64-route-debug cpu)
                     0 +ec-brk+ (bit-field insn 5 16) 0 0 pc))
          ((= e +exc-sync+)
           (a64-take cpu (if (= (a64-xel cpu) 0) (a64-route-low cpu) (a64-xel cpu)) 0 (a64-xec cpu)
                     (a64-xiss cpu) (a64-xfar cpu) (a64-xfarv cpu)
                     (if (= (a64-xnext cpu) 1) (wrap 64 (+ pc 4)) pc))))
    nil))

;; in a body: raise the synchronous exception of class EC with ISS, to EL
;; (0: A64-ROUTE-LOW's), returning past the instruction when NEXT is 1,
;; with FAR when given
(defmacro raise-sync (ec iss &key (el 0) (next 0) (far nil))
  `(progn
     (setf (a64-xec cpu) ,ec (a64-xiss cpu) ,iss (a64-xel cpu) ,el (a64-xnext cpu) ,next
           (a64-xfarv cpu) ,(if far 1 0) (a64-xfar cpu) ,(or far 0))
     (raise :sync)))

;; the same outside a body (a function: mmu.lisp's faults): the record and
;; the code, no exit; the caller leaves the body (A64-VA-READ8 ...)
(defun a64-pend-sync (cpu ec iss el far)
  (declare (type a64 cpu) (type (unsigned-byte 8) ec) (type (unsigned-byte 32) iss)
           (type (unsigned-byte 2) el) (type (unsigned-byte 64) far))
  (setf (a64-xec cpu) ec (a64-xiss cpu) iss (a64-xel cpu) el (a64-xnext cpu) 0
        (a64-xfarv cpu) 1 (a64-xfar cpu) far (a64-exc cpu) +exc-sync+)
  nil)

(defun a64-refuse (cpu what)
  "refuse WHAT (a +REFUSED-...+): recorded, and the step stops (A64-EXC +EXC-REFUSED+)"
  (declare (type a64 cpu) (type (unsigned-byte 8) what))
  (setf (a64-refused cpu) what (a64-exc cpu) +exc-refused+)
  nil)

;;; ---- interrupts ------------------------------------------------------------------------

;; the virtual interrupts pending at EL0 and EL1 with EL2 enabled and TGE 0:
;; bits 2 SError, 1 IRQ, 0 FIQ (HCR_EL2.VSE, VI, VF or the GIC's inputs, each
;; where AMO, IMO, FMO routes it)
(defun a64-virtual-pending (cpu)
  (declare (type a64 cpu))
  (if (and (< (a64-el cpu) 2) (= (a64-el2-enabled cpu) 1) (= (bit-at (aref (a64-sr cpu) +sr-hcr-el2+) 27) 0))
      (let* ((h (aref (a64-sr cpu) +sr-hcr-el2+))
             (f (logand (logior (bit-at h 6) (a64-vfiq cpu)) (bit-at h 3)))
             (i (logand (logior (bit-at h 7) (a64-virq cpu)) (bit-at h 4)))
             (s (logand (bit-at h 8) (bit-at h 5))))
        (logior (ash s 2) (ash i 1) f))
      0))

(defun a64-interrupt-pending (cpu)
  "InterruptPending(): a physical or a virtual interrupt pending, masked or not -> 1 or 0"
  (declare (type a64 cpu))
  (if (or (= (logior (a64-irq cpu) (a64-fiq cpu) (a64-serror cpu)) 1) (/= (a64-virtual-pending cpu) 0)) 1 0))

;; the physical interrupts pending and not masked: bits 2 SError, 1 IRQ, 0 FIQ
;; (AArch64.PendingUnmaskedPhysicalInterrupts, ARMv8.0: no NMI)
(defun a64-physical-unmasked (cpu)
  (declare (type a64 cpu))
  (let* ((el (a64-el cpu))
         (pending (logior (ash (a64-serror cpu) 2) (ash (a64-irq cpu) 1) (a64-fiq cpu)))
         (mask (bit-field (a64-pstate cpu) 6 3))     ; A I F
         (scr (aref (a64-sr cpu) +sr-scr-el3+))
         (route3 (logior (ash (bit-at scr 3) 2) (ash (bit-at scr 1) 1) (bit-at scr 2))))
    (when (= (a64-el2-enabled cpu) 1)
      (let* ((h (aref (a64-sr cpu) +sr-hcr-el2+))
             (over (if (= (bit-at h 27) 1) 7 (logior (ash (bit-at h 5) 2) (ash (bit-at h 4) 1) (bit-at h 3)))))
        (cond ((< el 2) (setq mask (logand mask (logxor over 7))))
              ((and (= el 2) (= (bit-at h 27) 0)) (setq mask (logior mask (logxor over 7)))))))
    (if (/= el 3)
        (setq mask (logand mask (logxor route3 7)))
        (setq mask (logior mask (logxor route3 7))))
    (logand pending (logxor mask 7))))

;; take FIQ, IRQ or SError (AArch64.TakePhysical*Exception) at offset VECT,
;; routed by SCR_EL3's bit S3 and HCR_EL2's bit H2
(defun a64-take-physical (cpu vect s3 h2)
  (declare (type a64 cpu) (type (unsigned-byte 16) vect) (type (unsigned-byte 6) s3) (type (unsigned-byte 6) h2))
  (let* ((el (a64-el cpu))
         (h (aref (a64-sr cpu) +sr-hcr-el2+))
         (target (cond ((= (bit-at (aref (a64-sr cpu) +sr-scr-el3+) s3) 1) 3)
                       ((= el 3) 3)
                       ((or (= el 2)
                            (and (= (a64-el2-enabled cpu) 1) (or (= (bit-at h 27) 1) (= (bit-at h h2) 1))))
                        2)
                       (t 1))))
    (if (= vect #x180)
        (a64-take cpu target vect +ec-serror+ 0 0 0 (a64-pc cpu))
        (a64-take cpu target vect #xFF 0 0 0 (a64-pc cpu)))))

(defun a64-take-interrupt (cpu)
  "TakePendingInterrupts: the first of vFIQ, vIRQ, vSError, FIQ, IRQ, SError pending and
   unmasked, taken before the instruction at the pc -> 1; else 0"
  (declare (type a64 cpu))
  (let* ((m (bit-field (a64-pstate cpu) 6 3))
         (v (logand (a64-virtual-pending cpu) (logxor m 7)))
         (p (a64-physical-unmasked cpu)))
    (cond ((= (logior v p) 0) 0)
          ((= (logand v 1) 1) (a64-take cpu 1 #x100 #xFF 0 0 0 (a64-pc cpu)) 1)
          ((= (logand v 2) 2) (a64-take cpu 1 #x80 #xFF 0 0 0 (a64-pc cpu)) 1)
          ((= (logand v 4) 4)
           ;; a virtual SError is taken once: HCR_EL2.VSE clears
           (setf (aref (a64-sr cpu) +sr-hcr-el2+) (logand (aref (a64-sr cpu) +sr-hcr-el2+) (wrap 64 (lognot #x100))))
           (a64-take cpu 1 #x180 +ec-serror+ 0 0 0 (a64-pc cpu)) 1)
          ((= (logand p 1) 1) (a64-take-physical cpu #x100 2 3) 1)
          ((= (logand p 2) 2) (a64-take-physical cpu #x80 1 4) 1)
          (t (a64-take-physical cpu #x180 3 5) 1))))

;;; ---- exception return ------------------------------------------------------------------

;; AArch64.BranchAddr for EL: the top byte ignored (TCR's TBI) is replaced by
;; bit 55's sign at EL0 and EL1, by zeros above
(defun a64-branch-addr (cpu a el)
  (declare (type a64 cpu) (type (unsigned-byte 64) a) (type (unsigned-byte 2) el))
  (let ((tbi (case el
               ((0 1) (if (= (bit-at a 55) 1) (bit-at (aref (a64-sr cpu) +sr-tcr-el1+) 38)
                          (bit-at (aref (a64-sr cpu) +sr-tcr-el1+) 37)))
               (2 (bit-at (aref (a64-sr cpu) +sr-tcr-el2+) 20))
               (t (bit-at (aref (a64-sr cpu) +sr-tcr-el3+) 20)))))
    (cond ((= tbi 0) a)
          ((and (< el 2) (= (bit-at a 55) 1)) (logior a #xFF00000000000000))
          (t (logand a #x00FFFFFFFFFFFFFF)))))

;; IllegalExceptionReturn(SPSR) for the target EL T, M[4] 0 -> 1 illegal
(defun a64-illegal-return (cpu spsr)
  (declare (type a64 cpu) (type (unsigned-byte 64) spsr))
  (let ((tel (bit-field spsr 2 2)) (el (a64-el cpu)) (ns (a64-el2-enabled cpu)))
    (if (or (= (bit-at spsr 1) 1)
            (and (= tel 0) (= (bit-at spsr 0) 1))
            (> tel el)
            (and (= tel 2) (= ns 0))
            ;; an EL below EL3 in AArch32 (SCR_EL3.RW 0; EL1 also HCR_EL2.RW 0 with EL2 enabled)
            (and (< tel 3) (> tel 0) (= (bit-at (aref (a64-sr cpu) +sr-scr-el3+) 10) 0))
            (and (= tel 1) (= ns 1) (= (bit-at (aref (a64-sr cpu) +sr-hcr-el2+) 31) 0))
            (and (= tel 1) (= ns 1) (= (bit-at (aref (a64-sr cpu) +sr-hcr-el2+) 27) 1)))
        1 0)))

(defun a64-eret (cpu)
  "AArch64.ExceptionReturn from the current EL (1-3): PSTATE from SPSR_ELx, NZCV too, the
   monitor clear, the event register set -> the pc to branch to (ELR_ELx); a return to AArch32
   is refused (A64-EXC +EXC-REFUSED+)"
  (declare (type a64 cpu))
  (let* ((el (a64-el cpu))
         (spsr (sreg-el spsr el))
         (elr (sreg-el elr el)))
    (if (= (bit-at spsr 4) 1)
        (progn (a64-refuse cpu +refused-aarch32+) 0)
        (progn
          (setf (a64-nzcv cpu) (bit-field spsr 28 4))
          (if (= (a64-illegal-return cpu spsr) 1)
              ;; IL set, D A I F, SS restored; EL and SP kept
              (a64-set-pstate cpu (logior (logand (a64-pstate cpu) #xD) (logand spsr #x2003C0) #x100000))
              (a64-set-pstate cpu (logand spsr #x3003CD)))
          (setf (a64-excl-on cpu) 0 (a64-event cpu) 1)
          (a64-branch-addr cpu elr (a64-el cpu))))))

;;; ---- WFI, WFE, SEV ---------------------------------------------------------------------

(declaim (notinline a64-send-event))
(defun a64-send-event (cpu)
  "SEV's event to the other cores of the system: nothing with one core; a machine with
   more defines it again, to set their event registers (A64-EVENT)"
  (declare (type a64 cpu) (ignore cpu))
  nil)

;; the trap of WFI (WFE when E is 1), AArch64.CheckForWFxTrap at each level: the target EL, or 0
(defun a64-wfx-trap (cpu e)
  (declare (type a64 cpu) (type (unsigned-byte 1) e))
  (let ((el (a64-el cpu)))
    (cond ((and (= el 0) (= (bit-at (aref (a64-sr cpu) +sr-sctlr-el1+) (if (= e 1) 18 16)) 0))
           (if (= (bit-at (aref (a64-sr cpu) +sr-hcr-el2+) 27) 1) (if (= (a64-el2-enabled cpu) 1) 2 1) 1))
          ((and (< el 2) (= (a64-el2-enabled cpu) 1) (= (bit-at (aref (a64-sr cpu) +sr-hcr-el2+) (if (= e 1) 14 13)) 1)) 2)
          ((and (< el 3) (= (bit-at (aref (a64-sr cpu) +sr-scr-el3+) (if (= e 1) 13 12)) 1)) 3)
          (t 0))))

(defun a64-wake (cpu)
  "the step's, while A64-WAIT is not 0: an interrupt pending, or for WFE the event
   register (cleared), ends the wait -> 1; else 0"
  (declare (type a64 cpu))
  (cond ((= (a64-interrupt-pending cpu) 1) (setf (a64-wait cpu) 0) 1)
        ((and (= (a64-wait cpu) 2) (= (a64-event cpu) 1)) (setf (a64-wait cpu) 0 (a64-event cpu) 0) 1)
        (t 0)))

;;; ---- the generic timer -----------------------------------------------------------------

;; a timer's output: ENABLE (CTL bit 0) and not IMASK (bit 1), and the count at or past CVAL
(defmacro timer-out (ctl cval count bit)
  `(let ((c ,ctl))
     (if (and (= (logand c 3) 1) (>= ,count ,cval)) ,(ash 1 bit) 0)))

;; a timer's CTL as MRS reads it: ENABLE, IMASK, and ISTATUS (bit 2) with ENABLE and the
;; count at or past CVAL
(defmacro timer-ctl (ctl cval count)
  `(let ((c ,ctl))
     (logior (logand c 3) (if (and (= (logand c 1) 1) (>= ,count ,cval)) 4 0))))

(defun a64-timer-lines (cpu)
  "each timer's output, ENABLE and ISTATUS and not IMASK: bit 0 CNTPS (Secure physical,
   the GIC's PPI 29 on a GIC-400), 1 CNTP (EL1 physical, PPI 30), 2 CNTV (virtual, PPI 27),
   3 CNTHP (EL2 physical, PPI 26)"
  (declare (type a64 cpu))
  (let* ((n (a64-counter cpu))
         (v (wrap 64 (- n (sreg cntvoff-el2)))))
    (logior (timer-out (sreg cntps-ctl-el1) (sreg cntps-cval-el1) n 0)
            (timer-out (sreg cntp-ctl-el0) (sreg cntp-cval-el0) n 1)
            (timer-out (sreg cntv-ctl-el0) (sreg cntv-cval-el0) v 2)
            (timer-out (sreg cnthp-ctl-el2) (sreg cnthp-cval-el2) n 3))))

;;; ---- reset ---------------------------------------------------------------------------

(defun a64-reset (cpu)
  "the cold reset (AArch64.TakeReset): EL3, SP_EL3, D A I F set, the pc at RVBAR_EL3 (A64-RVBAR,
   set by the machine before), the system registers at their reset values, the TLB empty"
  (declare (type a64 cpu))
  (with-isa (a64)
    (dotimes (i +a57-nsr+) (setf (aref (a64-sr cpu) i) 0))
    (define-sr-resets)
    (setf (aref (a64-sr cpu) +sr-vpidr-el2+) (model-value :midr))
    (setf (aref (a64-sr cpu) +sr-vmpidr-el2+) (a64-mpidr cpu))
    (setf (a64-pstate cpu) #x3CD (a64-nzcv cpu) 0)
    (setf (a64-pc cpu) (a64-rvbar cpu) (a64-npc cpu) (a64-rvbar cpu))
    (setf (a64-exc cpu) 0 (a64-wait cpu) 0 (a64-event cpu) 0 (a64-excl-on cpu) 0 (a64-unpriv cpu) 0
          (a64-warm-req cpu) 0 (a64-refused cpu) 0 (a64-claim cpu) 0 (a64-pmcnten cpu) 0 (a64-pmovs cpu) 0 (a64-pmint cpu) 0
          (a64-pmccntr cpu) 0 (a64-pmccntr-div cpu) 0)
    (a64-tlb-flush cpu)
    nil))

(defun a64-warm-reset (cpu)
  "a warm reset ([SAILARM] reset.sail TakeReset with cold false): as the cold one, but OSLSR_EL1.OSLK and
   RMR_EL3.AA64 keep their values; RMR_EL3.AA64 0 asks for AArch32, refused"
  (declare (type a64 cpu))
  (with-isa (a64)
    (let ((oslk (logand (aref (a64-sr cpu) +sr-oslsr-el1+) 2)) (aa64 (aref (a64-sr cpu) +sr-rmr-el3+)))
      (a64-reset cpu)
      (setf (aref (a64-sr cpu) +sr-oslsr-el1+) (logior (logand (aref (a64-sr cpu) +sr-oslsr-el1+) (wrap 64 (lognot 2))) oslk)
            (aref (a64-sr cpu) +sr-rmr-el3+) aa64)
      (when (= aa64 0)
        (setf (a64-exc cpu) +exc-refused+ (a64-refused cpu) +refused-aarch32+))
      nil)))

) ; when-a64-has

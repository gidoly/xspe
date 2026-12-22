;;;; sys.lisp - A64 system instructions at EL0: MRS, MSR, DC ZVA and the cache maintenance EL0 may do, hints, barriers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The decode clauses (__DecodeA64_BranchExcSys) are [SCARLETNX]'s a64.sail;
;;;; ScarletNX's codegen keeps their execute functions apart from the Sail,
;;;; so the bodies follow the Arm ARM's register pages (DDI0487, D19 "AArch64
;;;; System Register Descriptions") for what EL0 reaches with SCTLR_EL1 as
;;;; Horizon sets it (UCT, DZE, UCI set: CTR_EL0, DC ZVA and the cache
;;;; maintenance by VA allowed at EL0), and the Cortex-A57's values (TRM
;;;; DDI0488H): ScarletNX's helpers/integer.c has the same.
;;;;
;;;; A system register is o0:op1:CRn:CRm:op2 (op0 is 2 + o0). Those EL0 reads
;;;; or writes:
;;;;
;;;;   NZCV        3 3 4 2 0    the flags, at bits 31-28
;;;;   FPCR        3 3 4 4 0    the A57's bits (AHP DN FZ RMode, FZ16 RES0)
;;;;   FPSR        3 3 4 4 1    N Z C V QC and the cumulative flags
;;;;   TPIDR_EL0   3 3 13 0 2   read and written
;;;;   TPIDRRO_EL0 3 3 13 0 3   read only at EL0 (a write is undefined)
;;;;   CTR_EL0     3 3 0 0 1    #x8444C004: 64-byte lines
;;;;   DCZID_EL0   3 3 0 0 7    4: DC ZVA zeroes 2^4 words, 64 bytes
;;;;   CNTFRQ_EL0  3 3 14 0 0   +A64-CNTFRQ+ (read only at EL0)
;;;;   CNTPCT_EL0, CNTVCT_EL0   3 3 14 0 1, 3 3 14 0 2: the counter
;;;;
;;;; Any other register is undefined at EL0 (:illegal): an EL1 register, or
;;;; one Horizon traps. ScarletNX reads 0 there instead.
;;;;
;;;; The counter is a host interface (HOST-A64-COUNTER), at +A64-CNTFRQ+,
;;;; which the build gives the host: a machine that runs on a virtual clock
;;;; (the deterministic scheduler) redefines A64-COUNTER, as the recompiler
;;;; redefines a step.

(in-package :isa.a64)

;; the system counter's frequency: the build model's :a64-cntfrq, which a
;; machine sets in its machine.cmake (XSPE_A64_CNTFRQ, cmake/switch.cmake),
;; else the Switch's 19.2 MHz (the Tegra X1's; Switchbrew's
;; svcGetSystemTick). The Switch 2's is 31.25 MHz (src/sys/ounce)
(defconstant +a64-cntfrq+ (build-value :a64-cntfrq 19200000))
(defconstant +a57-ctr+ #x8444C004)
(defconstant +a57-dczid+ 4)
(defconstant +a57-fpcr-mask+ #x07C00000)
(defconstant +fp16-fpcr-fz16+ #x00080000)
(defconstant +a57-fpsr-mask+ #xF800009F)

;; the counter: monotonic at HZ ticks a second, the build's +A64-CNTFRQ+.
;; The reference counts one per read, so tests give the same results
;; everywhere (as PPC's timebase)
(defvar *reference-a64-counter* 0)
(defhost host-a64-counter ((hz (unsigned-byte 32))) (unsigned-byte 64)
  (setq *reference-a64-counter* (wrap 64 (+ *reference-a64-counter* 1))))

(declaim (notinline a64-counter))
(defun a64-counter (cpu)
  "CNTPCT_EL0 for CPU: the host's counter. Declared notinline: a machine may redefine it (the
   a57 model's machine, at its system counter's rate; Horizon's kernel, on its virtual clock)"
  (declare (type a64 cpu) (ignore cpu))
  (host-a64-counter +a64-cntfrq+))

;; o0:op1:CRn:CRm:op2 as one number
(defmacro sysreg-key (o0 op1 crn crm op2)
  `(logior (ash ,o0 14) (ash ,op1 11) (ash ,crn 7) (ash ,crm 3) ,op2))
(defmacro sysreg (op1 crn crm op2) (logior (ash 1 14) (ash op1 11) (ash crn 7) (ash crm 3) op2))


;;; ---- the a57 model's system registers (sreg.lisp's table) ------------------------------------
;;; MRS and MSR at EL0-EL3, each register by its line of *A57-SYSREGS*: the
;;; access rule (sreg.lisp's header), then the value. A rule that fails is
;;; UNDEFINED (EC 0) or a trap (EC #x18, the ISS of AArch64.SystemAccessTrap:
;;; Op0 21-20, Op2 19-17, Op1 16-14, CRn 13-10, Rt 9-5, CRm 4-1, the
;;; direction 0, 1 a read) to the EL that controls it.

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; the value of a :const register, from the model (model/a57.lisp)
  (defun sr-const-value (name)
    (let* ((m (isa-model 'a64))
           (a32 '(id-pfr0-el1 id-pfr1-el1 id-dfr0-el1 id-afr0-el1 id-mmfr0-el1 id-mmfr1-el1 id-mmfr2-el1
                  id-mmfr3-el1 id-isar0-el1 id-isar1-el1 id-isar2-el1 id-isar3-el1 id-isar4-el1 id-isar5-el1
                  mvfr0-el1 mvfr1-el1 mvfr2-el1))
           (a64 '(id-aa64pfr0-el1 id-aa64pfr1-el1 id-aa64dfr0-el1 id-aa64dfr1-el1 id-aa64afr0-el1
                  id-aa64afr1-el1 id-aa64isar0-el1 id-aa64isar1-el1 id-aa64mmfr0-el1 id-aa64mmfr1-el1)))
      (cond ((member name a32) (nth (position name a32) (model-prop m :id-a32)))
            ((member name a64) (nth (position name a64) (model-prop m :id-aa64)))
            ((eq name 'revidr-el1) (model-prop m :revidr))
            ((eq name 'ctr-el0) (model-prop m :ctr))
            ((eq name 'clidr-el1) (model-prop m :clidr))
            ;; DBGAUTHSTATUS_EL1: Secure and Non-secure invasive and non-invasive debug
            ;; implemented and enabled *(unverified)*
            ((eq name 'dbgauthstatus-el1) #xFF)
            (t 0))))

  (defun sr-key-of (entry) (apply #'sr-key (second entry)))

  ;; EL1 virtual-memory control registers trapped by HCR_EL2.TVM (bit 26, writes)
  ;; and HCR_EL2.TRVM (bit 30, reads) per ARMv8-A DDI0487 D19.2.47.
  (defun sr-tvm-reg-p (name)
    (member name '(sctlr-el1 ttbr0-el1 ttbr1-el1 tcr-el1 esr-el1 far-el1
                   afsr0-el1 afsr1-el1 mair-el1 amair-el1 contextidr-el1)))

  ;; Debug registers trapped from Non-secure EL1/EL0 to EL2 by MDCR_EL2.TDA
  ;; (bit 9, #x200) with EC #x18 per ARMv8-A DDI0487 D19.2.69.
  (defun sr-tda-reg-p (name)
    (member name '(mdscr-el1
                   dbgbvr0-el1 dbgbcr0-el1 dbgbvr1-el1 dbgbcr1-el1
                   dbgbvr2-el1 dbgbcr2-el1 dbgbvr3-el1 dbgbcr3-el1
                   dbgbvr4-el1 dbgbcr4-el1 dbgbvr5-el1 dbgbcr5-el1
                   dbgwvr0-el1 dbgwcr0-el1 dbgwvr1-el1 dbgwcr1-el1
                   dbgwvr2-el1 dbgwcr2-el1 dbgwvr3-el1 dbgwcr3-el1)))

  ;; PMU registers trapped from Non-secure EL1/EL0 to EL2 by MDCR_EL2.TPM
  ;; (bit 6, #x40) with EC #x18 per ARMv8-A DDI0487 D19.2.69.
  (defun sr-tpm-reg-p (name)
    (member name '(pmcr-el0 pmcntenset-el0 pmcntenclr-el0 pmovsclr-el0
                   pmswinc-el0 pmselr-el0 pmceid0-el0 pmceid1-el0
                   pmccntr-el0 pmxevtyper-el0 pmxevcntr-el0
                   pmuserenr-el0 pmovsset-el0 pmccfiltr-el0
                   pmintenset-el1 pmintenclr-el1)))

  ;; ID registers trapped from Non-secure EL1 to EL2 by HCR_EL2.TID1
  ;; (bit 16, #x10000) with EC #x18 per ARMv8-A DDI0487 D19.2.47.
  (defun sr-tid1-reg-p (name)
    (member name '(aidr-el1 revidr-el1)))

  ;; Cache ID registers trapped from Non-secure EL1 (and EL0 for CTR_EL0)
  ;; to EL2 by HCR_EL2.TID2 (bit 17, #x20000) with EC #x18 per ARMv8-A DDI0487 D19.2.47.
  (defun sr-tid2-reg-p (name)
    (member name '(ctr-el0 ccsidr-el1 clidr-el1 csselr-el1)))

  ;; IMPLEMENTATION DEFINED registers (S3_x_C11/C15_*) trapped from Non-secure
  ;; EL1 to EL2 by HCR_EL2.TIDCP (bit 20, #x100000) with EC #x18 per ARMv8-A DDI0487 D19.2.47.
  (defun sr-tidcp-reg-p (entry)
    (destructuring-bind (o0 op1 crn crm op2) (second entry)
      (declare (ignore op1 crm op2))
      (and (= o0 3) (or (= crn 11) (= crn 15)))))

  ;; ID registers trapped from Non-secure EL1 to EL2 by HCR_EL2.TID3
  ;; (bit 18, #x40000) with EC #x18 per ARMv8-A DDI0487 D19.2.47.
  (defun sr-tid3-reg-p (name)
    (member name '(id-aa64pfr0-el1 id-aa64pfr1-el1
                   id-aa64dfr0-el1 id-aa64dfr1-el1
                   id-aa64afr0-el1 id-aa64afr1-el1
                   id-aa64isar0-el1 id-aa64isar1-el1
                   id-aa64mmfr0-el1 id-aa64mmfr1-el1
                   id-pfr0-el1 id-pfr1-el1 id-dfr0-el1 id-afr0-el1
                   id-mmfr0-el1 id-mmfr1-el1 id-mmfr2-el1 id-mmfr3-el1
                   id-isar0-el1 id-isar1-el1 id-isar2-el1 id-isar3-el1
                   id-isar4-el1 id-isar5-el1
                   mvfr0-el1 mvfr1-el1 mvfr2-el1)))

  ;; the ISS of a trapped MRS (READ t) or MSR, from the body's fields
  (defun sr-trap-iss (read)
    `(logior (ash (+ 2 o0) 20) (ash op2 17) (ash op1 14) (ash crn 10) (ash rt 5) (ash crm 1) ,(if read 1 0))))

;; in a57's MRS and MSR bodies: the trap of a register access to EL (0: to EL1 from EL0)
(defmacro sr-trap (el read) `(raise-sync +ec-sysreg+ ,(sr-trap-iss read) :el ,el))

;; the FP and Advanced SIMD enables at the current EL (CPACR_EL1.FPEN,
;; CPTR_EL2.TFP, CPTR_EL3.TFP: AArch64.CheckFPAdvSIMDEnabled): the EL an access
;; traps to (EC #x07), or 0
(when-a64-has (:el3)
(defun a64-fp-trap (cpu)
  (declare (type a64 cpu))
  (let ((el (a64-el cpu)) (fpen (bit-field (aref (a64-sr cpu) +sr-cpacr-el1+) 20 2)))
    (cond ((or (and (= el 0) (/= fpen 3)) (and (= el 1) (= (logand fpen 1) 0))) (a64-route-low cpu))
          ((and (< el 2) (= (a64-el2-enabled cpu) 1) (= (bit-at (aref (a64-sr cpu) +sr-cptr-el2+) 10) 1)) 2)
          ((and (< el 3) (= (bit-at (aref (a64-sr cpu) +sr-cptr-el3+) 10) 1)) 3)
          (t 0)))))

;; in a body that uses the FP or SIMD registers, first: in a57, the trap of
;; A64-FP-TRAP (EC #x07, ISS CV 1, COND 1110); nothing in el0
(defmacro fp-access-check ()
  (if (a64-has :el3)
      '(let ((tel (a64-fp-trap cpu))) (when (/= tel 0) (raise-sync +ec-fp+ #x1E00000 :el tel)))
      nil))

;; the access rule RULE of a register (sreg.lisp), for a read (READ t) or a write
(defmacro sr-check (rule read)
  (flet ((el0-ctl (reg bit) `(when (and (= el 0) (= (bit-at (sreg ,reg) ,bit) 0)) (sr-trap 0 ,read))))
    (case rule
      (:el0 nil)
      (:el1 '(when (< el 1) (raise :illegal)))
      (:el2 '(when (< el 2) (raise :illegal)))
      (:el3 '(when (< el 3) (raise :illegal)))
      (:el0-uct (el0-ctl 'sctlr-el1 15))
      (:el0-uma (el0-ctl 'sctlr-el1 9))
      (:el0-fp '(fp-access-check))
      (:el0-tpidrro (if read nil '(when (= el 0) (raise :illegal))))
      (:el0-cntfrq (if read
                       '(when (and (= el 0) (= (logand (sreg cntkctl-el1) 3) 0)) (sr-trap 0 t))
                       '(when (< el 3) (raise :illegal))))
      (:el0-cntpct `(progn ,(el0-ctl 'cntkctl-el1 0)
                           (when (and (< el 2) (= (scr-ns) 1) (= (bit-at (sreg cnthctl-el2) 0) 0)) (sr-trap 2 ,read))))
      (:el0-cntvct (el0-ctl 'cntkctl-el1 1))
      (:el0-cntp `(progn ,(el0-ctl 'cntkctl-el1 9)
                         (when (and (< el 2) (= (scr-ns) 1) (= (bit-at (sreg cnthctl-el2) 1) 0)) (sr-trap 2 ,read))))
      (:el0-cntv (el0-ctl 'cntkctl-el1 8))
      (:el0-pmu (el0-ctl 'pmuserenr-el0 0))
      (:el0-pmccntr (if read
                        '(when (and (= el 0) (= (logand (sreg pmuserenr-el0) 5) 0)) (sr-trap 0 t))
                        (el0-ctl 'pmuserenr-el0 0)))
      (:el0-pmuserenr (if read nil '(when (= el 0) (raise :illegal))))
      (:cntps `(cond ((or (= el 0) (= el 2) (and (= el 1) (= (scr-ns) 1))) (raise :illegal))
                     ((and (= el 1) (= (bit-at (sreg scr-el3) 11) 0)) (sr-trap 3 ,read))))
      (t
       ;; :actlrN: the A57's own, enabled by ACTLR_EL2 and ACTLR_EL3 bit N
       (let ((n (parse-integer (subseq (symbol-name rule) 5))))
         `(cond ((= el 0) (raise :illegal))
                ((and (= el 1) (= (scr-ns) 1) (= (bit-at (sreg actlr-el2) ,n) 0)) (sr-trap 2 ,read))
                ((and (< el 3) (= (bit-at (sreg actlr-el3) ,n) 0)) (sr-trap 3 ,read))))))))

;; a timer's count: the counter, less CNTVOFF_EL2 for the virtual one
(defmacro timer-count (virtual)
  (if virtual '(wrap 64 (- (a64-counter cpu) (sreg cntvoff-el2))) '(a64-counter cpu)))

;; the value MRS reads of the register ENTRY
(defun sr-read-form (entry)
  (let ((name (car entry)))
    (case (sr-kind entry)
      ((:store :rmr) `(sreg ,name))
      (:const (sr-const-value name))
      ;; NS EL1 with EL2 enabled reads VPIDR_EL2 and VMPIDR_EL2
      (:midr `(if (and (= el 1) (= (scr-ns) 1)) (sreg vpidr-el2) ,(model-prop (isa-model 'a64) :midr)))
      (:mpidr '(if (and (= el 1) (= (scr-ns) 1)) (sreg vmpidr-el2) (a64-mpidr cpu)))
      ;; DZP (bit 4): DC ZVA prohibited, at EL0 by SCTLR_EL1.DZE, at EL0 and EL1 by HCR_EL2.TDZ
      (:dczid `(logior ,(model-prop (isa-model 'a64) :dczid)
                       (if (or (and (= el 0) (= (bit-at (sreg sctlr-el1) 14) 0))
                               (and (< el 2) (= (hcr-bit 28) 1)))
                           16 0)))
      (:ccsidr (let ((c (model-prop (isa-model 'a64) :ccsidr)))
                 `(case (logand (sreg csselr-el1) 15) (0 ,(first c)) (1 ,(second c)) (2 ,(third c)) (t 0))))
      (:sp-el0 '(if (= (logand (a64-pstate cpu) 1) 0) (progn (raise :illegal) 0) (aref (a64-sp cpu) 0)))
      (:sp-el1 '(a64-sp-of cpu 1))
      (:sp-el2 '(a64-sp-of cpu 2))
      (:spsel '(logand (a64-pstate cpu) 1))
      (:currentel '(logand (a64-pstate cpu) 12))
      (:nzcv '(ash (reg nzcv) 28))
      (:daif '(logand (a64-pstate cpu) #x3C0))
      (:fpcr '(a64-fpcr cpu))
      (:fpsr '(a64-fpsr cpu))
      (:tpidr '(a64-tpidr cpu))
      (:tpidrro '(a64-tpidrro cpu))
      (:rvbar '(a64-rvbar cpu))
      ;; ISR_EL1: A I F pending, the virtual ones where HCR_EL2 routes them at EL0 and EL1
      (:isr '(let* ((v (a64-virtual-pending cpu)) (h (hcr-bit 4)) (f (hcr-bit 3)) (a (hcr-bit 5))
                    (lo (< el 2)))
              (logior (ash (if (and lo (= a 1)) (bit-at v 2) (a64-serror cpu)) 8)
                      (ash (if (and lo (= h 1)) (bit-at v 1) (a64-irq cpu)) 7)
                      (ash (if (and lo (= f 1)) (bit-at v 0) (a64-fiq cpu)) 6))))
      (:cntpct '(a64-counter cpu))
      (:cntvct '(timer-count t))
      (:tval-p '(wrap 32 (- (sreg cntp-cval-el0) (timer-count nil))))
      (:tval-v '(wrap 32 (- (sreg cntv-cval-el0) (timer-count t))))
      (:tval-hp '(wrap 32 (- (sreg cnthp-cval-el2) (timer-count nil))))
      (:tval-ps '(wrap 32 (- (sreg cntps-cval-el1) (timer-count nil))))
      (:ctl-p '(timer-ctl (sreg cntp-ctl-el0) (sreg cntp-cval-el0) (timer-count nil)))
      (:ctl-v '(timer-ctl (sreg cntv-ctl-el0) (sreg cntv-cval-el0) (timer-count t)))
      (:ctl-hp '(timer-ctl (sreg cnthp-ctl-el2) (sreg cnthp-cval-el2) (timer-count nil)))
      (:ctl-ps '(timer-ctl (sreg cntps-ctl-el1) (sreg cntps-cval-el1) (timer-count nil)))
      ((:claim-set :claim-clr) '(a64-claim cpu))
      ((:pmint-set :pmint-clr) '(a64-pmint cpu))
      ((:pmcnt-set :pmcnt-clr) '(a64-pmcnten cpu))
      ((:pmovs-set :pmovs-clr) '(a64-pmovs cpu))
      (:pmcr '(sreg pmcr-el0))
      (:pmccntr '(a64-pmccntr cpu))
      (t (error "sr-read-form: ~S" entry)))))

;; MSR's write of V to the register ENTRY
(defun sr-write-form (entry)
  (let ((name (car entry)))
    (case (sr-kind entry)
      (:store
       (case name
         ;; big-endian data is not described: refused at the write of EE or E0E
         ((sctlr-el1 sctlr-el2 sctlr-el3)
          `(if (/= (logand v ,(if (eq name 'sctlr-el1) #x3000000 #x2000000)) 0)
               (progn (a64-refuse cpu +refused-bigend+) (return-from a64-sem 0))
               (progn (setf (sreg ,name) v) (a64-tlb-flush cpu))))
         (t `(progn (setf (sreg ,name) v) ,@(when (sr-prop entry :flush) '((a64-tlb-flush cpu)))))))
      (:sp-el0 '(if (= (logand (a64-pstate cpu) 1) 0) (raise :illegal) (setf (aref (a64-sp cpu) 0) v)))
      (:sp-el1 '(a64-set-sp-of cpu 1 v))
      (:sp-el2 '(a64-set-sp-of cpu 2 v))
      (:spsel '(a64-set-pstate cpu (logior (logand (a64-pstate cpu) #xFFFFFFFE) (logand v 1))))
      (:nzcv '(set-reg nzcv (bit-field v 28 4)))
      (:daif '(setf (a64-pstate cpu) (logior (logand (a64-pstate cpu) (wrap 32 (lognot #x3C0))) (logand v #x3C0))))
      (:fpcr '(setf (a64-fpcr cpu) (logand (wrap 32 v) +a57-fpcr-mask+)))
      (:fpsr '(setf (a64-fpsr cpu) (logand (wrap 32 v) +a57-fpsr-mask+)))
      (:tpidr '(setf (a64-tpidr cpu) v))
      (:tpidrro '(setf (a64-tpidrro cpu) v))
      ;; TVAL: CVAL := the count + TVAL as a signed 32-bit value
      (:tval-p '(setf (sreg cntp-cval-el0) (wrap 64 (+ (timer-count nil) (sext 32 (wrap 32 v))))))
      (:tval-v '(setf (sreg cntv-cval-el0) (wrap 64 (+ (timer-count t) (sext 32 (wrap 32 v))))))
      (:tval-hp '(setf (sreg cnthp-cval-el2) (wrap 64 (+ (timer-count nil) (sext 32 (wrap 32 v))))))
      (:tval-ps '(setf (sreg cntps-cval-el1) (wrap 64 (+ (timer-count nil) (sext 32 (wrap 32 v))))))
      ;; CTL: ENABLE and IMASK kept, ISTATUS read only
      (:ctl-p '(setf (sreg cntp-ctl-el0) (logand v 3)))
      (:ctl-v '(setf (sreg cntv-ctl-el0) (logand v 3)))
      (:ctl-hp '(setf (sreg cnthp-ctl-el2) (logand v 3)))
      (:ctl-ps '(setf (sreg cntps-ctl-el1) (logand v 3)))
;; RMR_EL3: AA64 (0) kept; RR (1) requests a warm reset of the core, which the machine does
      ;; (A64-WARM-REQ, A64-WARM-RESET)
      (:rmr '(progn (setf (sreg rmr-el3) (logand v 1))
                    (when (= (bit-at v 1) 1) (setf (a64-warm-req cpu) 1))))
      ;; OSLAR_EL1.OSLK into OSLSR_EL1 bit 1
      (:oslar '(setf (sreg oslsr-el1) (logior (logand (sreg oslsr-el1) #xFFFFFFFFFFFFFFFD) (ash (logand v 1) 1))))
      (:claim-set '(setf (a64-claim cpu) (logior (a64-claim cpu) (logand v #xFF))))
      (:claim-clr '(setf (a64-claim cpu) (logand (a64-claim cpu) (logxor (logand v #xFF) #xFF))))
      (:pmint-set '(setf (a64-pmint cpu) (logior (a64-pmint cpu) (wrap 32 v))))
      (:pmint-clr '(setf (a64-pmint cpu) (logand (a64-pmint cpu) (wrap 32 (lognot v)))))
      (:pmcnt-set '(setf (a64-pmcnten cpu) (logior (a64-pmcnten cpu) (wrap 32 v))))
      (:pmcnt-clr '(setf (a64-pmcnten cpu) (logand (a64-pmcnten cpu) (wrap 32 (lognot v)))))
      (:pmovs-set '(setf (a64-pmovs cpu) (logior (a64-pmovs cpu) (wrap 32 v))))
      (:pmovs-clr '(setf (a64-pmovs cpu) (logand (a64-pmovs cpu) (wrap 32 (lognot v)))))
      ;; PMCR_EL0 (ARMv8.0-A / Cortex-A57): IMP/IDCODE/N (#x41013000) RO; P(1)/C(2) WO (RAZ);
      ;; E(0), D(3), X(4), DP(5), LC(6) (#x79) RW. Writing C=1 resets PMCCNTR_EL0. *(unverified)*
      (:pmcr '(progn (setf (sreg pmcr-el0) (logior #x41013000 (logand v #x79)))
                     (when (= (bit-at v 2) 1)
                       (setf (a64-pmccntr cpu) 0 (a64-pmccntr-div cpu) 0))))
      (:pmccntr '(setf (a64-pmccntr cpu) v))
      (:ignore nil)
      (t (error "sr-write-form: ~S" entry)))))

;; MRS in a57: the register's rule, HCR_EL2.TRVM / MDCR_EL2.TDA / TPM traps if applicable, then its value into Xt
(defmacro a57-mrs ()
  `(let ((el (a64-el cpu)))
     (case (sysreg-key o0 op1 crn crm op2)
       ,@(loop for e in *a57-sysregs*
               collect `(,(sr-key-of e)
                         (sr-check ,(sr-access e) t)
                         ,@(when (sr-tvm-reg-p (car e))
                             '((when (and (= el 1) (= (hcr-bit 30) 1)) (sr-trap 2 t))))
                         ,@(when (eq (car e) 'actlr-el1)
                             '((when (and (= el 1) (= (hcr-bit 21) 1)) (sr-trap 2 t))))
                         ,@(when (sr-tid1-reg-p (car e))
                             '((when (and (= el 1) (= (hcr-bit 16) 1)) (sr-trap 2 t))))
                         ,@(when (eq (car e) 'ctr-el0)
                             '((when (and (< el 2) (= (hcr-bit 17) 1)) (sr-trap 2 t))))
                         ,@(when (and (sr-tid2-reg-p (car e)) (not (eq (car e) 'ctr-el0)))
                             '((when (and (= el 1) (= (hcr-bit 17) 1)) (sr-trap 2 t))))
                         ,@(when (sr-tidcp-reg-p e)
                             '((when (and (= el 1) (= (hcr-bit 20) 1)) (sr-trap 2 t))))
                         ,@(when (sr-tid3-reg-p (car e))
                             '((when (and (= el 1) (= (hcr-bit 18) 1)) (sr-trap 2 t))))
                         ,@(when (sr-tda-reg-p (car e))
                             '((when (and (< el 2) (= (scr-ns) 1) (= (bit-at (sreg mdcr-el2) 9) 1))
                                 (sr-trap 2 t))))
                         ,@(when (sr-tpm-reg-p (car e))
                             '((when (and (< el 2) (= (scr-ns) 1) (= (bit-at (sreg mdcr-el2) 6) 1))
                                 (sr-trap 2 t))))
                         ,(if (sr-prop e :wo)
                              '(raise :illegal)
                              `(set-x rt 64 ,(sr-read-form e)))))
       ;; the ID space not allocated in ARMv8.0 reads as zero at EL1 and above
       (t (cond ((and (= el 1) (= (hcr-bit 20) 1) (= o0 1) (or (= crn 11) (= crn 15)))
                 (sr-trap 2 t))
                ((and (= o0 1) (= op1 0) (= crn 0) (>= crm 1) (>= el 1))
                 (set-x rt 64 0))
                (t (raise :illegal)))))))

;; MSR in a57: the register's rule, HCR_EL2.TVM / MDCR_EL2.TDA / TPM traps if applicable, then V (Xt) into it
(defmacro a57-msr ()
  `(let ((el (a64-el cpu)) (v (xreg rt 64)))
     (case (sysreg-key o0 op1 crn crm op2)
       ,@(loop for e in *a57-sysregs*
               collect `(,(sr-key-of e)
                         (sr-check ,(sr-access e) nil)
                         ,@(when (sr-tvm-reg-p (car e))
                             '((when (and (= el 1) (= (hcr-bit 26) 1)) (sr-trap 2 nil))))
                         ,@(when (eq (car e) 'actlr-el1)
                             '((when (and (= el 1) (= (hcr-bit 21) 1)) (sr-trap 2 nil))))
                         ,@(when (eq (car e) 'csselr-el1)
                             '((when (and (= el 1) (= (hcr-bit 17) 1)) (sr-trap 2 nil))))
                         ,@(when (sr-tidcp-reg-p e)
                             '((when (and (= el 1) (= (hcr-bit 20) 1)) (sr-trap 2 nil))))
                         ,@(when (sr-tda-reg-p (car e))
                             '((when (and (< el 2) (= (scr-ns) 1) (= (bit-at (sreg mdcr-el2) 9) 1))
                                 (sr-trap 2 nil))))
                         ,@(when (sr-tpm-reg-p (car e))
                             '((when (and (< el 2) (= (scr-ns) 1) (= (bit-at (sreg mdcr-el2) 6) 1))
                                 (sr-trap 2 nil))))
                         ,(if (sr-prop e :ro) '(raise :illegal) (sr-write-form e))))
       (t (if (and (= el 1) (= (hcr-bit 20) 1) (= o0 1) (or (= crn 11) (= crn 15)))
              (sr-trap 2 nil)
              (raise :illegal))))))

;;; ---- MRS, MSR (register) -------------------------------------------------------------
(defa64 mrs (:doc "mrs")
  (feature-case
    (:el3 (a57-mrs))
    (t
     (let ((key (sysreg-key o0 op1 crn crm op2)))
       (cond ((= key (sysreg 3 4 2 0)) (set-x rt 64 (ash (reg nzcv) 28)))
             ((= key (sysreg 3 4 4 0)) (set-x rt 64 (a64-fpcr cpu)))
             ((= key (sysreg 3 4 4 1)) (set-x rt 64 (a64-fpsr cpu)))
             ((= key (sysreg 3 13 0 2)) (set-x rt 64 (a64-tpidr cpu)))
             ((= key (sysreg 3 13 0 3)) (set-x rt 64 (a64-tpidrro cpu)))
             ((= key (sysreg 3 0 0 1)) (set-x rt 64 +a57-ctr+))
             ((= key (sysreg 3 0 0 7)) (set-x rt 64 +a57-dczid+))
             ((= key (sysreg 3 14 0 0)) (set-x rt 64 +a64-cntfrq+))
             ((or (= key (sysreg 3 14 0 1)) (= key (sysreg 3 14 0 2))) (set-x rt 64 (a64-counter cpu)))
             (t (raise :illegal)))))))

(defa64 msr-reg (:doc "msr")
  (feature-case
    (:el3 (a57-msr))
    (t
     (let ((key (sysreg-key o0 op1 crn crm op2)) (v (xreg rt 64)))
       (cond ((= key (sysreg 3 4 2 0)) (set-reg nzcv (bit-field v 28 4)))
             ((= key (sysreg 3 4 4 0))
              (setf (a64-fpcr cpu)
                    (logand (wrap 32 v)
                            (feature-case (:fp16 (logior +a57-fpcr-mask+ +fp16-fpcr-fz16+))
                                          (t +a57-fpcr-mask+)))))
             ((= key (sysreg 3 4 4 1)) (setf (a64-fpsr cpu) (logand (wrap 32 v) +a57-fpsr-mask+)))
             ((= key (sysreg 3 13 0 2)) (setf (a64-tpidr cpu) v))
             (t (raise :illegal)))))))

;;; ---- MSR (immediate): PSTATE's SPSel, DAIFSet, DAIFClr (a57) --------------------------
;; op1 0 op2 5 SPSel (UNDEFINED at EL0); op1 3 op2 6 DAIFSet, 7 DAIFClr (at EL0
;; with SCTLR_EL1.UMA, else trapped, EC #x18: the ISS of the MSR (register)
;; form with Op0 0, CRn 4 and Rt 31). ARMv8.0 has no other field (PAN, UAO:
;; ARMv8.1, 8.2): UNDEFINED
(when-a64-has (:el3)
(defa64 msr-imm (:doc "msr pstate field, #imm")
  (let ((el (a64-el cpu)))
    (cond ((and (= op1 0) (= op2 5))
           (if (= el 0)
               (raise :illegal)
               (a64-set-pstate cpu (logior (logand (a64-pstate cpu) #xFFFFFFFE) (logand crm 1)))))
          ((and (= op1 3) (or (= op2 6) (= op2 7)))
           (when (and (= el 0) (= (bit-at (sreg sctlr-el1) 9) 0))
             (raise-sync +ec-sysreg+ (logior (ash op2 17) (ash op1 14) (ash 4 10) (ash 31 5) (ash crm 1))))
           (setf (a64-pstate cpu)
                 (if (= op2 6)
                     (logior (a64-pstate cpu) (ash crm 6))
                     (logand (a64-pstate cpu) (wrap 32 (lognot (ash crm 6)))))))
          (t (raise :illegal))))))

;;; ---- SYS: DC ZVA, and the maintenance EL0 may do --------------------------------------
;; op1 3, CRn 7: DC ZVA (CRm 4 op2 1) zeroes the 64-byte block at Xt; DC CVAC
;; (10 1), CVAU (11 1), CVAP (12 1), CIVAC (14 1) and IC IVAU (5 1) clean or
;; invalidate a cache the description does not model: nothing. IC IVAU
;; tells a recompiler that code changed (to come, with the code cache's
;; invalidation). Any other SYS is undefined at EL0.
;;
;; In a57, the maintenance of every EL (sys-a57 below): IC IALLUIS, IALLU (EL1),
;; IC IVAU (EL0 with SCTLR_EL1.UCI), DC IVAC (EL1), DC ISW, CSW, CISW (EL1),
;; DC ZVA (EL0 with SCTLR_EL1.DZE; trapped to EL2 by HCR_EL2.TDZ), DC CVAC,
;; CVAU, CIVAC (EL0 with UCI): those by VA translate the address (a fault is a
;; Data Abort with CM 1) and do nothing else, there being no cache; AT
;; (mmu.lisp, A64-AT); TLBI, each of ARMv8.0's, empties the TLB. A disabled
;; EL0 access is trapped to EL1 (EC #x18, the ISS of SYS: Op0 1).
(when-a64-has (:el3)
(defmacro sys-trap (el)
  `(raise-sync +ec-sysreg+ (logior (ash 1 20) (ash op2 17) (ash op1 14) (ash crn 10) (ash rt 5) (ash crm 1)) :el ,el))
(defmacro sys-el (n) `(when (< (a64-el cpu) ,n) (raise :illegal)))

;; a cache maintenance by VA: translated as ACC at the current EL, a fault an abort
(defmacro sys-va (acc)
  `(progn (a64-pa-of cpu (xreg rt 64) (logior +acc-maint+ ,acc))
          (when (/= (a64-exc cpu) 0) (return-from a64-sem 0))))

(defmacro sys-a57 ()
  `(let ((el (a64-el cpu)) (k (logior (ash op1 11) (ash crn 7) (ash crm 3) op2)))
     (cond
       ;; TLBI (CRn 8): op1 0 at EL1, 4 at EL2, 6 at EL3
       ((and (= crn 8)
             (or (and (= op1 0) (or (= crm 3) (= crm 7)) (member-of op2 0 1 2 3 5 7))
                 (and (= op1 4) (or (= crm 0) (= crm 4)) (member-of op2 1 5))
                 (and (= op1 4) (or (= crm 3) (= crm 7)) (member-of op2 0 1 4 5 6))
                 (and (= op1 6) (or (= crm 3) (= crm 7)) (member-of op2 0 1 5))))
        (sys-el (case op1 (0 1) (4 2) (t 3)))
        ;; HCR_EL2.TTLB (bit 25): trap NS EL1 TLBI (op1=0) to EL2 with EC=#x18
        (when (and (= el 1) (= op1 0) (= (hcr-bit 25) 1)) (sys-trap 2))
        (a64-tlbi cpu op1 crm op2 (xreg rt 64)))
       ;; AT (CRn 7, CRm 8): op1 0 S1E1R/W, S1E0R/W; 4 S1E2R/W, S12E1R/W, S12E0R/W; 6 S1E3R/W
       ((and (= crn 7) (= crm 8) (or (and (= op1 0) (< op2 4)) (and (= op1 4) (/= op2 2) (/= op2 3))
                                    (and (= op1 6) (< op2 2))))
        (sys-el (case op1 (0 1) (4 2) (t 3)))
        (a64-at cpu (xreg rt 64)
                (case op1 (0 (if (< op2 2) 1 0)) (4 (case op2 ((0 1) 2) ((4 5) 1) (t 0))) (t 3))
                (logand op2 1))
        (when (/= (a64-exc cpu) 0) (return-from a64-sem 0)))
       ;; IC IALLUIS, IALLU: no instruction cache to invalidate
       ((or (= k ,(logior (ash 7 7) (ash 1 3))) (= k ,(logior (ash 7 7) (ash 5 3))))
        (sys-el 1)
        ;; HCR_EL2.TPU (bit 24): trap NS EL1 IC IALLUIS/IALLU to EL2 with EC=#x18
        (when (and (= el 1) (= (hcr-bit 24) 1)) (sys-trap 2)))
       ;; DC ISW, CSW, CISW: no cache
       ((member-of k ,(logior (ash 7 7) (ash 6 3) 2) ,(logior (ash 7 7) (ash 10 3) 2) ,(logior (ash 7 7) (ash 14 3) 2))
        (sys-el 1)
        ;; HCR_EL2.TSW (bit 22): trap NS EL1 DC ISW/CSW/CISW to EL2 with EC=#x18
        (when (and (= el 1) (= (hcr-bit 22) 1)) (sys-trap 2)))
       ;; DC IVAC: an invalidate needs write permission
       ((= k ,(logior (ash 7 7) (ash 6 3) 1))
        (sys-el 1)
        ;; HCR_EL2.TPC (bit 23): trap NS EL1 DC IVAC to EL2 with EC=#x18
        (when (and (= el 1) (= (hcr-bit 23) 1)) (sys-trap 2))
        (sys-va +acc-write+))
       ;; DC ZVA
       ((= k ,(logior (ash 3 11) (ash 7 7) (ash 4 3) 1))
        (when (and (= el 0) (= (bit-at (sreg sctlr-el1) 14) 0)) (sys-trap 0))
        (when (and (< el 2) (= (hcr-bit 28) 1)) (sys-trap 2))
        (a64-dc-zva cpu (xreg rt 64))
        (when (/= (a64-exc cpu) 0) (return-from a64-sem 0)))
       ;; DC CVAC, CVAU, CIVAC: at EL0 read permission is needed; above, none
       ((member-of k ,(logior (ash 3 11) (ash 7 7) (ash 10 3) 1) ,(logior (ash 3 11) (ash 7 7) (ash 11 3) 1)
                   ,(logior (ash 3 11) (ash 7 7) (ash 14 3) 1))
        (when (and (= el 0) (= (bit-at (sreg sctlr-el1) 26) 0)) (sys-trap 0))
        ;; HCR_EL2.TPU (bit 24) traps DC CVAU; HCR_EL2.TPC (bit 23) traps DC CVAC/CIVAC (EC=#x18)
        (when (and (< el 2)
                   (if (= k ,(logior (ash 3 11) (ash 7 7) (ash 11 3) 1))
                       (= (hcr-bit 24) 1)
                       (= (hcr-bit 23) 1)))
          (sys-trap 2))
        (if (= el 0) (sys-va 0) (sys-va +acc-noperm+)))
       ;; IC IVAU: no permission fault
       ((= k ,(logior (ash 3 11) (ash 7 7) (ash 5 3) 1))
        (when (and (= el 0) (= (bit-at (sreg sctlr-el1) 26) 0)) (sys-trap 0))
        ;; HCR_EL2.TPU (bit 24): trap NS EL1/EL0 IC IVAU to EL2 with EC=#x18
        (when (and (< el 2) (= (hcr-bit 24) 1)) (sys-trap 2))
        (sys-va +acc-noperm+))
       (t (raise :illegal)))))

(defmacro member-of (x &rest values) `(or ,@(mapcar (lambda (v) `(= ,x ,v)) values))))

(defa64 sys (:doc "sys")
  (feature-case
    (:el3 (sys-a57))
    (t
     (if (and (= op1 3) (= crn 7))
         (cond ((and (= crm 4) (= op2 1))
                (let ((base (logand (xreg rt 64) (wrap 64 (lognot 63)))))
                  (dotimes (i 8) (set-mem 64 (+ base (* 8 i)) 0))))
               ((and (= op2 1) (or (= crm 5) (= crm 10) (= crm 11) (= crm 12) (= crm 14))) nil)
               (t (raise :illegal)))
         (raise :illegal)))))

;; SYSL ([SAILARM] decode_sysl_aarch64_instrs_system_sysops): system instruction
;; with result; no EL0 or ARMv8.0-A SYSL operation is defined, so it raises :illegal.
(defa64 sysl (:doc "sysl") (raise :illegal))

;;; ---- hints and barriers ------------------------------------------------------------
;; HINT: NOP, YIELD, WFE, WFI, SEV, SEVL and the PAuth hints (PAC-HINT,
;; pauth.lisp), which do nothing with PAuth's keys disabled (nx.sail) and
;; sign or authenticate X17 or X30 under the keys an HLE system gives: a
;; machine gives YIELD and WFE a meaning at its scheduler. DMB, DSB, ISB: one guest thread runs at a time
;; on the interpreter, so a barrier orders nothing more.
;;
;; In a57 (el.lisp's header): WFE (CRm 0 op2 2), WFI (3) wait or trap, SEV (4)
;; and SEVL (5) set the event register (SEV: A64-SEND-EVENT too); every other
;; hint is a NOP in ARMv8.0.
(defa64 hint (:doc "hint")
  (feature-case
    (:el3
     (when (= crm 0)
       (case op2
         (2 (if (= (a64-event cpu) 1)
                (setf (a64-event cpu) 0)
                (let ((tel (a64-wfx-trap cpu 1)))
                  (if (/= tel 0)
                      (raise-sync +ec-wfx+ #x1E00001 :el tel)
                      (setf (a64-wait cpu) 2)))))
         (3 (when (= (a64-interrupt-pending cpu) 0)
              (let ((tel (a64-wfx-trap cpu 0)))
                (if (/= tel 0)
                    (raise-sync +ec-wfx+ #x1E00000 :el tel)
                    (setf (a64-wait cpu) 1)))))
         (4 (setf (a64-event cpu) 1) (a64-send-event cpu))
         (5 (setf (a64-event cpu) 1)))))
    (t (pac-hint crm op2))))
;; ESB (FEAT_RAS, model feature :ras, the a78c model's): HINT #16, which
;; ARMv8.0 leaves a NOP (the HINT body above, in el0 and a57). With RAS it
;; synchronizes the errors and takes an SError that is pending and not
;; masked ([a64.sail] execute_aarch64_instrs_system_hints, SystemHintOp_ESB);
;; at EL0 under an HLE system none is ever pending, so it does nothing.
;; The PAuth hints are HINT's too: with the keys disabled they leave every
;; register as it is (pauth.lisp), except XPACLRI, which strips X30; with a
;; key enabled PACIASP .. AUTIBSP sign or authenticate (PAC-HINT)
(defa64 esb (:doc "esb") (:feature :ras) nil)
;; Feature-gated system hints: when the model lacks the feature, HINT above
;; executes them as NOPs as required by ARMv8.0 hint-space compatibility.
(defa64 bti (:doc "bti") (:feature :bti) nil)
(defa64 chkfeat (:doc "chkfeat") (:feature :chk)
  (set-x 16 64 (logand (xreg 16 64) (lognot (if (a64-has :gcs) 1 0)))))
(defa64 clrbhb (:doc "clrbhb") (:feature :clrbhb) nil)
(defa64 csdb (:doc "csdb") (:feature :csdb) nil)
(defa64 dgh (:doc "dgh") (:feature :dgh) nil)
(defa64 gcsb (:doc "gcsb") (:feature :gcs) nil)
(defa64 dmb (:doc "dmb") nil)
(defa64 dsb (:doc "dsb") nil)
(defa64 isb (:doc "isb") nil)

;;; ---- ERET, HVC, SMC (a57) -------------------------------------------------------------
(when-a64-has (:el3)
;; ERET ([a64.sail] execute_aarch64_instrs_branch_unconditional_eret): UNDEFINED at EL0
(defa64 eret (:doc "eret")
  (if (= (a64-el cpu) 0)
      (raise :illegal)
      (let ((pc (a64-eret cpu)))
        (if (/= (a64-exc cpu) 0) (return-from a64-sem 0) (branch-to pc)))))

;; HVC: UNDEFINED at EL0, at EL1 with EL2 disabled (Secure), or with SCR_EL3.HCE 0;
;; else to EL2 (EL3 from EL3), returning past it
(defa64 hvc (:doc "hvc")
  (let ((el (a64-el cpu)))
    (if (or (= el 0) (and (= el 1) (= (scr-ns) 0)) (= (bit-at (sreg scr-el3) 8) 0))
        (raise :illegal)
        (raise-sync +ec-hvc+ imm16 :el (if (= el 3) 3 2) :next 1))))

;; SMC: UNDEFINED at EL0, and with SCR_EL3.SMD unless HCR_EL2.TSC traps it to EL2
;; from EL1 (returning to the SMC); else to EL3, returning past it
(defa64 smc (:doc "smc")
  (let ((el (a64-el cpu)))
    (cond ((= el 0) (raise :illegal))
          ((and (= el 1) (= (hcr-bit 19) 1)) (raise-sync +ec-smc+ imm16 :el 2))
          ((= (bit-at (sreg scr-el3) 7) 1) (raise :illegal))
          (t (raise-sync +ec-smc+ imm16 :el 3 :next 1))))))

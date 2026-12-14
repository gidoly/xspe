;;;; adsp.lisp - the APE's ADSP: a Cortex-A9 running audio's firmware from DRAM, its bus, its private timers, its interrupts.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The ADSP ([T210TRM] 23.1.1) is a single Cortex-A9 (src/isa/a32, the model a9sys: every mode, CP15's VMSA
;;;; registers, VFPv3-D32 and NEON), interpreted. It runs what the CCPLEX loads: audio maps its firmware for the
;;;; APE's SMMU client and writes the EVP (the AMC's 700h-73Fh) before it lets the ADSP out of reset; the ADSP
;;;; starts at its address 0, which the EVP answers ("LOVEC", 23.2.1.5), and jumps from there into DRAM.
;;;;
;;;; Its reset: CAR's RST_DEVICES_Y (2A4h) SWR_ADSP_RST (7) and CLK_OUT_ENB_Y (298h) CLK_ENB_ADSP (7)
;;;; ([T210TRM] 5.7): it runs while its clock is on and its reset off, and starts again from its reset whenever
;;;; it comes out of one. Its reset is held until software has asserted it once: CAR's registers here start
;;;; at 0 (the reset off), and the ADSP has nothing to run before audio loads its firmware.
;;;;
;;;; Its bus ([T210TRM] 2.2, Table 2, the APE's map as the ADSP sees it):
;;;;
;;;;   0000_0000h-0000_003Fh  the EVP: the AMC's 700h-73Fh (the vectors, then their addresses)
;;;;   0000_0040h-003F_FFFFh  AROM: reads 0 (nothing is said to be there), said once
;;;;   0040_0000h-00BF_FFFFh  ARAM, 64 KiB, repeated
;;;;   00C0_0000h-00C0_1FFFh  the A9's private region (PERIPHBASE): the SCU, its interrupt controller (CPU
;;;;                          interface 100h, distributor 1000h), the global timer (200h), the private timer
;;;;                          and watchdog (600h) ([A9MPTRM] 1.5, 4, 5)
;;;;   00C0_2000h-00C0_2FFFh  the PL310 (L2_REGFILEBASE): its maintenance done at once ([PL310TRM] 3.3)
;;;;   702C_0000h-702F_FFFFh  the APE's registers (sys/nx/soc/ape.lisp), the ADSP their master
;;;;   the rest               DRAM through the SMMU, the APE's client (MC_SMMU_APE_ASID, AB8h: [T210TRM] 18)
;;;;
;;;; The ADSP's own MMU is not described: an address is its physical one. Turning it on (SCTLR.M) is said once.
;;;; The timers count the ADSP's instructions (its PERIPHCLK here), divided by their prescalers: the global
;;;; timer is interrupt 27, the private timer 29, of the A9's controller; the AGIC's CPU interface 1 reaches
;;;; the A9 as its legacy nFIQ (28) and nIRQ (31), and straight to the core while the A9's CPU interface is
;;;; disabled (the bypass, [A9MPTRM] 3.3.8 *unverified: read from memory*).
;;;;
;;;; An exception the firmware raises is taken through its vectors, and said (the first 64): undefined
;;;; instructions, aborts. An UNPREDICTABLE one stops the ADSP, said with its registers. The firmware is run,
;;;; never read: nothing here looks into it.

(in-package :sys.nx.adsp)

(declaim (type arm *adsp*)
         (type u64 *adsp-insns*)
         (type u32 *adsp-run* *adsp-stop* *adsp-in* *adsp-said* *adsp-mmu-said* *adsp-rom-said* *adsp-ptmr-div*
               *adsp-gtmr-div* *adsp-wdog-div* *adsp-out* *adsp-armed*))
(defparameter *adsp* (make-arm))
(defparameter *adsp-insns* 0)
(defparameter *adsp-run* 0)        ; 1 out of reset with its clock on
(defparameter *adsp-stop* 0)       ; 1 stopped by an UNPREDICTABLE step
(defparameter *adsp-in* 0)         ; the AGIC's CPU interface 1's IRQ (1) and FIQ (2) as last told
(defparameter *adsp-out* 0)        ; the PPIs of the timers as last told: 27 (1), 29 (2), 30 (4)
(defparameter *adsp-said* 0)       ; the exceptions said
(defparameter *adsp-mmu-said* 0)
(defparameter *adsp-rom-said* 0)
(defparameter *adsp-ptmr-div* 0)   ; the instructions since the private timer's last tick
(defparameter *adsp-gtmr-div* 0)
(defparameter *adsp-wdog-div* 0)   ; the instructions since the private watchdog's last tick
(defparameter *adsp-armed* 0)      ; 1 once its reset has been seen asserted

(defun adsp-reset ()
  "the A9 at its reset: Supervisor mode, ARM state, the vectors low; SCTLR its reset value ([A9TRM] 4.3.9),
   MPIDR CPU 0 of a cluster, CBAR the private region's base (AMISC's PERIPHBASE)"
  (let ((c *adsp*))
    (dotimes (i 32) (setf (aref (arm-cp15 c) i) 0))
    (setf (aref (arm-cp15 c) +cp15-control+) #x00C50078
          (aref (arm-cp15 c) +cp15-mpidr+) #x80000000
          (aref (arm-cp15 c) 30) (dev-reg *amisc* #x08))
    (setf (arm-vbase c) 0 (arm-halted c) 0 (arm-irq-line c) 0 (arm-fiq-line c) 0)
    (arm-reset c)
    (setf (arm-pc c) 0 (arm-exc c) 0))
  (setq *adsp-stop* 0 *adsp-in* 0 *adsp-out* 0 *adsp-ptmr-div* 0 *adsp-gtmr-div* 0 *adsp-wdog-div* 0)
  (gic-reset *adsp-gic*)
  (dev-reset *adsp-scu*)
  (ape-adsp-wfi 0)
  nil)

(defun adsp-power-reset ()
  "cold reset of the ADSP and its CAR/log tracking (called on system/BPMP reset)"
  (setq *adsp-insns* 0 *adsp-run* 0 *adsp-armed* 0 *adsp-said* 0 *adsp-mmu-said* 0 *adsp-rom-said* 0)
  (adsp-reset))

;;; ---- the private region -------------------------------------------------------------------------

(defun adsp-down-tick (base div)
  "tick a Cortex-A9 down-counter timer/watchdog at BASE (LOAD, COUNTER, CONTROL, STATUS); return new DIV"
  (declare (type u32 base div))
  (let ((ctl (dev-reg *adsp-scu* (+ base 8))))
    (when (logbitp 0 ctl)
      (setq div (+ div 1))
      (when (> div (ldb (byte 8 8) ctl))
        (setq div 0)
        (let ((n (dev-reg *adsp-scu* (+ base 4))))
          (if (= n 0)
              (progn
                (setf (dev-reg *adsp-scu* (+ base 12)) 1)
                (if (logbitp 1 ctl)
                    (setf (dev-reg *adsp-scu* (+ base 4)) (dev-reg *adsp-scu* base))
                    (setf (dev-reg *adsp-scu* (+ base 8)) (logand ctl #xFFFFFFFE))))
              (setf (dev-reg *adsp-scu* (+ base 4)) (- n 1)))))))
  div)

(defun adsp-ptmr-tick ()
  "the private timer (600h-60Ch), watchdog (620h-62Ch) and global timer (200h-218h): one instruction of the ADSP's"
  (setq *adsp-ptmr-div* (adsp-down-tick #x600 *adsp-ptmr-div*)
        *adsp-wdog-div* (adsp-down-tick #x620 *adsp-wdog-div*))
  (let ((ctl (dev-reg *adsp-scu* #x208)))
    (when (logbitp 0 ctl)
      (setq *adsp-gtmr-div* (+ *adsp-gtmr-div* 1))
      (when (> *adsp-gtmr-div* (ldb (byte 8 8) ctl))
        (setq *adsp-gtmr-div* 0)
        (let* ((lo (wrap 32 (+ (dev-reg *adsp-scu* #x200) 1)))
               (hi (if (= lo 0) (wrap 32 (+ (dev-reg *adsp-scu* #x204) 1)) (dev-reg *adsp-scu* #x204))))
          (setf (dev-reg *adsp-scu* #x200) lo (dev-reg *adsp-scu* #x204) hi)
          ;; the comparator (210h, 214h) reached with it enabled (bit 1): the event flag; auto-increment (bit 3)
          (when (and (logbitp 1 ctl) (= lo (dev-reg *adsp-scu* #x210)) (= hi (dev-reg *adsp-scu* #x214)))
            (setf (dev-reg *adsp-scu* #x20C) 1)
            (when (logbitp 3 ctl)
              (let ((nlo (wrap 32 (+ lo (dev-reg *adsp-scu* #x218)))))
                (setf (dev-reg *adsp-scu* #x210) nlo)
                (when (< nlo lo) (setf (dev-reg *adsp-scu* #x214) (wrap 32 (+ hi 1))))))))))))

(defun adsp-periph-read (off)
  (declare (type u32 off))
  (cond ((and (>= off #x100) (< off #x200)) (gic-cpu-read *adsp-gic* 0 0 (- off #x100)))
        ((and (>= off #x1000) (< off #x2000)) (gic-dist-read *adsp-gic* 0 0 (- off #x1000)))
        ((= off #x04) 0)                                   ; SCU_CONFIG: one CPU, not in SMP mode
        (t (dev-reg *adsp-scu* off))))

(defun adsp-periph-write (off v mask)
  (declare (type u32 off v mask))
  (cond ((and (>= off #x100) (< off #x200)) (gic-cpu-write *adsp-gic* 0 0 (- off #x100) v mask))
        ((and (>= off #x1000) (< off #x2000)) (gic-dist-write *adsp-gic* 0 0 (- off #x1000) v mask))
        ((or (= off #x60C) (= off #x62C) (= off #x20C))    ; the timers' status: a 1 clears
         (dev-clear-bits *adsp-scu* off (logand v mask 1)))
        ((= off #x600)                                     ; the load writes the counter too
         (dev-store *adsp-scu* #x600 v mask) (dev-store *adsp-scu* #x604 v mask))
        ((= off #x620)
         (dev-store *adsp-scu* #x620 v mask) (dev-store *adsp-scu* #x624 v mask))
        (t (dev-store *adsp-scu* off v mask)))
  nil)

(defun pl310-read (off)
  (declare (type u32 off))
  ;; the maintenance by way and the sync complete at once: nothing pending
  (if (or (= off #x730) (= off #x77C) (= off #x7BC) (= off #x7FC) (= off #x7F0) (= off #x7B0) (= off #x770)) 0
      (dev-reg *pl310* off)))

;;; ---- the bus ----------------------------------------------------------------------------------------

(defun adsp-word-read (a)
  "the word at the ADSP's A (aligned) outside DRAM"
  (declare (type u32 a))
  (cond ((< a #x40) (ape-read32 (+ #x702EF700 a)))
        ((< a #x400000)
         (when (= *adsp-rom-said* 0)
           (setq *adsp-rom-said* 1)
           (say 1 "nx adsp: a read of AROM at " (hex a 8) " (reads 0; said once)"))
         0)
        ((< a #xC00000) (aram-read32 a))
        ((< a #xC02000) (adsp-periph-read (logand a #x1FFC)))
        ((< a #xC03000) (pl310-read (logand a #xFFC)))
        ((and (>= a #x702C0000) (< a #x70300000)) (ape-read32-lines a))
        (t 0)))

(defun adsp-word-write (a v mask)
  (declare (type u32 a v mask))
  (cond ((< a #x40) (ape-write32 (+ #x702EF700 a) v mask))
        ((< a #xC00000) (aram-write32 a v mask))
        ((< a #xC02000) (adsp-periph-write (logand a #x1FFC) v mask))
        ((< a #xC03000) (dev-store *pl310* (logand a #xFFC) v mask))
        ((and (>= a #x702C0000) (< a #x70300000)) (ape-write32 a v mask)))
  nil)

(defun adsp-direct-p (a)
  "is the ADSP's A outside DRAM (the EVP, AROM, ARAM, the private region, the PL310, the APE's registers)?"
  (declare (type u32 a))
  (or (< a #x01000000) (and (>= a #x702C0000) (< a #x70300000))))

(defun adsp-read (a size)
  "SIZE bytes (1, 2, 4) at the ADSP's address A (aligned to SIZE; ADSP-STEP has set *APE-MASTER*)"
  (declare (type u32 a size))
  (if (adsp-direct-p a)
      (dev-lane-value (adsp-word-read (logand a #xFFFFFFFC)) a size)
      (soc-read (tmc-translate *mc* #xAB8 a) size)))

(defun adsp-write (a size v)
  "SIZE bytes (1, 2, 4) of V to the ADSP's address A (aligned to SIZE)"
  (declare (type u32 a size v))
  (if (adsp-direct-p a)
      (adsp-word-write (logand a #xFFFFFFFC) (wrap 32 (ash v (dev-lane-shift a))) (dev-lane-mask a size))
      (soc-write (tmc-translate *mc* #xAB8 a) size v))
  nil)

(defun adsp-read-any (a size)
  "SIZE bytes at A, aligned or not (the A9 reads a word or a halfword that is not aligned: SCTLR.A 0), a byte
   at a time when not"
  (declare (type u32 a size))
  (if (= (logand a (- size 1)) 0)
      (adsp-read a size)
      (let ((v 0))
        (dotimes (k size) (setq v (logior v (ash (adsp-read (wrap 32 (+ a k)) 1) (* 8 k)))))
        v)))

(defun adsp-write-any (a size v)
  (declare (type u32 a size v))
  (if (= (logand a (- size 1)) 0)
      (adsp-write a size v)
      (dotimes (k size) (adsp-write (wrap 32 (+ a k)) 1 (ldb (byte 8 (* 8 k)) v))))
  nil)

;;; ---- CP15's hook -------------------------------------------------------------------------------------

(defun arm-cp15-written (cpu key value)
  "the ADSP's CP15 (the a9sys is the build's only model with CP15): its MMU turned on is said once"
  (declare (type arm cpu) (type (unsigned-byte 16) key) (type (unsigned-byte 32) value) (ignore cpu))
  (when (and (= key #x0100) (logbitp 0 value) (= *adsp-mmu-said* 0))
    (setq *adsp-mmu-said* 1)
    (say 1 "nx adsp: the firmware turns its MMU on (SCTLR " (hex value 8) ", TTBR0 "
         (hex (aref (arm-cp15 *adsp*) +cp15-ttbr0+) 8) "): not described, addresses stay physical (said once)"))
  nil)

;;; ---- the step ------------------------------------------------------------------------------------------

(defun adsp-say-regs ()
  (let ((c *adsp*))
    (host-write-string "nx adsp:")
    (dotimes (i 15) (host-write-string " r") (host-write-udec i) (host-write-string "=") (host-write-hex (aref (arm-r c) i) 8))
    (host-write-string " pc=") (host-write-hex (arm-pc c) 8)
    (host-write-string " cpsr=") (host-write-hex (arm-cpsr c) 8)
    (host-newline)))

(defun adsp-lines ()
  "the core's IRQ and FIQ: the A9's controller, its PPIs the AGIC's interface 1 and the timers"
  (let ((i (logior (gic-irq *agic* 1) (ash (gic-fiq *agic* 1) 1)))
        (o (logior (if (logbitp 2 (dev-reg *adsp-scu* #x208)) (dev-reg *adsp-scu* #x20C) 0)
                   (ash (if (logbitp 2 (dev-reg *adsp-scu* #x608)) (dev-reg *adsp-scu* #x60C) 0) 1)
                   (ash (if (logbitp 2 (dev-reg *adsp-scu* #x628)) (dev-reg *adsp-scu* #x62C) 0) 2))))
    (unless (= i *adsp-in*)
      (gic-ppi *adsp-gic* 0 31 (logand i 1))
      (gic-ppi *adsp-gic* 0 28 (ash i -1))
      (setq *adsp-in* i))
    (unless (= o *adsp-out*)
      (gic-ppi *adsp-gic* 0 27 (logand o 1))
      (gic-ppi *adsp-gic* 0 29 (ldb (byte 1 1) o))
      (gic-ppi *adsp-gic* 0 30 (ldb (byte 1 2) o))
      (setq *adsp-out* o))
    (let ((c *adsp*))
      (if (= (logand (gic-cpu-read *adsp-gic* 0 0 0) 3) 0)
          (setf (arm-irq-line c) (logand i 1) (arm-fiq-line c) (ash i -1))
          (setf (arm-irq-line c) (gic-irq *adsp-gic* 0) (arm-fiq-line c) (gic-fiq *adsp-gic* 0)))))
  nil)

(defun adsp-step ()
  "one step of the ADSP when it runs; its reset followed"
  (when (logbitp 7 (dev-reg *car* #x2A4)) (setq *adsp-armed* 1))
  (let ((run (if (and (= *adsp-armed* 1) (logbitp 7 (dev-reg *car* #x298)) (not (logbitp 7 (dev-reg *car* #x2A4))))
                 1 0)))
    (unless (= run *adsp-run*)
      (setq *adsp-run* run)
      (if (= run 1)
          (progn (adsp-reset)
                 (say 1 "nx adsp: out of reset, its reset vector " (hex (dev-reg *amc* #x720) 8)))
          (progn (ape-adsp-wfi 0)
                 (say 1 "nx adsp: held in reset after " (udec *adsp-insns*) " instructions"))))
    (when (and (= run 1) (= *adsp-stop* 0))
      (let ((c *adsp*))
        (adsp-lines)
        (setq *ape-master* 1)
        (arm-step c)
        (setq *ape-master* 0)
        (setq *adsp-insns* (+ *adsp-insns* 1))
        (adsp-ptmr-tick)
        (ape-adsp-wfi (arm-halted c))
        (unless (= (arm-exc c) 0)
          (let ((e (arm-exc c)) (pc (arm-pc c)))
            (when (< *adsp-said* 64)
              (setq *adsp-said* (+ *adsp-said* 1))
              (say 1 "nx adsp: exception " (udec e) " (1 undefined, 2 unpredictable, 3 svc, 4 bkpt, 5 alignment) at "
                   (hex pc 8) " after " (udec *adsp-insns*) " instructions")
              (adsp-say-regs))
            (when (= (arm-take-exception c) 0)
              (setq *adsp-stop* 1)
              (say 0 "nx adsp: stopped at " (hex pc 8) " (an UNPREDICTABLE step)")
              (adsp-say-regs)))))))
  nil)

(defun adsp-say-summary ()
  (when (> *adsp-insns* 0)
    (say 0 "nx adsp: instructions " (udec *adsp-insns*) ", pc " (hex (arm-pc *adsp*) 8) ", stopped "
         (udec *adsp-stop*) ", waiting for an interrupt " (udec (arm-halted *adsp*)))))

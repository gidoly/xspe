;;;; ccplex_gic_prio_bpr_eoimode.lisp - Slice 106 GICv2 (GIC-400) Priority
;;;; Preemption, Binary Point (GICC_BPR / ABPR), Running Priority (GICC_RPR),
;;;; Highest Priority Pending (GICC_HPPIR), Active-Set (GICD_ISACTIVER),
;;;; EOI Mode (EOImodeNS + GICC_DIR), and cross-core SGI nesting on dual
;;;; T210 CCPLEX Cortex-A57 cores:
;;;;   1. Core 0 & Core 1 boot Secure EL3 (TZRAM, HCR_EL2.RW=1, SCR_EL3.RW|NS,
;;;;      GICD_CTLR=3, GICD_IGROUPR0/1=0xFFFFFFFF, GICC_CTLR=3, GICC_PMR=0xF8)
;;;;      -> NS EL1h.
;;;;   2. Core 0 checks idle GICC_RPR (0xFF), default NS GICC_BPR (3), writes
;;;;      NS GICC_BPR=5 (ABPR=5, group priority mask 0xE0 in internal 8-bit
;;;;      priority), and enables EOImodeNS (GICC_CTLR = 0x201).
;;;;   3. Core 0 configures three SPIs targeting Core 0:
;;;;        - SPI 36: NS prio 0x80 (internal 0xC0, group 0xC0 -> NS RPR 0x80)
;;;;        - SPI 37: NS prio 0xA0 (internal 0xD0, group 0xC0 -> SAME group!)
;;;;        - SPI 38: NS prio 0x40 (internal 0xA0, group 0xA0 -> HIGHER group!)
;;;;   4. Core 0 pends SPI 36 with PSTATE.I=1, checks GICC_HPPIR==36, unmasks I
;;;;      and enters VBAR0+0x280:
;;;;        - Inside SPI 36: RPR==0x80, ISACTIVER1&0x70==0x10.
;;;;        - Pends SPI 37 (same group), checks HPPIR==37, unmasks I, executes
;;;;          NOPs -> SPI 37 does NOT preempt SPI 36 (entry count stays 1).
;;;;        - Pends SPI 38 (higher group) -> SPI 38 PREEMPTS SPI 36!
;;;;        - Inside SPI 38: RPR==0x40, ISACTIVER1&0x70==0x50; writes GICC_EOIR
;;;;          = 38 (drops RPR to 0x80, leaves SPI 38 active) and ERETs.
;;;;        - Back in SPI 36: RPR==0x80, ISACTIVER1&0x70==0x50; writes GICC_DIR
;;;;          = 38 -> ISACTIVER1&0x70==0x10; writes GICC_EOIR=36 -> RPR==0xFF
;;;;          while ISACTIVER1&0x70==0x10; writes GICC_DIR=36 -> 0x00.
;;;;        - Masks I before restoring ELR_EL1/SPSR_EL1, ERETs to main loop.
;;;;      SPI 37 immediately fires after SPI 36 deactivates:
;;;;        - Inside SPI 37: RPR==0x80, ISACTIVER1&0x70==0x20, EOIR+DIR.
;;;;      Total ack sequence packed as (36 << 16) | (38 << 8) | 37 = 0x242625.
;;;;   5. Core 0 sends SGI 3 (NS prio 0x80) to Core 1 via GICD_SGIR.
;;;;      Core 1 acknowledges SGI 3, verifies IAR==3 (source CPU 0), RPR==0x80,
;;;;      and ISACTIVER0 bit 3 set, writes GICC_EOIR, signals Core 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(defpackage :test-nx-ccplex-gic-prio-bpr-eoimode
  (:use :cl :core :lib :dev :dev.soc.tegra :sys.nx :sys.nx.soc :sys.nx.ccplex))
(in-package :test-nx-ccplex-gic-prio-bpr-eoimode)

(defconstant +all+ #xFFFFFFFF)

;; SoC MMIO physical bases
(defconstant +gicd+    #x50041000)
(defconstant +gicc+    #x50042000)
(defconstant +car+     #x60006000)
(defconstant +flow+    #x60007000)
(defconstant +sb+      #x6000C000)
(defconstant +pmc+     #x7000E400)
(defconstant +tzram+   #x7C010000)

;; DRAM layout (PA)
(defconstant +c0-el1+  #x80010000)
(defconstant +c1-el1+  #x80011000)
(defconstant +vbar0+   #x80012000)
(defconstant +vbar1+   #x80013000)
(defconstant +sp0+     #x80018000)
(defconstant +sp1+     #x80019000)
(defconstant +shared+  #x80020000)

;; Shared mailbox offsets from +shared+
(defconstant +mb-rpr-idle+       #x00)
(defconstant +mb-bpr-def+        #x04)
(defconstant +mb-bpr-set+        #x08)
(defconstant +mb-ctlr-ns+        #x0C)
(defconstant +mb-hppir-36+       #x10)
(defconstant +mb-rpr-36+         #x14)
(defconstant +mb-act-36-in+      #x18)
(defconstant +mb-hppir-37+       #x1C)
(defconstant +mb-cnt-after-37+   #x20)
(defconstant +mb-rpr-38+         #x24)
(defconstant +mb-act-38-in+      #x28)
(defconstant +mb-rpr-after-38+   #x2C)
(defconstant +mb-act-after-38e+  #x30)
(defconstant +mb-act-after-38d+  #x34)
(defconstant +mb-rpr-after-36e+  #x38)
(defconstant +mb-act-after-36e+  #x3C)
(defconstant +mb-act-after-36d+  #x40)
(defconstant +mb-rpr-37+         #x44)
(defconstant +mb-act-37-in+      #x48)
(defconstant +mb-irq-cnt+        #x4C)
(defconstant +mb-irq-seq+        #x50)
(defconstant +mb-c1-iar+         #x54)
(defconstant +mb-c1-rpr+         #x58)
(defconstant +mb-c1-act+         #x5C)
(defconstant +mb-c1-rdy+         #x60)
(defconstant +mb-c1-done+        #x64)
(defconstant +mb-done+           #x68)

(defconstant +done-sentinel+ #xC0106D0E)

;; --- Minimal AArch64 assembler helpers -------------------------------------
(defparameter *cursor* 0)
(defun emit (w) (dev-dma-write32 *cursor* (logand w #xFFFFFFFF)) (incf *cursor* 4))
(defun emit-at (addr w) (dev-dma-write32 addr (logand w #xFFFFFFFF)))
(defun w32-mmio (addr v) (soc-write addr 4 (logand v #xFFFFFFFF)))

(defun a64-nop ()               #xD503201F)
(defun a64-wfe ()               #xD503205F)
(defun a64-sev ()               #xD503209F)
(defun a64-dsb-sy ()            #xD5033F9F)
(defun a64-isb ()               #xD5033FDF)
(defun a64-eret ()              #xD69F03E0)
(defun a64-daifset (imm)        (logior #xD50340DF (ash (logand imm #xF) 8)))
(defun a64-daifclr (imm)        (logior #xD50340FF (ash (logand imm #xF) 8)))
(defun a64-b (off-words)        (logior #x14000000 (logand off-words #x3FFFFFF)))
(defun a64-cbz-w (rt off-words) (logior #x34000000 (ash (logand off-words #x7FFFF) 5) rt))
(defun a64-cbnz-w (rt off-words)(logior #x35000000 (ash (logand off-words #x7FFFF) 5) rt))
(defun a64-cmp-w-imm (rn imm)   (logior #x7100001F (ash (logand imm #xFFF) 10) (ash rn 5)))
(defun a64-b-eq (off-words)     (logior #x54000000 (ash (logand off-words #x7FFFF) 5)))
(defun a64-add-w-imm (rd rn imm)(logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-add-x-imm (rd rn imm)(logior #x91000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-sub-sp-imm (imm)     (logior #xD1000000 (ash (logand imm #xFFF) 10) (ash 31 5) 31))
(defun a64-add-sp-imm (imm)     (logior #x91000000 (ash (logand imm #xFFF) 10) (ash 31 5) 31))
(defun a64-and-w (rd rn rm)     (logior #x0A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-orr-w (rd rn rm)     (logior #x2A000000 (ash rm 16) (ash rn 5) rd))
(defun a64-lsl-w-imm (rd rn sh) (logior #x53000000 (ash (logand (- 32 sh) 31) 16) (ash (- 31 sh) 10) (ash rn 5) rd))
(defun a64-movz-x (rd imm hw)   (logior #xD2800000 (ash hw 21) (ash (logand imm #xFFFF) 5) rd))
(defun a64-movk-x (rd imm hw)   (logior #xF2800000 (ash hw 21) (ash (logand imm #xFFFF) 5) rd))
(defun a64-mov-w-imm (rd imm)   (logior #x52800000 (ash (logand imm #xFFFF) 5) rd))
(defun a64-ldr-w (rt rn imm)    (logior #xB9400000 (ash (floor imm 4) 10) (ash rn 5) rt))
(defun a64-str-w (rt rn imm)    (logior #xB9000000 (ash (floor imm 4) 10) (ash rn 5) rt))
(defun a64-ldr-x (rt rn imm)    (logior #xF9400000 (ash (floor imm 8) 10) (ash rn 5) rt))
(defun a64-str-x (rt rn imm)    (logior #xF9000000 (ash (floor imm 8) 10) (ash rn 5) rt))
(defun a64-sysreg-enc (op0 op1 crn crm op2)
  (logior (ash op0 19) (ash op1 16) (ash crn 12) (ash crm 8) (ash op2 5)))
(defun a64-msr (op0 op1 crn crm op2 rt)
  (logior #xD5000000 (a64-sysreg-enc op0 op1 crn crm op2) rt))
(defun a64-mrs (rt op0 op1 crn crm op2)
  (logior #xD5200000 (a64-sysreg-enc op0 op1 crn crm op2) rt))

(defun emit-mov64 (rd val)
  (emit (a64-movz-x rd (logand val #xFFFF) 0))
  (let ((h1 (logand (ash val -16) #xFFFF))
        (h2 (logand (ash val -32) #xFFFF))
        (h3 (logand (ash val -48) #xFFFF)))
    (when (/= h1 0) (emit (a64-movk-x rd h1 1)))
    (when (/= h2 0) (emit (a64-movk-x rd h2 2)))
    (when (/= h3 0) (emit (a64-movk-x rd h3 3)))))

(defun emit-mov32 (rd val)
  (emit (a64-movz-x rd (logand val #xFFFF) 0))
  (let ((h1 (logand (ash val -16) #xFFFF)))
    (when (/= h1 0) (emit (a64-movk-x rd h1 1)))))

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

;; --- EL3 -> NS EL1h trampoline (with GICv2 Secure initialization) ----------
(defun emit-el3-to-el1h (addr entry-pa sp-pa vbar-pa init-dist)
  (setq *cursor* addr)
  ;; VBAR_EL1
  (emit-mov64 0 vbar-pa)
  (emit (a64-msr 3 0 12 0 0 0))
  ;; HCR_EL2.RW = 1 (AArch64 NS EL1h)
  (emit-mov64 0 #x80000000)
  (emit (a64-msr 3 4 1 1 0 0))
  ;; SCR_EL3 = RW (bit 10) | NS (bit 0)
  (emit-mov64 0 #x401)
  (emit (a64-msr 3 6 1 1 0 0))
  ;; SP_EL1
  (emit-mov64 0 sp-pa)
  (emit (a64-msr 3 4 4 1 0 0))
  ;; GIC-400 Secure setup
  (emit-mov32 1 +gicd+)
  (emit-mov32 2 #xFFFFFFFF)
  (emit (a64-str-w 2 1 #x080))         ; GICD_IGROUPR0 = all Grp1 (banked per CPU!)
  (when init-dist
    (emit (a64-str-w 2 1 #x084))       ; GICD_IGROUPR1 = all Grp1 (SPI 32..63)
    (emit (a64-mov-w-imm 2 3))
    (emit (a64-str-w 2 1 #x000)))      ; GICD_CTLR = 3 (Grp0 | Grp1)
  (emit-mov32 1 +gicc+)
  (emit (a64-mov-w-imm 2 3))
  (emit (a64-str-w 2 1 #x000))         ; GICC_CTLR = 3 (Grp0 | Grp1)
  (emit (a64-mov-w-imm 2 #xF8))
  (emit (a64-str-w 2 1 #x004))         ; GICC_PMR = 0xF8
  (emit (a64-dsb-sy))
  ;; SPSR_EL3 = EL1h (0x3C5), ELR_EL3 = entry-pa
  (emit-mov64 0 #x3C5)
  (emit (a64-msr 3 6 4 0 0 0))
  (emit-mov64 0 entry-pa)
  (emit (a64-msr 3 6 4 0 1 0))
  (emit (a64-isb))
  (emit (a64-eret)))

;; --- Core 0 VBAR_EL1 + 0x280 (EL1h re-entrant IRQ handler) ----------------
;; Register conventions inside handler (saved on stack):
;;   x10 = +shared+, x11 = +gicd+, x12 = +gicc+, x19 = IAR/id, x20 = scratch
(defun build-vbar0 ()
  (dotimes (i #x180)
    (emit-at (+ +vbar0+ (* 4 i)) (a64-b 0)))
  (setq *cursor* (+ +vbar0+ #x280))
  ;; Save context frame (48 bytes = 16-byte aligned): x10,x11,x12,x19,x20,ELR_EL1,SPSR_EL1 -> 64 bytes
  (emit (a64-sub-sp-imm 64))
  (emit (a64-str-x 10 31 0))
  (emit (a64-str-x 11 31 8))
  (emit (a64-str-x 12 31 16))
  (emit (a64-str-x 19 31 24))
  (emit (a64-str-x 20 31 32))
  (emit (a64-mrs 20 3 0 4 0 1))        ; ELR_EL1
  (emit (a64-str-x 20 31 40))
  (emit (a64-mrs 20 3 0 4 0 0))        ; SPSR_EL1
  (emit (a64-str-x 20 31 48))

  ;; Load bases
  (emit-mov32 10 +shared+)
  (emit-mov32 11 +gicd+)
  (emit-mov32 12 +gicc+)

  ;; Acknowledge: x19 = GICC_IAR
  (emit (a64-ldr-w 19 12 #x00C))
  ;; Increment irq_cnt
  (emit (a64-ldr-w 20 10 +mb-irq-cnt+))
  (emit (a64-add-w-imm 20 20 1))
  (emit (a64-str-w 20 10 +mb-irq-cnt+))
  ;; Record ack order: seq = (seq << 8) | (iar & 0x3FF)
  (emit (a64-ldr-w 20 10 +mb-irq-seq+))
  (emit (a64-lsl-w-imm 20 20 8))
  (emit (a64-orr-w 20 20 19))
  (emit (a64-str-w 20 10 +mb-irq-seq+))

  ;; Dispatch id == 36, 37, or 38
  (emit (a64-cmp-w-imm 19 36))
  (let ((b-to-36 *cursor*)) (emit 0)
    (emit (a64-cmp-w-imm 19 38))
    (let ((b-to-38 *cursor*)) (emit 0)
      (emit (a64-cmp-w-imm 19 37))
      (let ((b-to-37 *cursor*)) (emit 0)
        (let ((b-to-exit *cursor*)) (emit 0)

          ;; --- Handler: SPI 36 (outer, NS prio 0x80) ---
          (let ((lbl-36 *cursor*))
            (emit-at b-to-36 (a64-b-eq (ash (- lbl-36 b-to-36) -2)))
            (emit (a64-ldr-w 20 12 #x014))            ; GICC_RPR (expect 0x80)
            (emit (a64-str-w 20 10 +mb-rpr-36+))
            (emit (a64-ldr-w 20 11 #x304))            ; GICD_ISACTIVER1
            (emit (a64-mov-w-imm 1 7))
            (emit (a64-lsl-w-imm 1 1 4))              ; 0x70
            (emit (a64-and-w 20 20 1))
            (emit (a64-str-w 20 10 +mb-act-36-in+))   ; expect 0x10

            ;; Sub-test A: pend SPI 37 (same group under BPR=5), unmask I -> must NOT preempt!
            (emit (a64-mov-w-imm 20 #x20))            ; bit 5 = SPI 37
            (emit (a64-str-w 20 11 #x204))            ; GICD_ISPENDR1
            (emit (a64-ldr-w 20 12 #x018))            ; GICC_HPPIR (expect 37)
            (emit (a64-str-w 20 10 +mb-hppir-37+))
            (emit (a64-daifclr 2))                    ; unmask IRQ
            (emit (a64-nop))
            (emit (a64-nop))
            (emit (a64-nop))
            (emit (a64-ldr-w 20 10 +mb-irq-cnt+))     ; expect still 1!
            (emit (a64-str-w 20 10 +mb-cnt-after-37+))

            ;; Sub-test B: pend SPI 38 (higher group under BPR=5) -> PREEMPTS immediately!
            (emit (a64-mov-w-imm 20 #x40))            ; bit 6 = SPI 38
            (emit (a64-str-w 20 11 #x204))            ; GICD_ISPENDR1
            (emit (a64-nop))
            (emit (a64-nop))

            ;; Back after SPI 38 EOIR'd (and still active because EOImodeNS=1)
            (emit (a64-ldr-w 20 12 #x014))            ; GICC_RPR (expect 0x80)
            (emit (a64-str-w 20 10 +mb-rpr-after-38+))
            (emit (a64-ldr-w 20 11 #x304))            ; GICD_ISACTIVER1
            (emit (a64-mov-w-imm 1 #x70))
            (emit (a64-and-w 20 20 1))
            (emit (a64-str-w 20 10 +mb-act-after-38e+)) ; expect 0x50 (36 | 38)

            ;; DIR SPI 38 -> deactivates bit 6
            (emit (a64-mov-w-imm 20 38))
            (emit (a64-str-w 20 12 #x1000))           ; GICC_DIR
            (emit (a64-ldr-w 20 11 #x304))
            (emit (a64-mov-w-imm 1 #x70))
            (emit (a64-and-w 20 20 1))
            (emit (a64-str-w 20 10 +mb-act-after-38d+)) ; expect 0x10 (36 only)

            ;; Mask I before EOIR SPI 36 so SPI 37 waits until after DIR + ERET!
            (emit (a64-daifset 2))
            ;; EOIR SPI 36 -> drops RPR to 0xFF, leaves bit 4 active!
            (emit (a64-mov-w-imm 20 36))
            (emit (a64-str-w 20 12 #x010))            ; GICC_EOIR
            (emit (a64-ldr-w 20 12 #x014))            ; GICC_RPR (expect 0xFF)
            (emit (a64-str-w 20 10 +mb-rpr-after-36e+))
            (emit (a64-ldr-w 20 11 #x304))
            (emit (a64-mov-w-imm 1 #x70))
            (emit (a64-and-w 20 20 1))
            (emit (a64-str-w 20 10 +mb-act-after-36e+)) ; expect 0x10

            ;; DIR SPI 36 -> deactivates bit 4
            (emit (a64-mov-w-imm 20 36))
            (emit (a64-str-w 20 12 #x1000))           ; GICC_DIR
            (emit (a64-ldr-w 20 11 #x304))
            (emit (a64-mov-w-imm 1 #x70))
            (emit (a64-and-w 20 20 1))
            (emit (a64-str-w 20 10 +mb-act-after-36d+)) ; expect 0x00

            (let ((b-36-done *cursor*)) (emit 0)

              ;; --- Handler: SPI 38 (nested, NS prio 0x40) ---
              (let ((lbl-38 *cursor*))
                (emit-at b-to-38 (a64-b-eq (ash (- lbl-38 b-to-38) -2)))
                (emit (a64-ldr-w 20 12 #x014))        ; GICC_RPR (expect 0x40)
                (emit (a64-str-w 20 10 +mb-rpr-38+))
                (emit (a64-ldr-w 20 11 #x304))        ; GICD_ISACTIVER1
                (emit (a64-mov-w-imm 1 #x70))
                (emit (a64-and-w 20 20 1))
                (emit (a64-str-w 20 10 +mb-act-38-in+)) ; expect 0x50 (36 | 38)
                ;; EOIR ONLY (defer DIR to SPI 36 to verify EOImodeNS!)
                (emit (a64-mov-w-imm 20 38))
                (emit (a64-str-w 20 12 #x010))        ; GICC_EOIR
                (let ((b-38-done *cursor*)) (emit 0)

                  ;; --- Handler: SPI 37 (deferred, NS prio 0xA0) ---
                  (let ((lbl-37 *cursor*))
                    (emit-at b-to-37 (a64-b-eq (ash (- lbl-37 b-to-37) -2)))
                    (emit (a64-ldr-w 20 12 #x014))    ; GICC_RPR (expect 0x80)
                    (emit (a64-str-w 20 10 +mb-rpr-37+))
                    (emit (a64-ldr-w 20 11 #x304))    ; GICD_ISACTIVER1
                    (emit (a64-mov-w-imm 1 #x70))
                    (emit (a64-and-w 20 20 1))
                    (emit (a64-str-w 20 10 +mb-act-37-in+)) ; expect 0x20
                    (emit (a64-mov-w-imm 20 37))
                    (emit (a64-str-w 20 12 #x010))    ; GICC_EOIR
                    (emit (a64-str-w 20 12 #x1000))   ; GICC_DIR

                    ;; --- Common exit ---
                    (let ((lbl-exit *cursor*))
                      (emit-at b-to-exit (a64-b (ash (- lbl-exit b-to-exit) -2)))
                      (emit-at b-36-done (a64-b (ash (- lbl-exit b-36-done) -2)))
                      (emit-at b-38-done (a64-b (ash (- lbl-exit b-38-done) -2)))
                      (emit (a64-ldr-x 20 31 48))
                      (emit (a64-msr 3 0 4 0 0 20))   ; SPSR_EL1
                      (emit (a64-ldr-x 20 31 40))
                      (emit (a64-msr 3 0 4 0 1 20))   ; ELR_EL1
                      (emit (a64-ldr-x 20 31 32))
                      (emit (a64-ldr-x 19 31 24))
                      (emit (a64-ldr-x 12 31 16))
                      (emit (a64-ldr-x 11 31 8))
                      (emit (a64-ldr-x 10 31 0))
                      (emit (a64-add-sp-imm 64))
                      (emit (a64-eret)))))))))))))

;; --- Core 1 VBAR_EL1 + 0x280 (SGI 3 receiver) ------------------------------
(defun build-vbar1 ()
  (dotimes (i #x180)
    (emit-at (+ +vbar1+ (* 4 i)) (a64-b 0)))
  (setq *cursor* (+ +vbar1+ #x280))
  (emit-mov32 10 +shared+)
  (emit-mov32 11 +gicd+)
  (emit-mov32 12 +gicc+)
  (emit (a64-ldr-w 19 12 #x00C))       ; GICC_IAR (expect 3, src CPU 0)
  (emit (a64-str-w 19 10 +mb-c1-iar+))
  (emit (a64-ldr-w 20 12 #x014))       ; GICC_RPR (expect 0x80)
  (emit (a64-str-w 20 10 +mb-c1-rpr+))
  (emit (a64-ldr-w 20 11 #x300))       ; GICD_ISACTIVER0 (expect bit 3 = 8)
  (emit (a64-mov-w-imm 1 8))
  (emit (a64-and-w 20 20 1))
  (emit (a64-str-w 20 10 +mb-c1-act+))
  (emit (a64-str-w 19 12 #x010))       ; GICC_EOIR
  (emit (a64-mov-w-imm 20 1))
  (emit (a64-str-w 20 10 +mb-c1-done+))
  (emit (a64-dsb-sy))
  (emit (a64-sev))
  (emit (a64-eret)))

;; --- Core 0 NS EL1h main ---------------------------------------------------
(defun build-core0-el1 ()
  (setq *cursor* +c0-el1+)
  (emit-mov32 10 +shared+)
  (emit-mov32 11 +gicd+)
  (emit-mov32 12 +gicc+)

  ;; 1. Idle RPR, default NS BPR, write BPR=5, enable EOImodeNS
  (emit (a64-ldr-w 0 12 #x014))
  (emit (a64-str-w 0 10 +mb-rpr-idle+))
  (emit (a64-ldr-w 0 12 #x008))
  (emit (a64-str-w 0 10 +mb-bpr-def+))
  (emit (a64-mov-w-imm 0 5))
  (emit (a64-str-w 0 12 #x008))        ; GICC_BPR (NS -> ABPR = 5)
  (emit (a64-ldr-w 0 12 #x008))
  (emit (a64-str-w 0 10 +mb-bpr-set+))
  (emit-mov32 0 #x201)                 ; EnableGrp1 | EOImodeNS
  (emit (a64-str-w 0 12 #x000))        ; GICC_CTLR
  (emit (a64-ldr-w 0 12 #x000))
  (emit (a64-str-w 0 10 +mb-ctlr-ns+))

  ;; 2. Configure SPI 36 (0x80), SPI 37 (0xA0), SPI 38 (0x40) -> Core 0
  (emit-mov32 0 #x00010101)
  (emit (a64-str-w 0 11 #x824))        ; GICD_ITARGETSR9
  (emit-mov32 0 #x0040A080)
  (emit (a64-str-w 0 11 #x424))        ; GICD_IPRIORITYR9
  (emit (a64-mov-w-imm 0 #x70))
  (emit (a64-str-w 0 11 #x104))        ; GICD_ISENABLER1 (SPI 36, 37, 38)

  ;; 3. Pend SPI 36 with I masked, check GICC_HPPIR, then unmask I
  (emit (a64-mov-w-imm 0 #x10))
  (emit (a64-str-w 0 11 #x204))        ; GICD_ISPENDR1
  (emit (a64-ldr-w 0 12 #x018))        ; GICC_HPPIR (expect 36)
  (emit (a64-str-w 0 10 +mb-hppir-36+))
  (emit (a64-daifclr 2))               ; unmask IRQ -> takes SPI 36 -> 38 -> 37!

  ;; Wait for all 3 SPIs to complete (check before WFE)
  (let ((loop-spi *cursor*))
    (emit (a64-ldr-w 0 10 +mb-irq-cnt+))
    (emit (a64-cmp-w-imm 0 3))
    (let ((b-ok *cursor*)) (emit 0)
      (emit (a64-nop))
      (emit (a64-b (ash (- loop-spi *cursor*) -2)))
      (emit-at b-ok (a64-b-eq (ash (- *cursor* b-ok) -2)))))

  ;; 4. Wait for Core 1 ready, then send SGI 3 to Core 1
  (let ((loop-rdy *cursor*))
    (emit (a64-ldr-w 0 10 +mb-c1-rdy+))
    (let ((b-rdy *cursor*)) (emit 0)
      (emit (a64-wfe))
      (emit (a64-b (ash (- loop-rdy *cursor*) -2)))
      (emit-at b-rdy (a64-cbnz-w 0 (ash (- *cursor* b-rdy) -2)))))

  (emit-mov32 0 (logior (ash 2 16) 3)) ; GICD_SGIR: target CPU1 (mask 2), SGI 3
  (emit (a64-str-w 0 11 #xF00))
  (emit (a64-dsb-sy))

  ;; Wait for Core 1 done (check before WFE)
  (let ((loop-c1 *cursor*))
    (emit (a64-ldr-w 0 10 +mb-c1-done+))
    (let ((b-done *cursor*)) (emit 0)
      (emit (a64-wfe))
      (emit (a64-b (ash (- loop-c1 *cursor*) -2)))
      (emit-at b-done (a64-cbnz-w 0 (ash (- *cursor* b-done) -2)))))

  ;; Write completion sentinel
  (emit-mov32 0 +done-sentinel+)
  (emit (a64-str-w 0 10 +mb-done+))
  (emit (a64-dsb-sy))
  (emit (a64-b 0)))

;; --- Core 1 NS EL1h main ---------------------------------------------------
(defun build-core1-el1 ()
  (setq *cursor* +c1-el1+)
  (emit-mov32 10 +shared+)
  (emit-mov32 11 +gicd+)
  ;; Enable SGI 3 with NS priority 0x80
  (emit-mov32 0 #x80000000)
  (emit (a64-str-w 0 11 #x400))        ; GICD_IPRIORITYR0 byte 3 = 0x80
  (emit (a64-mov-w-imm 0 8))           ; bit 3 = SGI 3
  (emit (a64-str-w 0 11 #x100))        ; GICD_ISENABLER0
  (emit (a64-daifclr 2))               ; unmask IRQ
  ;; Announce ready to Core 0
  (emit (a64-mov-w-imm 0 1))
  (emit (a64-str-w 0 10 +mb-c1-rdy+))
  (emit (a64-dsb-sy))
  (emit (a64-sev))
  ;; Wait for done (check before WFE)
  (let ((loop-w *cursor*))
    (emit (a64-ldr-w 0 10 +mb-c1-done+))
    (let ((b-ok *cursor*)) (emit 0)
      (emit (a64-wfe))
      (emit (a64-b (ash (- loop-w *cursor*) -2)))
      (emit-at b-ok (a64-cbnz-w 0 (ash (- *cursor* b-ok) -2)))))
  (emit (a64-b 0)))

;; --- Run test --------------------------------------------------------------
(defun run-test ()
  (soc-reset)
  (ccplex-reset)
  (dotimes (i 64)
    (dev-dma-write32 (+ +shared+ (* 4 i)) 0))

  (build-vbar0)
  (build-vbar1)
  (build-core0-el1)
  (build-core1-el1)
  (emit-el3-to-el1h +tzram+ +c0-el1+ +sp0+ +vbar0+ t)
  (emit-el3-to-el1h (+ +tzram+ #x100) +c1-el1+ +sp1+ +vbar1+ nil)

  ;; Power Core 0 (CRAIL=0, C0NC=15, CE0=14) and release at EL3
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)        ; FLOW_CTLR_RAM_REPAIR
  (w32-mmio (+ +sb+ #x230) +tzram+)    ; SB_AA64_RESET_LOW
  (w32-mmio (+ +sb+ #x234) 0)          ; SB_AA64_RESET_HIGH
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))
  (ccplex-step)

  ;; Power Core 1 (CE1=9) and release at TZRAM+0x100 (bit 17 = CLR_CXRESET1)
  (w32-mmio (+ +pmc+ #x30) (logior #x100 9))
  (w32-mmio (+ +sb+ #x230) (+ +tzram+ #x100))
  (w32-mmio (+ +car+ #x454) (logior 2 (ash 1 17) (ash 1 29)))

  (let ((steps 0))
    (loop while (and (< steps 4000)
                     (/= (dev-dma-read32 (+ +shared+ +mb-done+)) +done-sentinel+))
          do (ccplex-step)
             (incf steps)))

  (check "idle GICC_RPR is 0xFF and NS GICC_BPR switches 3 -> 5"
         (list (dev-dma-read32 (+ +shared+ +mb-rpr-idle+))
               (dev-dma-read32 (+ +shared+ +mb-bpr-def+))
               (dev-dma-read32 (+ +shared+ +mb-bpr-set+))
               (dev-dma-read32 (+ +shared+ +mb-ctlr-ns+)))
         (list #xFF 3 5 #x201))
  (check "GICC_HPPIR reports highest pending SPI before ack (36, then 37)"
         (list (dev-dma-read32 (+ +shared+ +mb-hppir-36+))
               (dev-dma-read32 (+ +shared+ +mb-hppir-37+)))
         (list 36 37))
  (check "same-group SPI 37 does not preempt SPI 36 under BPR=5"
         (list (dev-dma-read32 (+ +shared+ +mb-rpr-36+))
               (dev-dma-read32 (+ +shared+ +mb-act-36-in+))
               (dev-dma-read32 (+ +shared+ +mb-cnt-after-37+)))
         (list #x80 #x10 1))
  (check "higher-group SPI 38 preempts SPI 36 and restores RPR on EOIR"
         (list (dev-dma-read32 (+ +shared+ +mb-rpr-38+))
               (dev-dma-read32 (+ +shared+ +mb-act-38-in+))
               (dev-dma-read32 (+ +shared+ +mb-rpr-after-38+)))
         (list #x40 #x50 #x80))
  (check "EOImodeNS splits priority drop (EOIR) from deactivation (DIR)"
         (list (dev-dma-read32 (+ +shared+ +mb-act-after-38e+))
               (dev-dma-read32 (+ +shared+ +mb-act-after-38d+))
               (dev-dma-read32 (+ +shared+ +mb-rpr-after-36e+))
               (dev-dma-read32 (+ +shared+ +mb-act-after-36e+))
               (dev-dma-read32 (+ +shared+ +mb-act-after-36d+)))
         (list #x50 #x10 #xFF #x10 #x00))
  (check "deferred SPI 37 runs after SPI 36 DIR with ack order 36, 38, 37"
         (list (dev-dma-read32 (+ +shared+ +mb-rpr-37+))
               (dev-dma-read32 (+ +shared+ +mb-act-37-in+))
               (dev-dma-read32 (+ +shared+ +mb-irq-cnt+))
               (dev-dma-read32 (+ +shared+ +mb-irq-seq+)))
         (list #x80 #x20 3 #x00242625))
  (check "Core 1 receives SGI 3 from Core 0 with source=0, RPR=0x80, ISACTIVER0 bit 3"
         (list (dev-dma-read32 (+ +shared+ +mb-c1-iar+))
               (dev-dma-read32 (+ +shared+ +mb-c1-rpr+))
               (dev-dma-read32 (+ +shared+ +mb-c1-act+))
               (dev-dma-read32 (+ +shared+ +mb-done+)))
         (list 3 #x80 8 +done-sentinel+))
  (check "no unmapped SoC accesses" *soc-unmapped* 0)
  (format t "nx_ccplex_gic_prio_bpr_eoimode: all passed~%"))

(run-test)

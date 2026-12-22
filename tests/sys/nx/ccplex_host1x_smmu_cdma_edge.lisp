;;;; ccplex_host1x_smmu_cdma_edge.lisp - T210 CCPLEX Core 0 EL3 -> NS EL1h (DRAM)
;;;; verifying MC SMMU multi-ASID/permission faults and Host1x ch0 CDMA SMMU translation:
;;;;   1. MC SMMU multi-ASID isolation (ASID 1 vs ASID 2 via PTB_ASID/PTB_DATA),
;;;;      4 MiB section & 4 KiB page table walk, RO write fault (R=1,W=0,NS=1,write=1)
;;;;      and WO read fault (R=0,W=1,NS=1,write=0) latching MC_ERR_STATUS / MC_ERR_ADR.
;;;;   2. Host1x ch0 CDMA pushbuffer execution in SMMU bypass (MC_SMMU_HC_ASID=0) and
;;;;      through SMMU ASID 1 mapped 4 KiB page with DMAEND -> DMASTART ring wraparound.
;;;;   3. Live NS EL1h GIC-400 Group 1 delivery of Host1x syncpt threshold IRQ
;;;;      (SPI 65 = INTID 97) from SMMU-translated CDMA IMM INCR_SYNCPT, followed by
;;;;      Host1x CDMA unmapped IOVA fault raising MC IRQ (SPI 77 = INTID 109) without
;;;;      executing bogus pushbuffer words.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+       #xFFFFFFFF)
(defconstant +host1x+    #x50000000)
(defconstant +gicd+      #x50041000)
(defconstant +gicc+      #x50042000)
(defconstant +lic+       #x60004000)
(defconstant +car+       #x60006000)
(defconstant +flow+      #x60007000)
(defconstant +sb+        #x6000C000)
(defconstant +pmc+       #x7000E400)
(defconstant +mc+        #x70019000)
(defconstant +tzram+     #x7C010000)

;; Host1x ch0 CDMA and syncpt registers (UNVERIFIED live boot)
(defconstant +h1x-dmastart+  #x0014)
(defconstant +h1x-dmaput+    #x0018)
(defconstant +h1x-dmaget+    #x001C)
(defconstant +h1x-dmaend+    #x0020)
(defconstant +h1x-dmactrl+   #x0024)
(defconstant +h1x-cpu0-stat+ #x2F80)
(defconstant +h1x-int-en0+   #x3020)
(defconstant +h1x-syncpt0+   #x3080)
(defconstant +h1x-thresh0+   #x3380)

;; MC SMMU registers (UNVERIFIED live boot)
(defconstant +mc-intstatus+  #x000)
(defconstant +mc-intmask+    #x004)
(defconstant +mc-err-status+ #x008)
(defconstant +mc-err-adr+    #x00C)
(defconstant +mc-smmu-cfg+   #x010)
(defconstant +mc-ptb-asid+   #x01C)
(defconstant +mc-ptb-data+   #x020)
(defconstant +mc-dc-asid+    #x240)
(defconstant +mc-dcb-asid+   #x244)
(defconstant +mc-hc-asid+    #x250)

;; DRAM layout
(defconstant +el1-code+  #x80010000)
(defconstant +vbar-base+ #x80012000)
(defconstant +sp-base+   #x80018000)
(defconstant +shared+    #x80020000)
(defconstant +ptb1+      #x80100000)
(defconstant +pt1+       #x80104000)
(defconstant +ptb2+      #x80108000)
(defconstant +buf-rw+    #x80203000)
(defconstant +buf-byp+   #x80204000)

;; GIC-400 SPIs (UNVERIFIED live boot)
(defconstant +irq-host1x+ 97)  ; SPI 65, LIC bank 2 bit 1
(defconstant +irq-mc+     109) ; SPI 77, LIC bank 2 bit 13
(defconstant +done-mark+  #xBEEF0093)

(defun w32-mmio (pa v) (soc-write32 pa v +all+))
(defun r32-mmio (pa)   (soc-read32 pa))

;; Minimal AArch64 encoders
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-addw-imm (rd rn imm12)
  (logior #x11000000 (ash (logand imm12 #xFFF) 10) (ash rn 5) rd))
(defun a64-cmpw-imm (rn imm12)
  (logior #x7100001F (ash (logand imm12 #xFFF) 10) (ash rn 5)))
(defun a64-bne (imm19)
  (logior #x54000001 (ash (logand imm19 #x7FFFF) 5)))
(defun a64-lslw-2 (rd rn)
  (logior #x531E7400 (ash rn 5) rd))
(defun a64-addx-reg (rd rn rm)
  (logior #x8B000000 (ash rm 16) (ash rn 5) rd))
(defun a64-mov-sp (rn)       (logior #x91000000 (ash rn 5) 31))
(defun a64-msr-hcr-el2 (rt)  (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)  (logior #xD51E4020 rt))
(defun a64-msr-vbar-el1 (rt) (logior #xD518C000 rt))

(defconstant +insn-isb+     #xD5033FDF)
(defconstant +insn-nop+     #xD503201F)
(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-daifclr+ #xD50342FF)

(defvar *emit-pc* 0)
(defvar *emit-dram-p* nil)

(defun emit-at (addr dram-p)
  (setq *emit-pc* addr *emit-dram-p* dram-p))

(defun emit (insn)
  (if *emit-dram-p*
      (dev-dma-write32 *emit-pc* insn)
      (w32-mmio *emit-pc* insn))
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (let ((lo (logand val #xFFFF))
        (hi (logand (ash val -16) #xFFFF)))
    (emit (a64-movz rd lo 0))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-mmio-w32 (base off val)
  (emit-imm32 0 base)
  (emit-imm32 1 val)
  (emit (a64-strw 1 0 off)))

(defun emit-el3-stub ()
  (emit-at +tzram+ nil)
  ;; Configure GIC-400 Group 1 in Secure EL3 before dropping to NS EL1h:
  ;; INTID 97 (Host1x, SPI 65) = ISENABLER3 bit 1 (#x2),
  ;; INTID 109 (MC, SPI 77)    = ISENABLER3 bit 13 (#x2000).
  (emit-mmio-w32 +gicd+ #x000 #x00000003) ; CTLR: EnableGrp0 | EnableGrp1
  (emit-mmio-w32 +gicd+ #x08C #x00002002) ; IGROUPR3: INTID 97 & 109 -> Group 1
  (emit-mmio-w32 +gicd+ #x10C #x00002002) ; ISENABLER3: INTID 97 & 109
  (emit-mmio-w32 +gicd+ #x860 #x00000100) ; ITARGETSR24: INTID 97 -> CPU 0
  (emit-mmio-w32 +gicd+ #x86C #x00000100) ; ITARGETSR27: INTID 109 -> CPU 0
  (emit-mmio-w32 +gicc+ #x004 #x000000FF) ; PMR
  (emit-mmio-w32 +gicc+ #x000 #x00000003) ; CTLR: EnableGrp0 | EnableGrp1
  (emit-imm32 0 #x80000000)              ; HCR_EL2.RW = 1
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 #x00000501)              ; SCR_EL3: RW=1, HCE=1, NS=1
  (emit (a64-msr-scr-el3 0))
  (emit-imm32 0 #x000003C5)              ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-code+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun emit-vbar-irq-handler ()
  (emit-at (+ +vbar-base+ #x280) t)
  ;; Read GICC_IAR -> w10
  (emit-imm32 9 +gicc+)
  (emit (a64-ldrw 10 9 #x0C))
  ;; Log INTID into +shared+ + #x100, increment count at +shared+ + #xF0
  (emit-imm32 11 +shared+)
  (emit (a64-ldrw 12 11 #xF0))
  (emit (a64-lslw-2 13 12))
  (emit (a64-addx-reg 14 11 13))
  (emit (a64-strw 10 14 #x100))
  (emit (a64-addw-imm 12 12 1))
  (emit (a64-strw 12 11 #xF0))
  ;; If INTID == 97 (Host1x): ack syncpt 7 threshold status
  (emit (a64-cmpw-imm 10 +irq-host1x+))
  (emit (a64-bne 5))
  (emit-imm32 12 +host1x+)
  (emit (a64-movz 13 #x0080 0))
  (emit (a64-strw 13 12 +h1x-cpu0-stat+))
  ;; If INTID == 109 (MC): capture MC_ERR_STATUS/MC_ERR_ADR and W1C MC_INTSTATUS bit 10
  (emit (a64-cmpw-imm 10 +irq-mc+))
  (emit (a64-bne 8))
  (emit-imm32 12 +mc+)
  (emit (a64-ldrw 13 12 +mc-err-status+))
  (emit (a64-strw 13 11 #x20))
  (emit (a64-ldrw 13 12 +mc-err-adr+))
  (emit (a64-strw 13 11 #x24))
  (emit (a64-movz 13 #x0400 0))
  (emit (a64-strw 13 12 +mc-intstatus+))
  ;; GICC_EOIR <- w10
  (emit (a64-strw 10 9 #x10))
  (emit +insn-eret+))

(defun emit-el1-program ()
  (emit-at +el1-code+ t)
  (emit-imm32 0 +sp-base+)
  (emit (a64-mov-sp 0))
  (emit-imm32 0 +vbar-base+)
  (emit (a64-msr-vbar-el1 0))
  (emit +insn-isb+)
  ;; Unmask IRQ in NS EL1h
  (emit +insn-daifclr+)
  ;; 1. Trigger Host1x CDMA mapped pushbuffer (IOVA #x20002000 -> PA #x80203000) -> syncpt 7 -> INTID 97
  (emit-mmio-w32 +host1x+ +h1x-dmastart+ #x20002000)
  (emit-mmio-w32 +host1x+ +h1x-dmaend+   #x20002010)
  (emit-mmio-w32 +host1x+ +h1x-dmaget+   #x20002000)
  (emit-mmio-w32 +host1x+ +h1x-dmactrl+  0)
  (emit-mmio-w32 +host1x+ +h1x-dmaput+   #x20002004)
  ;; Wait until IRQ 1 (Host1x 97) has arrived
  (emit-imm32 3 +shared+)
  (emit (a64-ldrw 4 3 #xF0))
  (emit (a64-cmpw-imm 4 1))
  (emit (a64-bne -2))
  ;; 2. Trigger Host1x CDMA unmapped IOVA fetch (#x2000F000) -> MC SMMU fault -> INTID 109
  (emit-mmio-w32 +host1x+ +h1x-dmaget+   #x2000F000)
  (emit-mmio-w32 +host1x+ +h1x-dmaput+   #x2000F004)
  ;; Wait until IRQ 2 (MC 109) has arrived
  (emit-imm32 3 +shared+)
  (emit (a64-ldrw 4 3 #xF0))
  (emit (a64-cmpw-imm 4 2))
  (emit (a64-bne -2))
  ;; Write completion marker
  (emit-mmio-w32 +shared+ #x00 +done-mark+)
  (emit +insn-nop+))

(defun setup-smmu-tables ()
  ;; ASID 1 PD:
  ;;   IOVA #x10000000 (PDE #x40) -> 4 MiB section PA #x80200000 (R=1, W=1, NS=1)
  ;;   IOVA #x20000000 (PDE #x80) -> 4 KiB PT at +pt1+ (bit 28=1, R=1, W=1, NS=1)
  (dev-dma-write32 (+ +ptb1+ (* 4 #x40)) (logior #xE0000000 (ash #x80200000 -12)))
  (dev-dma-write32 (+ +ptb1+ (* 4 #x80)) (logior #xF0000000 (ash +pt1+ -12)))
  ;; +pt1+ entries: 0=RO (#x80201000), 1=WO (#x80202000), 2=RW (#x80203000)
  (dev-dma-write32 (+ +pt1+ 0) (logior #xA0000000 (ash #x80201000 -12)))
  (dev-dma-write32 (+ +pt1+ 4) (logior #x60000000 (ash #x80202000 -12)))
  (dev-dma-write32 (+ +pt1+ 8) (logior #xE0000000 (ash #x80203000 -12)))
  ;; ASID 2 PD:
  ;;   IOVA #x10000000 (PDE #x40) -> 4 MiB section PA #x80300000 (R=1, W=1, NS=1)
  (dev-dma-write32 (+ +ptb2+ (* 4 #x40)) (logior #xE0000000 (ash #x80300000 -12)))
  ;; Program MC SMMU PTB & client ASIDs
  (w32-mmio (+ +mc+ +mc-ptb-asid+) 1)
  (w32-mmio (+ +mc+ +mc-ptb-data+) (logior #xE0000000 (ash +ptb1+ -12)))
  (w32-mmio (+ +mc+ +mc-ptb-asid+) 2)
  (w32-mmio (+ +mc+ +mc-ptb-data+) (logior #xE0000000 (ash +ptb2+ -12)))
  (w32-mmio (+ +mc+ +mc-dc-asid+)  #x80000001)
  (w32-mmio (+ +mc+ +mc-dcb-asid+) #x80000002)
  (w32-mmio (+ +mc+ +mc-smmu-cfg+) 1)
  (w32-mmio (+ +mc+ +mc-intmask+)  #x00000400))

(defun run-smmu-asid-perm-checks ()
  (setup-smmu-tables)
  (let ((a1-sec (sys.nx.soc::tmc-translate-checked sys.nx.soc::*mc* +mc-dc-asid+ #x10000124 1))
        (a2-sec (sys.nx.soc::tmc-translate-checked sys.nx.soc::*mc* +mc-dcb-asid+ #x10000124 1))
        (a1-rw  (sys.nx.soc::tmc-translate-checked sys.nx.soc::*mc* +mc-dc-asid+ #x20002348 2))
        (ro-wr  (sys.nx.soc::tmc-translate-checked sys.nx.soc::*mc* +mc-dc-asid+ #x20000010 2))
        (ro-st  (r32-mmio (+ +mc+ +mc-err-status+)))
        (ro-adr (r32-mmio (+ +mc+ +mc-err-adr+)))
        (ro-irq (logbitp 10 (r32-mmio (+ +mc+ +mc-intstatus+)))))
    (w32-mmio (+ +mc+ +mc-intstatus+) #x400)
    (let ((wo-rd  (sys.nx.soc::tmc-translate-checked sys.nx.soc::*mc* +mc-dc-asid+ #x20001020 1))
          (wo-st  (r32-mmio (+ +mc+ +mc-err-status+)))
          (wo-adr (r32-mmio (+ +mc+ +mc-err-adr+)))
          (wo-irq (logbitp 10 (r32-mmio (+ +mc+ +mc-intstatus+)))))
      (w32-mmio (+ +mc+ +mc-intstatus+) #x400)
      (check "MC SMMU multi-ASID translation and RO/WO permission faults"
             (list a1-sec a2-sec a1-rw
                   (= ro-wr sys.nx.soc::+tmc-fault+) ro-st ro-adr ro-irq
                   (= wo-rd sys.nx.soc::+tmc-fault+) wo-st wo-adr wo-irq)
             '(#x80200124 #x80300124 #x80203348
               t #x6A010001 #x20000010 t
               t #x66000001 #x20001020 t)))))

(defun run-host1x-cdma-checks ()
  ;; 1. Bypass mode (MC_SMMU_HC_ASID = 0): IMM + INCR on syncpt 3
  (w32-mmio (+ +mc+ +mc-hc-asid+) 0)
  (dev-dma-write32 (+ +buf-byp+ 0) #x40000003) ; IMM INCR_SYNCPT 3
  (dev-dma-write32 (+ +buf-byp+ 4) #x10000001) ; INCR offset=0 count=1
  (dev-dma-write32 (+ +buf-byp+ 8) 3)          ; syncpt 3
  (w32-mmio (+ +host1x+ +h1x-dmactrl+)  1) ; pause CDMA while reprogramming ring
  (w32-mmio (+ +host1x+ +h1x-dmastart+) +buf-byp+)
  (w32-mmio (+ +host1x+ +h1x-dmaend+)   (+ +buf-byp+ #x10))
  (w32-mmio (+ +host1x+ +h1x-dmaget+)   +buf-byp+)
  (w32-mmio (+ +host1x+ +h1x-dmaput+)   (+ +buf-byp+ #x0C))
  (w32-mmio (+ +host1x+ +h1x-dmactrl+)  0)
  (let ((sp3 (r32-mmio (+ +host1x+ +h1x-syncpt0+ (* 4 3))))
        (get3 (r32-mmio (+ +host1x+ +h1x-dmaget+))))
    ;; 2. SMMU ASID 1 mapped pushbuffer at IOVA #x20002000 -> PA #x80203000 with wraparound
    (w32-mmio (+ +mc+ +mc-hc-asid+) #x80000001)
    (dev-dma-write32 (+ +buf-rw+ 0) #x40000005) ; IMM INCR_SYNCPT 5
    (dev-dma-write32 (+ +buf-rw+ 4) #x40000005)
    (dev-dma-write32 (+ +buf-rw+ 8) #x40000005)
    (w32-mmio (+ +host1x+ +h1x-dmastart+) #x20002000)
    (w32-mmio (+ +host1x+ +h1x-dmaend+)   #x2000200C)
    (w32-mmio (+ +host1x+ +h1x-dmaget+)   #x20002004)
    (w32-mmio (+ +host1x+ +h1x-dmaput+)   #x20002000)
    (let ((sp5 (r32-mmio (+ +host1x+ +h1x-syncpt0+ (* 4 5))))
          (get5 (r32-mmio (+ +host1x+ +h1x-dmaget+))))
      (check "Host1x CDMA bypass and SMMU ASID 1 ring wraparound"
             (list sp3 get3 sp5 get5)
             '(2 #x8020400C 2 #x20002000)))))

(defun power-on-core0 ()
  ;; Power on CCPLEX Core 0 via PMC, FLOW, SB, CAR
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29))))

(defun main ()
  (soc-reset)
  (ccplex-reset)
  (run-smmu-asid-perm-checks)
  (run-host1x-cdma-checks)
  ;; Prepare mapped pushbuffer for EL1 live Host1x IRQ test (syncpt 7)
  (dev-dma-write32 +buf-rw+ #x40000007) ; IMM INCR_SYNCPT 7
  (w32-mmio (+ +host1x+ +h1x-thresh0+ (* 4 7)) 1)
  (w32-mmio (+ +host1x+ +h1x-int-en0+) #x80)
  ;; Emit Secure EL3 stub + NS EL1h VBAR IRQ handler + NS EL1h program
  (emit-el3-stub)
  (emit-vbar-irq-handler)
  (emit-el1-program)
  (power-on-core0)
  ;; Step Core 0 until completion marker or timeout
  (let ((steps 0))
    (loop while (and (< steps 4000) (/= (dev-dma-read32 +shared+) +done-mark+)) do
      (ccplex-step)
      (setq steps (+ steps 1))))
  (check "completion marker" (dev-dma-read32 +shared+) +done-mark+)
  (check "GIC-400 Group 1 delivery of Host1x (97) and MC SMMU fault (109)"
         (list (dev-dma-read32 (+ +shared+ #xF0))
               (dev-dma-read32 (+ +shared+ #x100))
               (dev-dma-read32 (+ +shared+ #x104))
               (r32-mmio (+ +host1x+ +h1x-syncpt0+ (* 4 7)))
               (dev-dma-read32 (+ +shared+ #x20))
               (dev-dma-read32 (+ +shared+ #x24))
               (logbitp 1  (r32-mmio (+ +lic+ #x210)))
               (logbitp 13 (r32-mmio (+ +lic+ #x210))))
         '(2 97 109 1 #x60000050 #x2000F000 nil nil))
  (format t "nx_ccplex_host1x_smmu_cdma_edge: all passed~%"))

(main)

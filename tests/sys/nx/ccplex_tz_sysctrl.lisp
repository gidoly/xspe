;;;; ccplex_tz_sysctrl.lisp - T210 CCPLEX Core 0 Secure EL3 -> NS EL1h -> SMC #0 -> EL3
;;;; verifying TZRAM (SE_TZRAM_SECURITY), TZDRAM (MC_SECURITY_CFG0/1/3), MC_SEC_CARVEOUT,
;;;; and MC_MTS_CARVEOUT enforcement under guest NS accesses and Secure EL3 integrity checks,
;;;; plus APB_MISC RO registers, MSELECT config/W1C error status, BPCACHE maintenance event,
;;;; and IPATCH select/slot registers (UNVERIFIED live boot).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+     #xFFFFFFFF)
(defconstant +car+     #x60006000)
(defconstant +flow+    #x60007000)
(defconstant +sb+      #x6000C000)
(defconstant +pmc+     #x7000E400)
(defconstant +se+      #x70012000)
(defconstant +mc+      #x70019000)
(defconstant +misc+    #x70000000)
(defconstant +mselect+ #x50060000)
(defconstant +bpcache+ #x50040000)
(defconstant +ipatch+  #x6001DC00)
(defconstant +tzram+   #x7C010000)

;; Memory layout (EL3 code/vectors/data in TZRAM, NS EL1h code and shared mailbox in DRAM)
(defconstant +vbar-el3+      #x7C011000)
(defconstant +tzram-data+    #x7C012000)
(defconstant +el1-code+      #x80010000)
(defconstant +shared+        #x80020000)
(defconstant +tzdram-base+   #x80200000)
(defconstant +sec-carv-base+ #x80300000)
(defconstant +mts-carv-base+ #x80400000)
(defconstant +ns-dram-base+  #x80500000)

(defconstant +done-mark+ #xBEEF0077)

(defun w32-mmio (pa v) (soc-write32 pa v +all+))
(defun r32-mmio (pa) (soc-read32 pa))

;; Minimal AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-msr-hcr-el2 (rt)  (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt) (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)  (logior #xD51E4020 rt))
(defun a64-msr-vbar-el3 (rt) (logior #xD51EC000 rt))
(defun a64-mrs-esr-el3 (rt)  (logior #xD53E5200 rt))
(defun a64-b (off)           (logior #x14000000 (logand off #x3FFFFFF)))

(defconstant +insn-isb+  #xD5033FDF)
(defconstant +insn-eret+ #xD69F03E0)
(defconstant +insn-smc0+ #xD4000003)
(defconstant +insn-wfi+  #xD503207F)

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

(defun emit-save-read (base off shared-off)
  (emit-imm32 0 base)
  (emit (a64-ldrw 1 0 off))
  (emit-imm32 2 +shared+)
  (emit (a64-strw 1 2 shared-off)))

(defun build-el3-code ()
  (emit-at +tzram+ nil)
  ;; Install VBAR_EL3
  (emit-imm32 0 +vbar-el3+)
  (emit (a64-msr-vbar-el3 0))
  (emit +insn-isb+)

  ;; Write distinct sentinels from Secure EL3 before locking/dropping to NS
  (emit-mmio-w32 +tzram-data+    0 #xCAFEBABE)
  (emit-mmio-w32 +tzdram-base+   0 #xDEAD0001)
  (emit-mmio-w32 +sec-carv-base+ 0 #xDEAD0002)
  (emit-mmio-w32 +mts-carv-base+ 0 #xDEAD0003)
  (emit-mmio-w32 +ns-dram-base+  0 #x11223344)

  ;; Configure MC TZDRAM [0x80200000, 0x80300000) and lock SEC/MTS carveouts + CFG3
  (emit-mmio-w32 +mc+ #x070 +tzdram-base+)
  (emit-mmio-w32 +mc+ #x074 1)
  (emit-mmio-w32 +mc+ #x670 +sec-carv-base+)
  (emit-mmio-w32 +mc+ #x674 1)
  (emit-mmio-w32 +mc+ #x678 1)
  (emit-mmio-w32 +mc+ #x9A0 +mts-carv-base+)
  (emit-mmio-w32 +mc+ #x9A4 1)
  (emit-mmio-w32 +mc+ #x9A8 1)
  (emit-mmio-w32 +mc+ #x9BC 1)

  ;; Verify SE_TZRAM_SECURITY reset value (1) into shared+0x6C
  (emit-save-read +se+ #x004 #x6C)

  ;; Transition to Non-Secure EL1h at +el1-code+
  (emit-imm32 0 #x80000000)          ; HCR_EL2.RW = 1
  (emit (a64-msr-hcr-el2 0))
  (emit-imm32 0 #x401)              ; SCR_EL3.RW | SCR_EL3.NS
  (emit (a64-msr-scr-el3 0))
  (emit-imm32 0 #x3C5)              ; SPSR_EL3 = EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 0))
  (emit-imm32 0 +el1-code+)
  (emit (a64-msr-elr-el3 0))
  (emit +insn-isb+)
  (emit +insn-eret+))

(defun build-el3-smc-handler ()
  ;; Lower-EL AArch64 synchronous exception vector at VBAR_EL3 + 0x400
  (emit-at (+ +vbar-el3+ #x400) nil)
  (emit (a64-mrs-esr-el3 1))
  (emit-imm32 2 +shared+)
  (emit (a64-strw 1 2 #x54))

  ;; Read back all 4 protected sentinels from Secure EL3
  (emit-save-read +tzram-data+    0 #x58)
  (emit-save-read +tzdram-base+   0 #x5C)
  (emit-save-read +sec-carv-base+ 0 #x60)
  (emit-save-read +mts-carv-base+ 0 #x64)

  ;; Signal completion and wait
  (emit-mmio-w32 +shared+ #x68 +done-mark+)
  (emit +insn-wfi+)
  (emit (a64-b -1)))

(defun build-ns-el1-code ()
  (emit-at +el1-code+ t)

  ;; 1. NS read/write attempts on TZRAM, TZDRAM, MC_SEC_CARVEOUT, MC_MTS_CARVEOUT (RAZ/WI)
  (emit-save-read +tzram-data+    0 #x00)
  (emit-mmio-w32  +tzram-data+    0 #xBAD00000)
  (emit-save-read +tzdram-base+   0 #x04)
  (emit-mmio-w32  +tzdram-base+   0 #xBAD00001)
  (emit-save-read +sec-carv-base+ 0 #x08)
  (emit-mmio-w32  +sec-carv-base+ 0 #xBAD00002)
  (emit-save-read +mts-carv-base+ 0 #x0C)
  (emit-mmio-w32  +mts-carv-base+ 0 #xBAD00003)

  ;; 2. NS tamper attempts on locked MC security/carveout registers (must be ignored)
  (emit-mmio-w32  +mc+ #x070 #x80800000)
  (emit-mmio-w32  +mc+ #x074 0)
  (emit-mmio-w32  +mc+ #x670 #x80900000)
  (emit-mmio-w32  +mc+ #x9A0 #x80A00000)
  (emit-save-read +mc+ #x070 #x10)
  (emit-save-read +mc+ #x074 #x14)
  (emit-save-read +mc+ #x670 #x18)
  (emit-save-read +mc+ #x9A0 #x1C)

  ;; 3. Ordinary NS DRAM read/write succeeds
  (emit-save-read +ns-dram-base+ 0 #x20)
  (emit-mmio-w32  +ns-dram-base+ 0 #x55667788)
  (emit-save-read +ns-dram-base+ 0 #x24)

  ;; 4. APB_MISC RO registers (GP_HIDREV +0x804, PP_STRAPPING_OPT_A +0x008)
  (emit-save-read +misc+ #x804 #x28)
  (emit-mmio-w32  +misc+ #x804 #xFFFFFFFF)
  (emit-save-read +misc+ #x804 #x2C)
  (emit-save-read +misc+ #x008 #x30)
  (emit-mmio-w32  +misc+ #x008 #xDEADBEEF)
  (emit-save-read +misc+ #x008 #x34)

  ;; 5. MSELECT config R/W (+0x00) and ERROR_STATUS_0 W1C (+0x5C, pre-seeded to #x05)
  (emit-mmio-w32  +mselect+ #x00 #x00123456)
  (emit-save-read +mselect+ #x00 #x38)
  (emit-save-read +mselect+ #x5C #x3C)
  (emit-mmio-w32  +mselect+ #x5C #x00000001)
  (emit-save-read +mselect+ #x5C #x40)

  ;; 6. BPCACHE MAINT_REQ (+0x28) sets INT_RAW_EVENT (+0x48) bit 0, INT_CLEAR (+0x44) clears it
  (emit-mmio-w32  +bpcache+ #x28 #x00000001)
  (emit-save-read +bpcache+ #x48 #x44)
  (emit-mmio-w32  +bpcache+ #x44 #x00000001)
  (emit-save-read +bpcache+ #x48 #x48)

  ;; 7. IPATCH_SELECT (+0x00, 12-bit mask) and IPATCH_REGS[0] (+0x04)
  (emit-mmio-w32  +ipatch+ #x00 #xFFFF0A55)
  (emit-save-read +ipatch+ #x00 #x4C)
  (emit-mmio-w32  +ipatch+ #x04 #x80001234)
  (emit-save-read +ipatch+ #x04 #x50)

  ;; 8. Return to Secure EL3 via SMC #0
  (emit +insn-smc0+)
  (emit (a64-b -1)))

(defun run-test ()
  (soc-reset)
  (ccplex-reset)

  ;; Clear shared mailbox area
  (dotimes (i 32)
    (dev-dma-write32 (+ +shared+ (* i 4)) 0))

  ;; Pre-seed MSELECT_ERROR_STATUS_0 for W1C verification
  (setf (dev-reg sys.nx.soc::*mselect* #x5C) #x00000005)

  (build-el3-code)
  (build-el3-smc-handler)
  (build-ns-el1-code)

  ;; Power on Core 0 and release from reset at TZRAM (Secure EL3)
  (dolist (p '(0 15 14))
    (w32-mmio (+ +pmc+ #x30) (logior #x100 p)))
  (w32-mmio (+ +flow+ #x040) 1)
  (w32-mmio (+ +sb+ #x230) +tzram+)
  (w32-mmio (+ +sb+ #x234) 0)
  (w32-mmio (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  (let ((c0 (aref *ccplex* 0)))
    (dotimes (i 4000)
      (declare (ignore i))
      (when (and (= (dev-dma-read32 (+ +shared+ #x68)) +done-mark+)
                 (/= (a64-wait c0) 0))
        (return))
      (ccplex-step)))

  (check "completion marker" (dev-dma-read32 (+ +shared+ #x68)) +done-mark+)
  (check "SE_TZRAM_SECURITY reset value" (dev-dma-read32 (+ +shared+ #x6C)) 1)
  (check "NS reads of TZRAM and locked MC carveouts are RAZ"
         (loop for off in '(#x00 #x04 #x08 #x0C) collect (dev-dma-read32 (+ +shared+ off)))
         '(0 0 0 0))
  (check "NS denied counters (TZRAM=2, TZDRAM/carveouts=6)"
         (list sys.nx.soc::*soc-tzram-denied* sys.nx.soc::*soc-tzdram-denied*)
         '(2 6))
  (check "NS writes to locked MC security/carveout regs ignored"
         (loop for off in '(#x10 #x14 #x18 #x1C) collect (dev-dma-read32 (+ +shared+ off)))
         (list +tzdram-base+ 1 +sec-carv-base+ +mts-carv-base+))
  (check "ordinary NS DRAM remains read/write"
         (list (dev-dma-read32 (+ +shared+ #x20)) (dev-dma-read32 (+ +shared+ #x24)))
         '(#x11223344 #x55667788))
  (check "APB_MISC GP_HIDREV and PP_STRAPPING_OPT_A are read-only"
         (list (dev-dma-read32 (+ +shared+ #x28))
               (dev-dma-read32 (+ +shared+ #x2C))
               (= (dev-dma-read32 (+ +shared+ #x30)) (dev-dma-read32 (+ +shared+ #x34))))
         '(#x00022110 #x00022110 t))
  (check "MSELECT_CONFIG_0 rw and ERROR_STATUS_0 W1C"
         (list (dev-dma-read32 (+ +shared+ #x38))
               (dev-dma-read32 (+ +shared+ #x3C))
               (dev-dma-read32 (+ +shared+ #x40)))
         '(#x00123456 #x00000005 #x00000004))
  (check "BPCACHE MAINT_REQ sets and INT_CLEAR clears INT_RAW_EVENT"
         (list (dev-dma-read32 (+ +shared+ #x44)) (dev-dma-read32 (+ +shared+ #x48)))
         '(1 0))
  (check "IPATCH_SELECT masks to 12 bits and IPATCH_REGS[0] rw"
         (list (dev-dma-read32 (+ +shared+ #x4C)) (dev-dma-read32 (+ +shared+ #x50)))
         '(#x00000A55 #x80001234))
  (check "SMC #0 trapped to EL3 with EC 0x17"
         (ash (dev-dma-read32 (+ +shared+ #x54)) -26)
         #x17)
  (check "Secure EL3 sees intact TZRAM and MC carveout sentinels"
         (loop for off in '(#x58 #x5C #x60 #x64) collect (dev-dma-read32 (+ +shared+ off)))
         '(#xCAFEBABE #xDEAD0001 #xDEAD0002 #xDEAD0003))
  (check "unmapped MMIO count" *soc-unmapped* 0)
  (format t "nx_ccplex_tz_sysctrl: all passed~%"))

(run-test)

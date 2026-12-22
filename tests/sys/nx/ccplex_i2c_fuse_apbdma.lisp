;;;; ccplex_i2c_fuse_apbdma.lisp - Slice 126: CCPLEX Live Tegra X1 I2C5 PMIC
;;;;   MAX77620 + I2C1 Fuel Gauge MAX17050 + FUSE Read/Lock + APB-DMA Transfer:
;;;;   - Core 0 boots in Secure EL3 at TZRAM (+tzram+ = #x7C010000):
;;;;     1. Reads FUSE_FUSECTRL (#x000), FUSE_SKU_INFO (#x110), and
;;;;        FUSE_RESERVED_ODM4 (#x1D8).
;;;;     2. Sets sticky FUSE_PRIVATEKEYDISABLE (#x028 = 1) and
;;;;        FUSE_DISABLEREGPROGRAM (#x02C = 1).
;;;;     3. Sets HCR_EL2.RW=1 (#x80000000), SCR_EL3=#x501, and ERETs to NS EL1h.
;;;;   - In NS EL1h (+el1-code+ = #x80010000):
;;;;     1. Installs VBAR_EL1 (+vbar-el1+) and SP_EL1 (+sp-el1+).
;;;;     2. Confirms FUSE sticky locks from NS EL1h: SKU_INFO readable (#x83),
;;;;        PRIVATE_KEY0 masked (#xFFFFFFFF), WRITE_ACCESS_SW lock bit 16 set,
;;;;        and attempted clear/bypass write to RESERVED_ODM4 is rejected.
;;;;     3. Exercises I2C5 (#x7000D000) packet-mode TX/RX FIFO against MAX77620
;;;;        PMIC (#x3C): reads CID4 (#x5C -> #x35), writes & reads back SD0
;;;;        (#x16 -> #x24).
;;;;     4. Exercises I2C1 (#x7000C000) packet-mode TX/RX FIFO against MAX17050
;;;;        fuel gauge (#x36): reads 16-bit LE RepSOC (#x06 -> #x6400) and VCELL
;;;;        (#x09 -> #xD200).
;;;;     5. Exercises APB-DMA (#x60020000) channel 0 (non-flow-controlled ONCE
;;;;        mode, 64 bytes) against PMC_SCRATCH0 (#x7000E440): DIR=1 DRAM->APB
;;;;        and DIR=0 APB->DRAM (verifying all 16 words match #xA5B6C7D8) with
;;;;        ISE_EOC set and cleared by W1C.
;;;;     6. Writes completion marker (+done-mark+) and halts in WFI.
;;;;   - Zero unexpected EL1 faults and *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+          #xFFFFFFFF)
(defconstant +car+          #x60006000)
(defconstant +flow+         #x60007000)
(defconstant +sb+           #x6000C000)
(defconstant +apbdma+       #x60020000)
(defconstant +i2c1+         #x7000C000)
(defconstant +i2c5+         #x7000D000)
(defconstant +pmc+          #x7000E400)
(defconstant +pmc-scratch0+ #x7000E440)
(defconstant +fuse+         #x7000F800)
(defconstant +tzram+        #x7C010000)

;; DRAM layout
(defconstant +el1-code+     #x80010000)
(defconstant +vbar-el1+     #x80011000)
(defconstant +sp-el1+       #x80018000)
(defconstant +shared+       #x80020000)
(defconstant +dma-src+      #x80040000)
(defconstant +dma-dst+      #x80041000)

;; FUSE offsets
(defconstant +fuse-ctrl+    #x000)
(defconstant +fuse-bypass+  #x024)
(defconstant +fuse-pkdis+   #x028)
(defconstant +fuse-disreg+  #x02C)
(defconstant +fuse-wracc+   #x030)
(defconstant +fuse-sku+     #x110)
(defconstant +fuse-pkey0+   #x1A4)
(defconstant +fuse-odm4+    #x1D8)

;; Tegra I2C offsets
(defconstant +i2c-cnfg+     #x00)
(defconstant +i2c-txfifo+   #x50)
(defconstant +i2c-rxfifo+   #x54)
(defconstant +i2c-pkt-go+   #x00000C00) ; PACKET_MODE_GO (10) | NEW_MASTER_FSM (11)
(defconstant +i2c-hdr-rep+  #x00010000) ; REP_START (16)
(defconstant +i2c-hdr-read+ #x00080000) ; READ (19)

;; I2C slave addresses
(defconstant +max77620-addr+ #x3C)      ; I2C5 PMIC
(defconstant +max17050-addr+ #x36)      ; I2C1 fuel gauge

;; APB-DMA offsets
(defconstant +dma-cmd+       #x000)
(defconstant +dma-ch0-csr+   #x1000)
(defconstant +dma-ch0-sta+   #x1004)
(defconstant +dma-ch0-bytes+ #x1008)
(defconstant +dma-ch0-ahb+   #x1010)
(defconstant +dma-ch0-apb+   #x1018)
(defconstant +dma-ch0-wcnt+  #x1020)

(defconstant +dma-rx-pat+    #xA5B6C7D8)
(defconstant +done-mark+     #xCAFE1260)

(defun w32 (pa v)
  (declare (type u64 pa) (type u32 v))
  (soc-write32 pa v +all+))

(defun r32 (pa)
  (declare (type u64 pa))
  (soc-read32 pa))

;; Minimal AArch64 instruction encoders
(defun a64-movz (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xD2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-movk (rd imm16 hw)
  (declare (type u32 rd imm16 hw))
  (logior #xF2800000 (ash hw 21) (ash (logand imm16 #xFFFF) 5) rd))
(defun a64-strw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9000000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-ldrw (rt rn off)
  (declare (type u32 rt rn off))
  (logior #xB9400000 (ash (ash off -2) 10) (ash rn 5) rt))
(defun a64-addw-imm (rd rn imm)
  (declare (type u32 rd rn imm))
  (logior #x11000000 (ash (logand imm #xFFF) 10) (ash rn 5) rd))
(defun a64-msr-vbar-el1 (rt)
  (declare (type u32 rt))
  (logior #xD518C000 rt))
(defun a64-msr-hcr-el2 (rt)
  (declare (type u32 rt))
  (logior #xD51C1100 rt))
(defun a64-msr-scr-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51E1100 rt))
(defun a64-msr-spsr-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51E4000 rt))
(defun a64-msr-elr-el3 (rt)
  (declare (type u32 rt))
  (logior #xD51E4020 rt))
(defun a64-mov-sp (rt)
  (declare (type u32 rt))
  (logior #x9100001F (ash rt 5)))

(defconstant +insn-eret+ #xD69F03E0)
(defconstant +insn-wfi+  #xD503207F)

(defparameter *emit-pc* 0)

(defun emit-at (addr)
  (declare (type u64 addr))
  (setq *emit-pc* addr))

(defun emit (insn)
  (declare (type u32 insn))
  (w32 *emit-pc* insn)
  (setq *emit-pc* (+ *emit-pc* 4)))

(defun emit-imm32 (rd val)
  (declare (type u32 rd val))
  (emit (a64-movz rd (logand val #xFFFF) 0))
  (let ((hi (logand (ash val -16) #xFFFF)))
    (declare (type u32 hi))
    (when (/= hi 0)
      (emit (a64-movk rd hi 1)))))

(defun emit-mmio-w32 (base-reg off val)
  (declare (type u32 base-reg off val))
  (emit-imm32 1 val)
  (emit (a64-strw 1 base-reg off)))

(defun emit-i2c-read-reg (base-reg addr reg nbytes dst-off)
  ;; Tegra I2C packet-mode write(reg, REP_START) then read(nbytes) into [x20+dst-off]
  (declare (type u32 base-reg addr reg nbytes dst-off))
  (emit-mmio-w32 base-reg +i2c-cnfg+ +i2c-pkt-go+)
  ;; Write packet: 1-byte register index with REP_START
  (emit-mmio-w32 base-reg +i2c-txfifo+ 4)
  (emit-mmio-w32 base-reg +i2c-txfifo+ 0)
  (emit-mmio-w32 base-reg +i2c-txfifo+ (logior (ash addr 1) +i2c-hdr-rep+))
  (emit-mmio-w32 base-reg +i2c-txfifo+ reg)
  ;; Read packet: nbytes from slave into RX_FIFO
  (emit-mmio-w32 base-reg +i2c-txfifo+ 4)
  (emit-mmio-w32 base-reg +i2c-txfifo+ (- nbytes 1))
  (emit-mmio-w32 base-reg +i2c-txfifo+ (logior (ash addr 1) +i2c-hdr-read+))
  (emit (a64-ldrw 2 base-reg +i2c-rxfifo+))
  (emit (a64-strw 2 20 dst-off)))

(defun emit-i2c-write-reg8 (base-reg addr reg val)
  ;; Tegra I2C packet-mode 2-byte write: [reg, val] with STOP
  (declare (type u32 base-reg addr reg val))
  (emit-mmio-w32 base-reg +i2c-cnfg+ +i2c-pkt-go+)
  (emit-mmio-w32 base-reg +i2c-txfifo+ 4)
  (emit-mmio-w32 base-reg +i2c-txfifo+ 1)
  (emit-mmio-w32 base-reg +i2c-txfifo+ (ash addr 1))
  (emit-mmio-w32 base-reg +i2c-txfifo+ (logior reg (ash val 8))))

(defun emit-el1-vectors ()
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< i 16) do
      (let ((slot (+ +vbar-el1+ (* i #x80))))
        (declare (type u64 slot))
        (emit-at slot)
        ;; Unexpected fault/interrupt vector: increment [shared+04] and halt
        (emit-imm32 28 +shared+)
        (emit (a64-ldrw 29 28 #x04))
        (emit (a64-addw-imm 29 29 1))
        (emit (a64-strw 29 28 #x04))
        (emit +insn-wfi+))
      (setq i (+ i 1)))))

(defun emit-el3-entry ()
  ;; x20 = +shared+, x23 = +fuse+
  (emit-at +tzram+)
  (emit-imm32 20 +shared+)
  (emit-imm32 23 +fuse+)

  ;; Read FUSE state in Secure EL3
  (emit (a64-ldrw 2 23 +fuse-ctrl+))
  (emit (a64-strw 2 20 #x08))          ; [shared+08] = #x00040000
  (emit (a64-ldrw 2 23 +fuse-sku+))
  (emit (a64-strw 2 20 #x0C))          ; [shared+0C] = #x83
  (emit (a64-ldrw 2 23 +fuse-odm4+))
  (emit (a64-strw 2 20 #x10))          ; [shared+10] = #x204

  ;; Set sticky FUSE locks: PRIVATEKEYDISABLE and DISABLEREGPROGRAM
  (emit-mmio-w32 23 +fuse-pkdis+  1)
  (emit-mmio-w32 23 +fuse-disreg+ 1)

  ;; Set HCR_EL2.RW=1 and drop to NS EL1h at +el1-code+
  (emit-imm32 1 #x80000000)
  (emit (a64-msr-hcr-el2 1))
  (emit-imm32 1 #x501)                 ; SCR_EL3: RW=1, HCE=1, NS=1
  (emit (a64-msr-scr-el3 1))
  (emit-imm32 1 #x3C5)                 ; SPSR_EL3: EL1h, DAIF masked
  (emit (a64-msr-spsr-el3 1))
  (emit-imm32 1 +el1-code+)
  (emit (a64-msr-elr-el3 1))
  (emit +insn-eret+))

(defun emit-el1-code ()
  (emit-at +el1-code+)
  (emit-imm32 1 +vbar-el1+)
  (emit (a64-msr-vbar-el1 1))
  (emit-imm32 1 +sp-el1+)
  (emit (a64-mov-sp 1))

  ;; 1) FUSE NS readback & confirm sticky locks reject clear/bypass programming
  (emit (a64-ldrw 2 23 +fuse-sku+))
  (emit (a64-strw 2 20 #x14))          ; [shared+14] = #x83
  (emit (a64-ldrw 2 23 +fuse-pkey0+))
  (emit (a64-strw 2 20 #x18))          ; [shared+18] = #xFFFFFFFF (masked)
  (emit (a64-ldrw 2 23 +fuse-wracc+))
  (emit (a64-strw 2 20 #x1C))          ; [shared+1C] = #x10000 (bit 16 locked)
  (emit-mmio-w32 23 +fuse-disreg+ 0)   ; attempt to clear sticky lock
  (emit-mmio-w32 23 +fuse-bypass+ 1)   ; attempt to enable bypass
  (emit-mmio-w32 23 +fuse-odm4+ #xDEAD) ; attempt to overwrite ODM4
  (emit (a64-ldrw 2 23 +fuse-disreg+))
  (emit (a64-strw 2 20 #x20))          ; [shared+20] = 1 (still locked)
  (emit (a64-ldrw 2 23 +fuse-odm4+))
  (emit (a64-strw 2 20 #x24))          ; [shared+24] = #x204 (rejected)

  ;; 2) I2C5 MAX77620 PMIC (#x3C): read CID4 (#x5C), write/read SD0 (#x16)
  (emit-imm32 24 +i2c5+)
  (emit-i2c-read-reg 24 +max77620-addr+ #x5C 1 #x28) ; [shared+28] = #x35
  (emit-i2c-write-reg8 24 +max77620-addr+ #x16 #x24)
  (emit-i2c-read-reg 24 +max77620-addr+ #x16 1 #x2C) ; [shared+2C] = #x24

  ;; 3) I2C1 MAX17050 Fuel Gauge (#x36): read 16-bit LE RepSOC (#x06) and VCELL (#x09)
  (emit-imm32 25 +i2c1+)
  (emit-i2c-read-reg 25 +max17050-addr+ #x06 2 #x30) ; [shared+30] = #x6400
  (emit-i2c-read-reg 25 +max17050-addr+ #x09 2 #x34) ; [shared+34] = #xD200

  ;; 4) APB-DMA channel 0 (64 bytes, ONCE, FLOW=0) <-> PMC_SCRATCH0 (#x7000E440)
  (emit-imm32 26 +apbdma+)
  (emit-imm32 27 +pmc-scratch0+)
  (emit-mmio-w32 26 +dma-cmd+ #x80000000) ; GEN = 1
  ;; 4a) DIR=1 (DRAM -> APB register), 64 bytes (WCOUNT = 60 = #x3C)
  (emit-mmio-w32 26 +dma-ch0-ahb+  +dma-src+)
  (emit-mmio-w32 26 +dma-ch0-apb+  +pmc-scratch0+)
  (emit-mmio-w32 26 +dma-ch0-wcnt+ #x3C)
  (emit-mmio-w32 26 +dma-ch0-csr+  #x98000000) ; ENB | DIR | ONCE
  (emit (a64-ldrw 2 26 +dma-ch0-sta+))
  (emit (a64-strw 2 20 #x38))          ; [shared+38] = #x40000000 (ISE_EOC)
  (emit (a64-ldrw 2 26 +dma-ch0-bytes+))
  (emit (a64-strw 2 20 #x3C))          ; [shared+3C] = 64
  (emit (a64-ldrw 2 27 #x00))
  (emit (a64-strw 2 20 #x40))          ; [shared+40] = #xD0A0000F (last word)
  (emit-mmio-w32 26 +dma-ch0-sta+ #x40000000) ; W1C ISE_EOC

  ;; 4b) DIR=0 (APB register -> DRAM), 64 bytes (WCOUNT = 60 = #x3C)
  (emit-mmio-w32 27 #x00 +dma-rx-pat+)
  (emit-mmio-w32 26 +dma-ch0-ahb+  +dma-dst+)
  (emit-mmio-w32 26 +dma-ch0-apb+  +pmc-scratch0+)
  (emit-mmio-w32 26 +dma-ch0-wcnt+ #x3C)
  (emit-mmio-w32 26 +dma-ch0-csr+  #x88000000) ; ENB | ONCE (DIR=0)
  (emit (a64-ldrw 2 26 +dma-ch0-sta+))
  (emit (a64-strw 2 20 #x44))          ; [shared+44] = #x40000000 (ISE_EOC)
  (emit-mmio-w32 26 +dma-ch0-sta+ #x40000000) ; W1C ISE_EOC
  (emit (a64-ldrw 2 26 +dma-ch0-sta+))
  (emit (a64-strw 2 20 #x48))          ; [shared+48] = 0

  ;; 5) Completion marker and halt
  (emit-imm32 1 +done-mark+)
  (emit (a64-strw 1 20 #x00))          ; [shared+00] = +done-mark+
  (emit +insn-wfi+))

(defun dma-dst-matches-p (want)
  (declare (type u32 want))
  (let ((i 0)
        (ok t))
    (declare (type u32 i))
    (loop while (and ok (< i 16)) do
      (when (/= (dev-dma-read32 (+ +dma-dst+ (* i 4))) want)
        (setq ok nil))
      (setq i (+ i 1)))
    ok))

(defun test-i2c-fuse-apbdma ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)

  ;; Fill APB-DMA source buffer (64 bytes = 16 words) and zero destination buffer
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< i 16) do
      (dev-dma-write32 (+ +dma-src+ (* i 4)) (logior #xD0A00000 i))
      (dev-dma-write32 (+ +dma-dst+ (* i 4)) 0)
      (setq i (+ i 1))))

  (emit-el3-entry)
  (emit-el1-vectors)
  (emit-el1-code)

  ;; Power on Core 0 at +tzram+ (Secure EL3)
  (w32 (+ +pmc+ #x30) (logior #x100 0))
  (w32 (+ +pmc+ #x30) (logior #x100 15))
  (w32 (+ +pmc+ #x30) (logior #x100 14))
  (w32 (+ +flow+ #x040) 1)
  (w32 (+ +sb+ #x230) +tzram+)
  (w32 (+ +sb+ #x234) 0)
  (w32 (+ +car+ #x454) (logior 1 (ash 1 16) (ash 1 29)))

  ;; Run Core 0 until completion marker
  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 500) (/= (r32 +shared+) +done-mark+)) do
      (ccplex-step)
      (setq steps (+ steps 1))))

  (check "completion marker set with zero unexpected EL1 faults"
         (list (r32 +shared+) (r32 (+ +shared+ #x04)))
         (list +done-mark+ 0))

  (check "FUSE Secure EL3 read ctrl/SKU/ODM4 and sticky locks enforced in NS EL1h"
         (list (r32 (+ +shared+ #x08))
               (r32 (+ +shared+ #x0C))
               (r32 (+ +shared+ #x10))
               (r32 (+ +shared+ #x14))
               (r32 (+ +shared+ #x18))
               (r32 (+ +shared+ #x1C))
               (r32 (+ +shared+ #x20))
               (r32 (+ +shared+ #x24)))
         '(#x00040000 #x83 #x204 #x83 #xFFFFFFFF #x10000 1 #x204))

  (check "I2C5 MAX77620 PMIC CID4=0x35 and SD0 write/readback=0x24"
         (list (r32 (+ +shared+ #x28)) (r32 (+ +shared+ #x2C)))
         '(#x35 #x24))

  (check "I2C1 MAX17050 fuel gauge RepSOC=0x6400 and VCELL=0xD200"
         (list (r32 (+ +shared+ #x30)) (r32 (+ +shared+ #x34)))
         '(#x6400 #xD200))

  (check "APB-DMA ch0 64-byte TX/RX matched PMC_SCRATCH0 and W1C cleared ISE_EOC"
         (list (r32 (+ +shared+ #x38))
               (r32 (+ +shared+ #x3C))
               (r32 (+ +shared+ #x40))
               (r32 (+ +shared+ #x44))
               (r32 (+ +shared+ #x48))
               (dma-dst-matches-p +dma-rx-pat+))
         (list #x40000000 64 #xD0A0000F #x40000000 0 t))

  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-i2c-fuse-apbdma)
(format t "nx_ccplex_i2c_fuse_apbdma: all passed~%")

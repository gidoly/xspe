;;;; ccplex_car_ape_evp.lisp - Slice 128: CCPLEX Live Tegra X1 CAR PLL Lock /
;;;;   CLK_ENB & RST_DEV Set+Clr + APE (ADMA / AMISC / AGIC) & BPMP EVP/FLOW_CTLR:
;;;;   - Core 0 boots in Secure EL3 at TZRAM (+tzram+ = #x7C010000):
;;;;     1. Sets HCR_EL2.RW=1 (#x80000000), SCR_EL3=#x501, and ERETs to NS EL1h.
;;;;   - In NS EL1h (+el1-code+ = #x80010000):
;;;;     1. Installs VBAR_EL1 (+vbar-el1+) and SP_EL1 (+sp-el1+), unmasks IRQ.
;;;;     2. Enables PLLP (#xA0), PLLX (#xE0), and PLLE (#xE8) in CAR (#x60006000)
;;;;        and verifies PLL_LOCK bit 27 asserts (and PLLE_MISC bit 11). Exercises
;;;;        CLK_ENB_L_SET/CLR (#x320/#x324) and RST_DEV_L_SET/CLR (#x300/#x304).
;;;;     3. Writes & reads back EVP_COP_RESET_VECTOR (#x6000F200) and
;;;;        FLOW_CTLR_HALT_COP_EVENTS (#x60007004). Host verifies flow-cop-halted-p.
;;;;     4. Exercises APE (#x702C0000..#x702FFFFF): ADMA (#x702E2000) ch0 ctrl,
;;;;        INT_SET/STATUS/GLOBAL_INT_CLEAR, soft reset; AMISC SHRD_MBOX_0
;;;;        (#x702EC058) + AGIC GICD_ISPENDR2 (#x702F9208) SPI 32 (INTID 64).
;;;;     5. Writes completion marker (+done-mark+), confirms zero unexpected
;;;;        EL1 faults and *soc-unmapped* == 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED live boot.

(in-package :sys.nx.ccplex)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defconstant +all+         #xFFFFFFFF)
(defconstant +car+         #x60006000)
(defconstant +flow+        #x60007000)
(defconstant +sb+          #x6000C000)
(defconstant +evp+         #x6000F000)
(defconstant +pmc+         #x7000E400)
(defconstant +adma+        #x702E2000)
(defconstant +amisc+       #x702EC000)
(defconstant +agic-dist+   #x702F9000)
(defconstant +tzram+       #x7C010000)

;; DRAM layout
(defconstant +el1-code+    #x80010000)
(defconstant +vbar-el1+    #x80011000)
(defconstant +sp-el1+      #x80018000)
(defconstant +shared+      #x80020000)

;; CAR offsets
(defconstant +car-rst-l+       #x004)
(defconstant +car-clk-enb-l+   #x010)
(defconstant +car-pllp-base+   #x0A0)
(defconstant +car-pllx-base+   #x0E0)
(defconstant +car-plle-base+   #x0E8)
(defconstant +car-plle-misc+   #x0EC)
(defconstant +car-rst-l-set+   #x300)
(defconstant +car-rst-l-clr+   #x304)
(defconstant +car-clk-l-set+   #x320)
(defconstant +car-clk-l-clr+   #x324)

;; ADMA offsets (relative to +adma+ = #x702E2000)
(defconstant +adma-ch0-ctrl+   #x000)
(defconstant +adma-ch0-srst+   #x004)
(defconstant +adma-ch0-stat+   #x00C)
(defconstant +adma-ch0-istat+  #x010)
(defconstant +adma-ch0-iset+   #x014)
(defconstant +adma-gistat+     #xC20)
(defconstant +adma-giclr+      #xC2C)

;; AMISC / AGIC offsets
(defconstant +amisc-mbox0+     #x058)
(defconstant +agic-ispendr2+   #x208)

(defconstant +done-mark+       #xCAFE1280)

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

(defconstant +insn-eret+    #xD69F03E0)
(defconstant +insn-wfi+     #xD503207F)
(defconstant +insn-daifclr+ #xD50342FF) ; MSR DAIFCLR, #2 (unmask IRQ)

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

(defun emit-el1-vectors ()
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< i 16) do
      (let ((slot (+ +vbar-el1+ (* i #x80))))
        (declare (type u64 slot))
        (emit-at slot)
        (emit-imm32 28 +shared+)
        (emit (a64-ldrw 29 28 #x04))
        (emit (a64-addw-imm 29 29 1))
        (emit (a64-strw 29 28 #x04))
        (emit +insn-wfi+))
      (setq i (+ i 1)))))

(defun emit-el3-entry ()
  ;; x20 = +shared+
  (emit-at +tzram+)
  (emit-imm32 20 +shared+)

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
  (emit +insn-daifclr+)

  ;; 1) CAR (#x60006000): PLLP/PLLX/PLLE lock + CLK_ENB_L & RST_DEV_L SET/CLR
  (emit-imm32 21 +car+)
  (emit-mmio-w32 21 +car-pllp-base+ #x40110408)
  (emit-mmio-w32 21 +car-pllx-base+ #x40001402)
  (emit-mmio-w32 21 +car-plle-base+ #x40000201)
  (emit (a64-ldrw 2 21 +car-pllp-base+))
  (emit (a64-strw 2 20 #x08))          ; [shared+08] = #x48110408 (LOCK bit 27)
  (emit (a64-ldrw 2 21 +car-pllx-base+))
  (emit (a64-strw 2 20 #x0C))          ; [shared+0C] = #x48001402 (LOCK bit 27)
  (emit (a64-ldrw 2 21 +car-plle-base+))
  (emit (a64-strw 2 20 #x10))          ; [shared+10] = #x48000201 (LOCK bit 27)
  (emit (a64-ldrw 2 21 +car-plle-misc+))
  (emit (a64-strw 2 20 #x14))          ; [shared+14] = #x00000800 (PLLE_LOCK bit 11)

  (emit-mmio-w32 21 +car-clk-l-set+ #x000000A5)
  (emit (a64-ldrw 2 21 +car-clk-enb-l+))
  (emit (a64-strw 2 20 #x18))          ; [shared+18] = #x000000A5
  (emit-mmio-w32 21 +car-clk-l-clr+ #x00000024)
  (emit (a64-ldrw 2 21 +car-clk-enb-l+))
  (emit (a64-strw 2 20 #x1C))          ; [shared+1C] = #x00000081

  (emit-mmio-w32 21 +car-rst-l-set+ #x0000005A)
  (emit (a64-ldrw 2 21 +car-rst-l+))
  (emit (a64-strw 2 20 #x20))          ; [shared+20] = #x0000005A
  (emit-mmio-w32 21 +car-rst-l-clr+ #x00000018)
  (emit (a64-ldrw 2 21 +car-rst-l+))
  (emit (a64-strw 2 20 #x24))          ; [shared+24] = #x00000042

  ;; 2) EVP_COP_RESET_VECTOR (#x6000F200) & FLOW_CTLR_HALT_COP_EVENTS (#x60007004)
  (emit-imm32 22 +evp+)
  (emit-mmio-w32 22 #x200 #x40010000)
  (emit (a64-ldrw 2 22 #x200))
  (emit (a64-strw 2 20 #x28))          ; [shared+28] = #x40010000

  (emit-imm32 23 +flow+)
  (emit-mmio-w32 23 #x004 #x40000000)  ; MODE_STOP (2 << 29)
  (emit (a64-ldrw 2 23 #x004))
  (emit (a64-strw 2 20 #x2C))          ; [shared+2C] = #x40000000

  ;; 3) APE: ADMA ch0 INT_SET/STATUS/GLOBAL_INT_CLEAR/SRST + AMISC mailbox + AGIC ISPENDR2
  (emit-imm32 24 +adma+)
  (emit-mmio-w32 24 +adma-ch0-ctrl+ #x00000001)
  (emit-mmio-w32 24 +adma-ch0-iset+ #x00000001)
  (emit (a64-ldrw 2 24 +adma-gistat+))
  (emit (a64-strw 2 20 #x30))          ; [shared+30] = #x00000001
  (emit (a64-ldrw 2 24 +adma-ch0-istat+))
  (emit (a64-strw 2 20 #x34))          ; [shared+34] = #x00000001
  (emit-mmio-w32 24 +adma-giclr+ #x00000001)
  (emit (a64-ldrw 2 24 +adma-gistat+))
  (emit (a64-strw 2 20 #x38))          ; [shared+38] = #x00000000
  (emit-mmio-w32 24 +adma-ch0-srst+ #x00000001)
  (emit (a64-ldrw 2 24 +adma-ch0-stat+))
  (emit (a64-strw 2 20 #x3C))          ; [shared+3C] = #x00000000

  (emit-imm32 25 +amisc+)
  (emit-mmio-w32 25 +amisc-mbox0+ #x8000A5A5)
  (emit (a64-ldrw 2 25 +amisc-mbox0+))
  (emit (a64-strw 2 20 #x40))          ; [shared+40] = #x8000A5A5

  (emit-imm32 26 +agic-dist+)
  (emit (a64-ldrw 2 26 +agic-ispendr2+))
  (emit (a64-strw 2 20 #x44))          ; [shared+44] = #x000000E1 (SPI 32 full + 37..39 empty)

  ;; Completion marker and halt
  (emit-imm32 1 +done-mark+)
  (emit (a64-strw 1 20 #x00))          ; [shared+00] = +done-mark+
  (emit +insn-wfi+))

(defun test-car-ape-evp ()
  (soc-reset)
  (ccplex-reset)
  (setq sys.nx.soc::*soc-cpu* 0 sys.nx.soc::*soc-ns* 0)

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

  (let ((steps 0))
    (declare (type u32 steps))
    (loop while (and (< steps 500) (/= (r32 +shared+) +done-mark+)) do
      (ccplex-step)
      (setq steps (+ steps 1))))

  (check "completion marker set with zero unexpected EL1 faults"
         (list (r32 +shared+) (r32 (+ +shared+ #x04)))
         (list +done-mark+ 0))

  (check "CAR PLLP/PLLX/PLLE lock asserted automatically"
         (list (r32 (+ +shared+ #x08))
               (r32 (+ +shared+ #x0C))
               (r32 (+ +shared+ #x10))
               (r32 (+ +shared+ #x14)))
         '(#x48110408 #x48001402 #x48000201 #x800))

  (check "CAR CLK_ENB_L and RST_DEV_L SET/CLR round-trip"
         (list (r32 (+ +shared+ #x18))
               (r32 (+ +shared+ #x1C))
               (r32 (+ +shared+ #x20))
               (r32 (+ +shared+ #x24)))
         '(#xA5 #x81 #x5A #x42))

  (check "BPMP EVP_COP_RESET_VECTOR and FLOW_CTLR_HALT_COP_EVENTS"
         (list (r32 (+ +shared+ #x28))
               (r32 (+ +shared+ #x2C))
               (sys.nx.soc::flow-cop-halted-p))
         '(#x40010000 #x40000000 1))

  (check "APE ADMA ch0 INT_SET/CLEAR/SRST and AMISC mailbox -> AGIC SPI 32"
         (list (r32 (+ +shared+ #x30))
               (r32 (+ +shared+ #x34))
               (r32 (+ +shared+ #x38))
               (r32 (+ +shared+ #x3C))
               (r32 (+ +shared+ #x40))
               (r32 (+ +shared+ #x44)))
         '(1 1 0 0 #x8000A5A5 #xE1))

  (check "no unmapped SoC accesses" sys.nx.soc::*soc-unmapped* 0))

(test-car-ape-evp)
(format t "nx_ccplex_car_ape_evp: all passed~%")

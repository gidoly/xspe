;;;; firm_dualcpu_boot_i2c_gpio.lisp - Unit tests for 3DS LLE Batch 19:
;;;;   - End-to-end ARM9 + ARM11 dual-CPU FIRM boot via lle-load-firm-mem (clearing prior halt),
;;;;     AES-128 + SHA-256 + RSA crypto verification, ARM9 MPU + ARM11 VMSA MMU active,
;;;;     and real dual-CPU lle-step WFI/IRQ wake + shared AXI WRAM / PXI handshake
;;;;   - ARM9/ARM11 WFI (CP15 c7,c0,4 and ARM9 c7,c8,2) immediate resume when IRQ already pending
;;;;   - GPIO GIC SPI (#x60..#x64) deassertion on GPIO_IRQ_EN clear
;;;;   - I2C0/1/2 transfer-complete interrupts (I2C_CNT bit 6 -> GIC SPIs #x54/#x55/#x56)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.ctr.lle)

(declaim (type u32 *fail*))
(defparameter *fail* 0)

(defun check-eq (id got exp)
  (declare (type u32 id got exp))
  (when (/= got exp)
    (say 0 "FAIL #" (udec id) ": got " (hex got 8) " expected " (hex exp 8))
    (setq *fail* (+ *fail* 1)))
  nil)

(defun gic-enable-spi-core (id core)
  (declare (type u32 id) (type u8 core))
  (let* ((word (ash id -5))
         (bit  (logand id 31))
         (tw   (logand id #xFFFFFFFC))
         (tb   (* (logand id 3) 8))
         (tmask (if (= core 1) 2 1)))
    (declare (type u32 word bit tw tb tmask))
    (setq *bus-master* core)
    (lle-write32 0 #x17E01000 1)
    (lle-write32 0 (+ #x17E01100 (* word 4)) (ash 1 bit))
    (lle-write32 0 (+ #x17E01800 tw)
                 (logior (lle-read32 0 (+ #x17E01800 tw)) (ash tmask tb)))
    (lle-write32 0 #x17E00104 #xF0)
    (lle-write32 0 #x17E00100 1)
    (setq *bus-master* 0))
  nil)

(defun test-firm-dualcpu-boot-and-pxi ()
  (lle-reset)
  (let ((stage #x20010000)
        (l1-base #x20004000)
        ;; ARM11 Kernel11 code (#x50 bytes = 20 words) loaded at PA #x1FF80100:
        ;;   +00: MCR p15, 0, r0, c7, c0, 4  (WFI until ARM9 PXI_SYNC9 SPI #x50)
        ;;   +04: LDR r0, [pc, #0x34]        (PXI11 = #x10163000)
        ;;   +08: LDR r1, [pc, #0x34]        (VA #x80080400 -> PA #x1FF80400)
        ;;   +0C: LDR r2, [pc, #0x34]        (#xA5A55A5A)
        ;;   +10: LDR r3, [r0, #0x0C]        (PXI_RECV11 token)
        ;;   +14: LDR r4, [r1, #0x00]        (shared payload)
        ;;   +18: EOR r4, r4, r2
        ;;   +1C: ADD r4, r4, r3
        ;;   +20: STR r4, [r1, #0x04]        (write reply to VA #x80080404)
        ;;   +24: STR r4, [r0, #0x08]        (push reply to PXI_SEND11)
        ;;   +28: LDR r5, [pc, #0x1C]        (#xA000B100 -> PXI_SYNC11 trigger + #xB1)
        ;;   +2C: STR r5, [r0, #0x00]        (wake ARM9 via IRQ 12)
        ;;   +30: B .
        (k11 (make-array 20 :element-type 'u32
                         :initial-contents '(#xEE070F90 #xE59F0034 #xE59F1034 #xE59F2034
                                             #xE590300C #xE5914000 #xE0244002 #xE0844003
                                             #xE5814004 #xE5804008 #xE59F501C #xE5805000
                                             #xEAFFFFFE #xE1A00000 #xE1A00000 #xE1A00000
                                             #x10163000 #x80080400 #xA5A55A5A #xA000B100)))
        ;; ARM9 Process9 code (#x58 bytes = 22 words) loaded at PA #x08000000:
        ;;   +00: LDR r0, [pc, #0x38]        (PXI9 = #x10008000)
        ;;   +04: LDR r1, [pc, #0x38]        (AXI WRAM = #x1FF80400)
        ;;   +08: LDR r2, [pc, #0x38]        (payload = #x12345678)
        ;;   +0C: LDR r3, [pc, #0x38]        (token = #x00001001)
        ;;   +10: STR r2, [r1, #0x00]        (store payload)
        ;;   +14: STR r3, [r0, #0x08]        (push token to PXI_SEND9)
        ;;   +18: LDR r4, [pc, #0x30]        (#xA0009A00 -> PXI_SYNC9 trigger + #x9A)
        ;;   +1C: STR r4, [r0, #0x00]        (wake ARM11 via SPI #x50)
        ;;   +20: MCR p15, 0, r0, c7, c0, 4  (WFI until ARM11 PXI_SYNC11 IRQ 12)
        ;;   +24: LDR r5, [r0, #0x0C]        (PXI_RECV9 reply)
        ;;   +28: LDR r6, [r1, #0x04]        (shared reply)
        ;;   +2C: LDR r7, [pc, #0x20]        (#x08001000 ARM9 WRAM result)
        ;;   +30: STR r5, [r7, #0x00]
        ;;   +34: STR r6, [r7, #0x04]
        ;;   +38: B .
        (p9 (make-array 22 :element-type 'u32
                        :initial-contents '(#xE59F0038 #xE59F1038 #xE59F2038 #xE59F3038
                                            #xE5812000 #xE5803008 #xE59F4030 #xE5804000
                                            #xEE070F90 #xE590500C #xE5916004 #xE59F7020
                                            #xE5875000 #xE5876004 #xEAFFFFFE #xE1A00000
                                            #x10008000 #x1FF80400 #x12345678 #x00001001
                                            #xA0009A00 #x08001000)))
        (ct (make-array 20 :element-type 'u32 :initial-element 0))
        (h0 0) (h1 0))
    (declare (type u32 stage l1-base h0 h1))

    ;; 1) AES-128 ECB encrypt + decrypt roundtrip of the 80-byte ARM11 Kernel11 payload
    (lle-write8 1 #x10009011 #x10)
    (lle-write32 1 #x10009100 #x424F4F54)
    (lle-write32 1 #x10009100 #x394B4559)
    (lle-write32 1 #x10009100 #x4649524D)
    (lle-write32 1 #x10009100 #x31393030)
    (lle-write8 1 #x10009010 #x10)
    ;; Compute reference SHA-256 of plaintext Kernel11 payload
    (lle-write32 1 #x1000A000 #x00000009)
    (dotimes (i 20) (lle-write32 1 #x1000A080 (aref k11 i)))
    (lle-write32 1 #x1000A000 #x0000000A)
    (setq h0 (lle-read32 1 #x1000A040)
          h1 (lle-read32 1 #x1000A044))
    ;; Encrypt 5 blocks (80 bytes) with AES-128 ECB (mode 7)
    (lle-write32 1 #x10009004 (ash 5 16))
    (lle-write32 1 #x10009000 #x38C00000)
    (dotimes (b 5)
      (dotimes (w 4) (lle-write32 1 #x10009008 (aref k11 (+ (* b 4) w))))
      (dotimes (w 4) (setf (aref ct (+ (* b 4) w)) (lle-read32 1 #x1000900C))))
    ;; Decrypt 5 blocks back into synthetic FIRM0 staging buffer
    (lle-zero-range stage #x400)
    (mem-write 32 stage #x4D524946 :le)         ; "FIRM"
    (mem-write 32 (+ stage #x08) #x1FF80100 :le) ; ARM11 entry
    (mem-write 32 (+ stage #x0C) #x08000000 :le) ; ARM9 entry
    ;; Section 0: ARM11 Kernel11 -> #x1FF80100 (80 bytes)
    (mem-write 32 (+ stage #x40 #x00) #x200 :le)
    (mem-write 32 (+ stage #x40 #x04) #x1FF80100 :le)
    (mem-write 32 (+ stage #x40 #x08) #x50 :le)
    (mem-write 32 (+ stage #x40 #x0C) 0 :le)
    (lle-write32 1 #x10009004 (ash 5 16))
    (lle-write32 1 #x10009000 #x30C00000)
    (lle-write32 1 #x1000A000 #x00000009)
    (dotimes (b 5)
      (dotimes (w 4) (lle-write32 1 #x10009008 (aref ct (+ (* b 4) w))))
      (dotimes (w 4)
        (let ((pt (lle-read32 1 #x1000900C)))
          (declare (type u32 pt))
          (mem-write 32 (+ stage #x200 (* (+ (* b 4) w) 4)) pt :le)
          (lle-write32 1 #x1000A080 pt))))
    (lle-write32 1 #x1000A000 #x0000000A)
    (check-eq 1 (lle-read32 1 #x1000A040) h0)
    (check-eq 2 (lle-read32 1 #x1000A044) h1)

    ;; 2) RSA signature modexp check: 65^17 mod 3233 = 2790
    (dotimes (i 64)
      (lle-write32 1 (+ #x1000B400 (* i 4)) 0)
      (lle-write32 1 (+ #x1000B800 (* i 4)) 0))
    (lle-write32 1 #x1000B4FC 3233)
    (lle-write32 1 #x1000B8FC 65)
    (lle-write32 1 #x1000B200 17)
    (lle-write32 1 #x1000B000 #x00000001)
    (check-eq 3 (lle-read32 1 #x1000B8FC) 2790)

    ;; Section 1: ARM9 Process9 -> #x08000000 (88 bytes)
    (mem-write 32 (+ stage #x70 #x00) #x280 :le)
    (mem-write 32 (+ stage #x70 #x04) #x08000000 :le)
    (mem-write 32 (+ stage #x70 #x08) #x58 :le)
    (mem-write 32 (+ stage #x70 #x0C) 1 :le)
    (dotimes (i 22)
      (mem-write 32 (+ stage #x280 (* i 4)) (aref p9 i) :le))

    ;; 3) Verify lle-load-firm-mem clears prior halted state on both CPUs
    (setf (arm-halted *arm11-0*) 1
          (arm-halted *arm9*) 1)
    (check-eq 4 (lle-load-firm-mem stage #x400) 1)
    (check-eq 5 (arm-halted *arm11-0*) 0)
    (check-eq 6 (arm-halted *arm9*) 0)
    (check-eq 7 (arm-pc *arm11-0*) #x1FF80100)
    (check-eq 8 (arm-pc *arm9*) #x08000000)

    ;; 4) Enable PXI FIFO + SYNC IRQs on both CPUs (GIC SPI #x50 for ARM11, IRQ9 bit 12 for ARM9)
    (gic-enable-spi-core #x50 0)
    (lle-write32 1 #x10001004 #xFFFFFFFF)
    (lle-write32 1 #x10001000 (ash 1 12))
    (lle-write32 0 #x10163000 #x80000000)
    (lle-write32 0 #x10163004 #x8000)
    (lle-write32 1 #x10008000 #x80000000)
    (lle-write32 1 #x10008004 #x8000)

    ;; 5) Enable ARM946E-S CP15 MPU (Region 0: 4GiB deny; Regions 1..3: WRAM, IO, AXI WRAM R/W)
    (setf (aref (arm-cp15 *arm9*) (+ +cp15-region+ 0)) #x0000003F ; 4 GiB
          (aref (arm-cp15 *arm9*) (+ +cp15-region+ 1)) #x08000027 ; 1 MiB ARM9 WRAM
          (aref (arm-cp15 *arm9*) (+ +cp15-region+ 2)) #x1000001F ; 64 KiB ARM9 IO
          (aref (arm-cp15 *arm9*) (+ +cp15-region+ 3)) #x1FF80025 ; 512 KiB AXI WRAM
          (aref (arm-cp15 *arm9*) (+ +cp15-dap+ 2))    #x00003330
          (aref (arm-cp15 *arm9*) +cp15-control+)
          (logior (aref (arm-cp15 *arm9*) +cp15-control+) 1))

    ;; 6) Enable ARM11 Core 0 VMSA MMU (Client domains, VA #x80000000 -> PA #x1FF00000)
    (lle-zero-range l1-base #x4000)
    (mem-write 32 (+ l1-base (* #x101 4)) #x10100402 :le) ; IO PXI11
    (mem-write 32 (+ l1-base (* #x17E 4)) #x17E00402 :le) ; MPCore GIC
    (mem-write 32 (+ l1-base (* #x1FF 4)) #x1FF00402 :le) ; AXI WRAM identity
    (mem-write 32 (+ l1-base (* #x800 4)) #x1FF00402 :le) ; VA #x80080400 -> PA #x1FF80400
    (setf (aref (arm-cp15 *arm11-0*) +cp15-ttbr0+) l1-base
          (aref (arm-cp15 *arm11-0*) +cp15-ttbcr+) 0
          (aref (arm-cp15 *arm11-0*) +cp15-dacr+)  #x55555555
          (aref (arm-cp15 *arm11-0*) +cp15-control+) 1)

    ;; 7) Run dual-CPU FIRM boot & PXI handshake via real lle-step!
    (let ((u0 *lle-unmapped*))
      (declare (type u64 u0))
      (dotimes (i 50) (lle-step))
      (check-eq 9  (if (= *lle-unmapped* u0) 1 0) 1)
      (check-eq 10 (arm-halted *arm11-0*) 0)
      (check-eq 11 (arm-halted *arm9*) 0)
      (check-eq 12 (arm-pc *arm11-0*) #x1FF80130)
      (check-eq 13 (arm-pc *arm9*) #x08000038)
      ;; Expected reply = (#x12345678 XOR #xA5A55A5A) + #x00001001 = #xB7911C23
      (check-eq 14 (lle-read32 1 #x08001000) #xB7911C23)
      (check-eq 15 (lle-read32 1 #x08001004) #xB7911C23)
      (check-eq 16 (lle-read8 0 #x10163000) #x9A)
      (check-eq 17 (lle-read8 1 #x10008000) #xB1)))
  nil)

(defun test-wfi-pending-irq-race ()
  (lle-reset)
  ;; 1) ARM11 executes real MCR p15, 0, r0, c7, c0, 4 (WFI) while SPI #x50 is ALREADY pending
  (gic-enable-spi-core #x50 0)
  (lle-write32 0 #x10163000 #x80000000)
  (lle-write32 1 #x10008000 #x20000000) ; pre-assert SPI #x50 before ARM11 hits WFI
  (check-eq 20 (arm-irq-line *arm11-0*) 1)
  (lle-write32 0 #x1FF80200 #xEE070F90) ; MCR p15, 0, r0, c7, c0, 4 (WFI)
  (lle-write32 0 #x1FF80204 #xE3A04042) ; MOV r4, #0x42
  (lle-write32 0 #x1FF80208 #xEAFFFFFE) ; B .
  (setf (arm-pc *arm11-0*) #x1FF80200
        (arm-cpsr *arm11-0*) #xD3
        (aref (arm-r *arm11-0*) 4) 0)
  ;; Park ARM9 on B .
  (lle-write32 1 #x00000200 #xEAFFFFFE)
  (setf (arm-pc *arm9*) #x00000200
        (arm-cpsr *arm9*) #xD3)
  (dotimes (i 3) (lle-step))
  (check-eq 21 (arm-halted *arm11-0*) 0)
  (check-eq 22 (aref (arm-r *arm11-0*) 4) #x42)
  (check-eq 23 (arm-pc *arm11-0*) #x1FF80208)

  ;; 2) ARM9 executes both c7,c0,4 and legacy c7,c8,2 WFI while IRQ 12 is ALREADY pending
  (lle-write32 1 #x10001004 #xFFFFFFFF)
  (lle-write32 1 #x10001000 (ash 1 12))
  (lle-write32 1 #x10008000 #x80000000)
  (lle-write32 0 #x10163000 #x20000000) ; pre-assert ARM9 IRQ 12
  (check-eq 24 (arm-irq-line *arm9*) 1)
  (lle-write32 1 #x00000210 #xEE070F90) ; MCR p15, 0, r0, c7, c0, 4 (WFI)
  (lle-write32 1 #x00000214 #xEE070F58) ; MCR p15, 0, r0, c7, c8, 2 (ARM946E WFI)
  (lle-write32 1 #x00000218 #xE3A05055) ; MOV r5, #0x55
  (lle-write32 1 #x0000021C #xEAFFFFFE) ; B .
  (setf (arm-pc *arm9*) #x00000210
        (arm-cpsr *arm9*) #xD3
        (aref (arm-r *arm9*) 5) 0)
  (dotimes (i 8) (lle-step))
  (check-eq 25 (arm-halted *arm9*) 0)
  (check-eq 26 (aref (arm-r *arm9*) 5) #x55)
  (check-eq 27 (arm-pc *arm9*) #x0000021C)
  nil)

(defun test-gpio-irq-deassert ()
  (lle-reset)
  (gic-enable-spi-core #x60 0)
  (gic-enable-spi-core #x61 0)
  (gic-enable-spi-core #x62 0)
  (gic-enable-spi-core #x63 0)
  (gic-enable-spi-core #x64 0)
  ;; Bank 0 bit 0 (shell hinge, SPI #x63): falling edge (default data=1 -> 0)
  (lle-write16 0 #x10147004 #x0000) ; falling edge
  (lle-write16 0 #x10147006 #x0001) ; IRQ_EN bit 0
  (gpio-set-input 0 0 0)
  (check-eq 30 (arm-irq-line *arm11-0*) 1)
  ;; Clearing IRQ_EN bit 0 deasserts SPI #x63
  (lle-write16 0 #x10147006 #x0000)
  (check-eq 31 (arm-irq-line *arm11-0*) 0)
  ;; Bank 1 bit 0 (headphone, SPI #x61): rising edge
  (lle-write16 0 #x10147014 #x0001) ; rising edge bit 0
  (lle-write16 0 #x10147016 #x0001) ; IRQ_EN bit 0
  (gpio-set-input 1 0 1)
  (check-eq 32 (arm-irq-line *arm11-0*) 1)
  (lle-write16 0 #x10147016 #x0000)
  (check-eq 33 (arm-irq-line *arm11-0*) 0)
  ;; Bank 1 bit 2 (SPI #x62 rising): assert then clear IRQ_EN bit 2
  (lle-write16 0 #x10147014 #x0004) ; rising edge bit 2
  (lle-write16 0 #x10147016 #x0004) ; IRQ_EN bit 2
  (gpio-set-input 1 2 1)
  (check-eq 34 (arm-irq-line *arm11-0*) 1)
  (lle-write16 0 #x10147016 #x0000)
  (check-eq 35 (arm-irq-line *arm11-0*) 0)
  ;; Bank 2 bit 0 (SPI #x64): rising edge
  (lle-write16 0 #x10147024 #x0001)
  (lle-write16 0 #x10147026 #x0001)
  (gpio-set-input 2 0 1)
  (check-eq 36 (arm-irq-line *arm11-0*) 1)
  (lle-write16 0 #x10147026 #x0000)
  (check-eq 37 (arm-irq-line *arm11-0*) 0)
  nil)

(defun test-i2c-bus-irqs ()
  (lle-reset)
  (gic-enable-spi-core #x54 0)
  (gic-enable-spi-core #x55 0)
  (gic-enable-spi-core #x56 0)
  ;; Bus 0 (#x10161000, SPI #x54): bit 6 = 0 must NOT raise IRQ
  (lle-write8 0 #x10161000 #x20)
  (lle-write8 0 #x10161001 #x83) ; START + STOP, IRQ_EN = 0
  (check-eq 40 (arm-irq-line *arm11-0*) 0)
  ;; Bus 0 with bit 6 = 1 -> raises SPI #x54
  (lle-write8 0 #x10161000 #x20)
  (lle-write8 0 #x10161001 #xC3) ; ENABLE | IRQ_EN | START | STOP
  (check-eq 41 (arm-irq-line *arm11-0*) 1)
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 42 iar #x54)
    (lle-write32 0 #x17E00110 iar))
  (check-eq 43 (arm-irq-line *arm11-0*) 0)
  ;; Bus 1 (#x10144000, SPI #x55): MCU write address with IRQ_EN = 1 -> raises SPI #x55
  (lle-write8 0 #x10144000 (ash #x4A 1))
  (lle-write8 0 #x10144001 #xC3) ; ENABLE | IRQ_EN | START | STOP
  (check-eq 44 (arm-irq-line *arm11-0*) 1)
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 45 iar #x55)
    (lle-write32 0 #x17E00110 iar))
  (check-eq 46 (arm-irq-line *arm11-0*) 0)
  ;; Bus 2 (#x10148000, SPI #x56): C-Stick address with IRQ_EN = 1 -> raises SPI #x56
  (lle-write8 0 #x10148000 (ash #x2A 1))
  (lle-write8 0 #x10148001 #xC3)
  (check-eq 47 (arm-irq-line *arm11-0*) 1)
  (let ((iar (lle-read32 0 #x17E0010C)))
    (declare (type u32 iar))
    (check-eq 48 iar #x56)
    (lle-write32 0 #x17E00110 iar))
  (check-eq 49 (arm-irq-line *arm11-0*) 0)
  nil)

(defun main ()
  (setq *fail* 0)
  (test-firm-dualcpu-boot-and-pxi)
  (test-wfi-pending-irq-race)
  (test-gpio-irq-deassert)
  (test-i2c-bus-irqs)
  (say 0 "ctr_lle_firm_dualcpu_boot_i2c_gpio: " (udec *fail*) " failures")
  (if (= *fail* 0) 0 1))

(unless (= (main) 0)
  (error "ctr_lle_firm_dualcpu_boot_i2c_gpio failed"))

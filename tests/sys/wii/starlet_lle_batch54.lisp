;;;; starlet_lle_batch54.lisp - Wii LLE Batch 54: Starlet ARM926EJ-S SCTLR.V HIVECS
;;;; switching & exception vectors (SWI/UNDEF/PABT/DABT/IRQ/FIQ), Hollywood
;;;; SRNPROT/AHBPROT/AIPPROT/BOOT0 sticky-1 & MEM_DDR ready bits, HW_GPIOB
;;;; direction/edge-latch/W1C IRQ, and /dev/usb/oh0 + /dev/sdio/slot0 bounds.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

;; 1. Starlet ARM926EJ-S SCTLR.V HIVECS switching and exception vector/CPSR/SPSR/LR transitions.
;; UNVERIFIED against live Starlet ARM926EJ-S exception timing.
(gc-reset)
(starlet-reset)
(setf (arm-cpsr *starlet*) #x1F
      (arm-pc *starlet*) #x10002000
      (arm-npc *starlet*) #x10002004
      (arm-exc *starlet*) +exc-syscall+)
(arm-take-exception *starlet*)
(let* ((swi-pc   (arm-pc *starlet*))
       (swi-cpsr (arm-cpsr *starlet*))
       (swi-spsr (aref (arm-spsr *starlet*) (arm-bank-of swi-cpsr)))
       (swi-lr   (aref (arm-r *starlet*) 14))
       (eret-ok  (arm-exception-return *starlet*)))
  ;; Switch CP15 SCTLR.V (bit 13) -> 0 (low vectors at 00000000h)
  (arm-cp15-written *starlet* #x0100 0)
  (setf (arm-cpsr *starlet*) #x1F
        (arm-pc *starlet*) #x10003000
        (arm-npc *starlet*) #x10003004
        (arm-exc *starlet*) +exc-illegal+)
  (arm-take-exception *starlet*)
  (let ((und-pc   (arm-pc *starlet*))
        (und-cpsr (arm-cpsr *starlet*))
        (und-lr   (aref (arm-r *starlet*) 14)))
    (setf (arm-cpsr *starlet*) #x1F
          (arm-pc *starlet*) #x10004000
          (arm-exc *starlet*) +exc-breakpoint+)
    (arm-take-exception *starlet*)
    (let ((pabt-pc   (arm-pc *starlet*))
          (pabt-cpsr (arm-cpsr *starlet*)))
      (setf (arm-cpsr *starlet*) #x1F
            (arm-pc *starlet*) #x10005000
            (arm-exc *starlet*) +exc-alignment+)
      (arm-take-exception *starlet*)
      (let ((dabt-pc   (arm-pc *starlet*))
            (dabt-cpsr (arm-cpsr *starlet*)))
        (setf (arm-cpsr *starlet*) #x1F
              (arm-pc *starlet*) #x10006000
              (arm-irq-line *starlet*) 1
              (arm-fiq-line *starlet*) 0)
        (arm-take-interrupt *starlet*)
        (let ((irq-pc   (arm-pc *starlet*))
              (irq-cpsr (arm-cpsr *starlet*)))
          (setf (arm-cpsr *starlet*) #x1F
                (arm-pc *starlet*) #x10007000
                (arm-irq-line *starlet*) 0
                (arm-fiq-line *starlet*) 1)
          (arm-take-interrupt *starlet*)
          (let ((fiq-pc   (arm-pc *starlet*))
                (fiq-cpsr (arm-cpsr *starlet*)))
            ;; Restore SCTLR.V -> 1 (high vectors at FFFF0000h)
            (arm-cp15-written *starlet* #x0100 #x2000)
            (format t "exc-vec: swi ~X/~X/~X/~X/~D und ~X/~X/~X pabt ~X/~X dabt ~X/~X irq ~X/~X fiq ~X/~X hi ~X~%"
                    swi-pc swi-cpsr swi-spsr swi-lr eret-ok
                    und-pc und-cpsr und-lr
                    pabt-pc pabt-cpsr
                    dabt-pc dabt-cpsr
                    irq-pc irq-cpsr
                    fiq-pc fiq-cpsr
                    (arm-vbase *starlet*))))))))

;; 2. Hollywood SRNPROT/AHBPROT/AIPPROT/BOOT0 sticky-1 & MEM_DDR controller ready bits.
;; UNVERIFIED against live Hollywood hardware protection timing.
(gc-reset)
(starlet-reset)
(let ((def-srn (sys.gc::hw-read32 #x060))
      (def-ahb (sys.gc::hw-read32 #x064))
      (def-aip (sys.gc::hw-read32 #x070)))
  (sys.gc::hw-write32 #x18C #x1000)
  (sys.gc::hw-write32 #x18C 0)
  (let ((b0 (sys.gc::hw-read32 #x18C)))
    (starlet-sram-write32 #x00004 #x11223344)
    (starlet-sram-write32 #x10004 #x55667788)
    (let ((sram-lo (starlet-phys-read32 #xFFFF0004)))
      (starlet-mmio-write32 #x0D000060 0)
      (let ((srn0 (starlet-mmio-read32 #x0D800060))
            (sram-hi (starlet-phys-read32 #xFFFF0004)))
        (starlet-mmio-write32 #x0D000064 #x01234567)
        (starlet-mmio-write32 #x0D800070 #x89ABCDEF)
        (let ((ahb (starlet-mmio-read32 #x0D800064))
              (aip (starlet-mmio-read32 #x0D000070)))
          (starlet-mmio-write32 #x0D8B4220 0)
          (starlet-mmio-write32 #x0D8B4288 0)
          (starlet-mmio-write32 #x0D8B4004 #xA5A55A5A)
          (format t "hw-prot: def ~X/~X/~X b0 ~X sram ~X/~X prot ~X/~X/~X ddr ~X/~X/~X~%"
                  def-srn def-ahb def-aip b0 sram-lo sram-hi srn0 ahb aip
                  (starlet-mmio-read32 #x0D8B4220)
                  (starlet-mmio-read32 #x0D8B4288)
                  (starlet-mmio-read32 #x0D8B4004)))))))

;; 3. Hollywood HW_GPIOB direction masking, read-only IN, edge-latch, and W1C IRQ propagation.
;; UNVERIFIED against live Hollywood GPIO edge polarity.
(gc-reset)
(starlet-reset)
(sys.gc::hw-write32 #x0C4 #x0000000F)
(sys.gc::hw-write32 #x0C0 #x000000A5)
(sys.gc::hw-write32 #x0C8 #xFFFFFFFF)
(sys.gc::hw-gpiob-drive #xF0 #x30)
(let ((g-in (sys.gc::hw-read32 #x0C8)))
  (sys.gc::hw-write32 #x0CC #x00000030)
  (sys.gc::hw-write32 #x0D4 #x00000010)
  (sys.gc::hw-gpiob-drive #xF0 0)
  (sys.gc::hw-gpiob-drive #xF0 #x10)
  (let ((flag (sys.gc::hw-read32 #x0D0))
        (pirq (logand (sys.gc::hw-read32 #x030) sys.gc::+hw-irq-gpio+))
        (airq (logand (sys.gc::hw-read32 #x038) sys.gc::+hw-irq-gpio+)))
    (sys.gc::hw-write32 #x0D0 #x00000010)
    (format t "gpio: in ~X flag ~X irq ~X/~X clr ~X/~X/~X~%"
            g-in flag pirq airq
            (sys.gc::hw-read32 #x0D0)
            (logand (sys.gc::hw-read32 #x030) sys.gc::+hw-irq-gpio+)
            (logand (sys.gc::hw-read32 #x038) sys.gc::+hw-irq-gpio+))))

;; 4. /dev/usb/oh0 short wrapping buffer guard & /dev/sdio/slot0 host register bounds.
;; UNVERIFIED against live IOS USBv0/SDIO error codes.
(gc-reset)
(starlet-reset)
(let* ((buf #x10024000)
       (inb #x10024010)
       (bad-rhp (sys.gc::ios-usb-oh0-ioctl #x01 #xFFFFFFFF 2))
       (bad-dl  (sys.gc::ios-usb-oh0-ioctl #x00 #xFFFFFFFD 8))
       (bad-d   (sys.gc::ios-usb-oh0-ioctl #x02 #xFFFFFFFC 8)))
  (sys.gc::gc-write32 buf #xDEADBEEF)
  (let ((ok-rhp (sys.gc::ios-usb-oh0-ioctl #x01 buf 4))
        (rhp-v  (sys.gc::gc-read32 buf)))
    ;; SDIO WRITEHCREG with invalid width=3 and overflowing reg=254, width=4
    (sys.gc::gc-write32 inb 0)
    (sys.gc::gc-write32 (+ inb 12) 3)
    (sys.gc::gc-write32 (+ inb 16) 0)
    (let ((sd-w (sys.gc::ios-sdio-ioctl #x01 inb 20 0 0)))
      (sys.gc::gc-write32 inb 254)
      (sys.gc::gc-write32 (+ inb 12) 4)
      (let ((sd-o (sys.gc::ios-sdio-ioctl #x01 inb 20 0 0)))
        ;; SDIO READHCREG PRESENT_STATE (0x24, 4B) and CLOCK_CONTROL (0x2C, 2B)
        (sys.gc::gc-write32 inb #x24)
        (sys.gc::gc-write32 (+ inb 12) 4)
        (sys.gc::ios-sdio-ioctl #x02 inb 16 buf 4)
        (let ((ps (logand (sys.gc::gc-read32 buf) #x00010000)))
          (sys.gc::gc-write32 inb #x2C)
          (sys.gc::gc-write32 (+ inb 12) 2)
          (sys.gc::ios-sdio-ioctl #x02 inb 16 buf 4)
          (let ((clk (logand (sys.gc::gc-read32 buf) #x0002)))
            (format t "usb-sdio: oh0 ~X/~X/~X ok ~D/~X sdio ~X/~X ps ~X clk ~X~%"
                    bad-rhp bad-dl bad-d ok-rhp rhp-v sd-w sd-o ps clk)))))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)

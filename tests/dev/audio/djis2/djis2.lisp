;;;; djis2.lisp - tests for the DJI Sparrow 2 (djis2) CEVA-X DMA and core:audio device.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.audio.djis2)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun poke-ext32 (addr val)
  (mem-write 8 addr (logand val #xFF))
  (mem-write 8 (+ addr 1) (logand (ash val -8) #xFF))
  (mem-write 8 (+ addr 2) (logand (ash val -16) #xFF))
  (mem-write 8 (+ addr 3) (logand (ash val -24) #xFF)))

(defun peek-ext32 (addr)
  (logior (mem-read 8 addr)
          (ash (mem-read 8 (+ addr 1)) 8)
          (ash (mem-read 8 (+ addr 2)) 16)
          (ash (mem-read 8 (+ addr 3)) 24)))

(defun djis2-main ()
  (let ((d (make-djis2)))
    (djis2-reset d)
    (check "reset ID = 0x4500131F" (djis2-read32 d +djis2-reg-id+) +djis2-id-value+)
    (check "reset rate = 48000" (djis2-read32 d +djis2-reg-rate+) 48000)
    (check "reset master gain = 0x7FFF" (djis2-read32 d +djis2-reg-master-gain+) #x7FFF)
    (check "reset dev-irq = 0" (dev-irq d) 0)

    ;; Enable IRQ mask bits 0..3 (PDMA, DDMA, FRAME, TRAP3)
    (djis2-write32 d +djis2-reg-irq-mask+ #x0F)

    ;; Program DMA: ext #x10000 -> pmem #x100 (8 bytes)
    (poke-ext32 #x10000 #x3CA08760)
    (poke-ext32 #x10004 #x30073C1F)
    (djis2-write32 d +djis2-reg-pdma-ext+ #x10000)
    (djis2-write32 d +djis2-reg-pdma-int+ #x100)
    (djis2-write32 d +djis2-reg-pdma-ctrl+ #x1C000008)
    (check "PDMA copies bytes into pmem"
           (list (aref (djis2-pmem d) #x100) (aref (djis2-pmem d) #x107))
           '(#x60 #x30))
    (check "PDMA sets IRQ bit 0 and drives dev-irq"
           (list (djis2-read32 d +djis2-reg-irq-stat+) (dev-irq d))
           '(1 1))
    (djis2-write32 d +djis2-reg-irq-stat+ 1)
    (check "W1C clears IRQ bit 0 and dev-irq"
           (list (djis2-read32 d +djis2-reg-irq-stat+) (dev-irq d))
           '(0 0))

    ;; Data DMA: ext #x20000 -> dmem #x400 (8 bytes), then dmem #x400 -> ext #x20100
    (poke-ext32 #x20000 #x40002000)
    (poke-ext32 #x20004 #x60005000)
    (djis2-write32 d +djis2-reg-ddma-ext+ #x20000)
    (djis2-write32 d +djis2-reg-ddma-int+ #x400)
    (djis2-write32 d +djis2-reg-ddma-ctrl+ #x1C000008)
    (djis2-write32 d +djis2-reg-irq-stat+ 2)
    (djis2-write32 d +djis2-reg-ddma-ext+ #x20100)
    (djis2-write32 d +djis2-reg-ddma-int+ #x400)
    (djis2-write32 d +djis2-reg-ddma-ctrl+ #x5C000008)
    (check "DDMA ext->dmem->ext roundtrip"
           (list (peek-ext32 #x20100) (peek-ext32 #x20104))
           '(#x40002000 #x60005000))
    (djis2-write32 d +djis2-reg-irq-stat+ 2)

    ;; PCM channel 0 mix via core:audio aud-q15 / aud-sat16 (samples 8192, -16384 at full Q15 gain)
    (djis2-write32 d +djis2-reg-ctrl+ 1)
    (djis2-write32 d #x54 #x400)  ; ch0 base
    (djis2-write32 d #x58 2)      ; ch0 len = 2 samples
    (djis2-write32 d #x5C #x7FFF) ; ch0 gain = Q15 max
    (djis2-write32 d #x50 1)      ; ch0 enable, one-shot
    (let* ((s0 (djis2-tick d 1))
           (s1 (djis2-tick d 1)))
      (check "audio tick sample 0 & 1"
             (list s0 s1)
             (list (aud-sat16 (aud-q15 (aud-q15 8192 #x7FFF) #x7FFF))
                   (aud-sat16 (aud-q15 (aud-q15 #x4000 #x7FFF) #x7FFF)))))
    (check "one-shot ch0 stops and raises IRQ_FRAME (bit 2)"
           (list (logand (djis2-read32 d #x50) 1) (logand (djis2-read32 d +djis2-reg-irq-stat+) 4))
           '(0 4))

    ;; Unsupported register read triggers dev-refuse once
    (djis2-read32 d #x300)
    (check "unsupported reg refuses bit 0" (dev-refused d) 1))
  nil)

(djis2-main)

;;;; wii_hle_batch108.lisp - Wii HLE/MLE Batch 108: Broadway PI/VI/PE/CP/MI core peripheral & IRQ integration audit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii hardware.

(in-package :sys.gc)

(gc-reset)

;; 1. PI registers, Wii-mode MEM2 FIFO alignment mask (#x1FFFFFE0), INTMR & INTSR W1C
(let ((rst-sr  (gc-read32 #x0C003000))
      (rst-mr  (gc-read32 #x0C003004))
      (rst-rev (gc-read32 #x0C00302C))
      (rst-unk (gc-read32 #x0C003028))
      (rst-bus (gc-read32 #x0C003030)))
  (declare (type u32 rst-sr rst-mr rst-rev rst-unk rst-bus))
  (gc-write32 #x0C00300C #x10001025)
  (gc-write32 #x0C003010 #x10040FE7)
  (gc-write32 #x0C003014 #x1000203F)
  (gc-write32 #x0C003004 #x00000780)
  (gc-write32 #x0C003000 #x0001FFFF)
  (let ((fbase (gc-read32 #x0C00300C))
        (fend  (gc-read32 #x0C003010))
        (fwptr (gc-read32 #x0C003014))
        (mr    (gc-read32 #x0C003004))
        (sr    (gc-read32 #x0C003000))
        (pend  (if (pi-pending-p) 1 0)))
    (declare (type u32 fbase fend fwptr mr sr pend))
    (format t "pi-rst: sr ~8,'0X mr ~8,'0X rev ~8,'0X unk ~8,'0X bus ~8,'0X~%"
            rst-sr rst-mr rst-rev rst-unk rst-bus)
    (format t "pi-fifo: base ~8,'0X end ~8,'0X wptr ~8,'0X mr ~8,'0X sr ~8,'0X pend ~D~%"
            fbase fend fwptr mr sr pend)))

;; 2. VI registers (VTR/DCR/HBE/HBS/VCT/CLK), DI0..3 half-line latching & DCR.RST clear
(let ((rst-vtr (gc-read16 #x0C002000))
      (rst-dcr (gc-read16 #x0C002002))
      (rst-vct (gc-read16 #x0C00202C))
      (rst-clk (gc-read16 #x0C00206C)))
  (declare (type u16 rst-vtr rst-dcr rst-vct rst-clk))
  (gc-write16 #x0C002008 #x00A5)
  (gc-write16 #x0C00200A #x002B)
  (gc-write16 #x0C002030 #x1002)
  (gc-write16 #x0C002032 #x0064)
  (gc-write16 #x0C002034 #x0002)
  (gc-write16 #x0C002036 #x01F4)
  (gc-write16 #x0C002038 #x1003)
  (gc-write16 #x0C00203A #x000A)
  (gc-write16 #x0C00203C #x0004)
  (gc-write16 #x0C00203E #x000A)
  (vi-half-line-event)
  (let ((pi-hl1 (gc-read32 #x0C003000)))
    (declare (type u32 pi-hl1))
    (vi-half-line-event)
    (let ((di0-hi (gc-read16 #x0C002030))
          (pi-hl2 (gc-read32 #x0C003000)))
      (declare (type u16 di0-hi) (type u32 pi-hl2))
      (vi-half-line-event)
      (let ((di1-hi (gc-read16 #x0C002034)))
        (declare (type u16 di1-hi))
        ;; Clear DI0 IR_INT by direct write (not W1C)
        (gc-write16 #x0C002030 #x1002)
        (let ((di0-clr (gc-read16 #x0C002030))
              (pi-clr  (gc-read32 #x0C003000)))
          (declare (type u16 di0-clr) (type u32 pi-clr))
          ;; Advance to VCT=3 even half-line so DI2 fires, then reset via DCR.RST
          (vi-half-line-event)
          (let ((di2-hi (gc-read16 #x0C002038))
                (pi-hl4 (gc-read32 #x0C003000)))
            (declare (type u16 di2-hi) (type u32 pi-hl4))
            (gc-write16 #x0C002002 #x0003)
            (format t "vi-rst: vtr ~4,'0X dcr ~4,'0X vct ~4,'0X clk ~4,'0X hbe ~4,'0X hbs ~4,'0X~%"
                    rst-vtr rst-dcr rst-vct rst-clk
                    (gc-read16 #x0C002008) (gc-read16 #x0C00200A))
            (format t "vi-di: hl1 ~8,'0X di0 ~4,'0X/~8,'0X di1 ~4,'0X clr ~4,'0X/~8,'0X~%"
                    pi-hl1 di0-hi pi-hl2 di1-hi di0-clr pi-clr)
            (format t "vi-rst-irq: di2 ~4,'0X/~8,'0X dcr ~4,'0X di0 ~4,'0X di2 ~4,'0X pi ~8,'0X~%"
                    di2-hi pi-hl4 (gc-read16 #x0C002002)
                    (gc-read16 #x0C002030) (gc-read16 #x0C002038)
                    (gc-read32 #x0C003000))))))))

;; 3. PE TOKEN / FINISH interrupt latching, token readback & W1C -> PI_INTSR
(gc-write16 #x0C00100A #x0003)
(setf (isa.gx:fl-token *gx*) #xBEEF
      (isa.gx:fl-token-int *gx*) 1)
(gx-signals)
(let ((tok-val (gc-read16 #x0C00100E))
      (pe-tok  (gc-read16 #x0C00100A))
      (pi-tok  (gc-read32 #x0C003000)))
  (declare (type u16 tok-val pe-tok) (type u32 pi-tok))
  (setf (isa.gx:fl-finish *gx*) 1)
  (gx-signals)
  (let ((pe-both (gc-read16 #x0C00100A))
        (pi-both (gc-read32 #x0C003000)))
    (declare (type u16 pe-both) (type u32 pi-both))
    (gc-write16 #x0C00100A #x0007)
    (let ((pe-fin (gc-read16 #x0C00100A))
          (pi-fin (gc-read32 #x0C003000)))
      (declare (type u16 pe-fin) (type u32 pi-fin))
      (gc-write16 #x0C00100A #x000B)
      (format t "pe-irq: tok ~4,'0X pe ~4,'0X/~8,'0X both ~4,'0X/~8,'0X fin ~4,'0X/~8,'0X clr ~4,'0X/~8,'0X~%"
              tok-val pe-tok pi-tok pe-both pi-both pe-fin pi-fin
              (gc-read16 #x0C00100A) (gc-read32 #x0C003000)))))

;; 4. CP idle status & MI memory protection registers + IMR/ICR -> PI +INT-MI+
(let ((cp-sr (gc-read16 #x0C000000)))
  (declare (type u16 cp-sr))
  (gc-write16 #x0C004000 #x0100)
  (gc-write16 #x0C004002 #x01FF)
  (gc-write16 #x0C004004 #x0200)
  (gc-write16 #x0C004006 #x02FF)
  (gc-write16 #x0C004010 #x0003)
  (gc-write16 #x0C00401C #x0005)
  (mi-raise-irq #x0002)
  (let ((pi-msk (gc-read32 #x0C003000))
        (icr-m  (gc-read16 #x0C00401E)))
    (declare (type u32 pi-msk) (type u16 icr-m))
    (mi-raise-irq #x0004)
    (let ((pi-unm (gc-read32 #x0C003000))
          (icr-u  (gc-read16 #x0C00401E)))
      (declare (type u32 pi-unm) (type u16 icr-u))
      (gc-write16 #x0C00401E #x0004)
      (let ((pi-c1  (gc-read32 #x0C003000))
            (icr-c1 (gc-read16 #x0C00401E)))
        (declare (type u32 pi-c1) (type u16 icr-c1))
        (gc-write16 #x0C00401E #x0002)
        (format t "cp-mi: cpsr ~4,'0X p0 ~4,'0X:~4,'0X p1 ~4,'0X:~4,'0X pt ~4,'0X~%"
                cp-sr (gc-read16 #x0C004000) (gc-read16 #x0C004002)
                (gc-read16 #x0C004004) (gc-read16 #x0C004006) (gc-read16 #x0C004010))
        (format t "mi-irq: msk ~4,'0X/~8,'0X unm ~4,'0X/~8,'0X c1 ~4,'0X/~8,'0X c2 ~4,'0X/~8,'0X~%"
                icr-m pi-msk icr-u pi-unm icr-c1 pi-c1
                (gc-read16 #x0C00401E) (gc-read32 #x0C003000))))))

(format t "io-unknown: ~D~%" *io-unknown-count*)
(format t "hle-batch108: done~%")

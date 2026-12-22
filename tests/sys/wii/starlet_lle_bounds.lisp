;;;; starlet_lle_bounds.lisp - Starlet SRAM/boot0/phys wraparound guards, 16-bit unmapped count, and subword W1C IRQ safety.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live Hollywood subword bus behavior.

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; 1. u32 wraparound guards on SRAM/boot0/phys helpers (0xFFFFFFFC + 4 would wrap to 0).
(starlet-sram-write32 0 #x11223344)
(starlet-boot0-write32 0 #x55667788)
(starlet-sram-write32 #xFFFFFFFC #xDEADBEEF)
(starlet-boot0-write32 #xFFFFFFFC #xDEADBEEF)
(format t "wrap-sram: ok ~8,'0X hi ~8,'0X boot0 ~8,'0X~%"
        (starlet-sram-read32 0)
        (starlet-sram-read32 #xFFFFFFFC)
        (starlet-boot0-read8 0))

;; 2. 16-bit unmapped read/write increments *starlet-unmapped* by 1 (not 2).
(let ((u0 *starlet-unmapped*))
  (let ((r16 (starlet-phys-read16 #x02000000))
        (u1 *starlet-unmapped*))
    (starlet-phys-write16 #x02000000 #xABCD)
    (format t "unmapped16: r ~4,'0X dr ~D dw ~D~%"
            r16 (- u1 u0) (- *starlet-unmapped* u1))))

;; 3. 16-bit SRAM and boot0 reads/writes work directly without incrementing *starlet-unmapped*.
(let ((u0 *starlet-unmapped*))
  (starlet-phys-write16 #x0D400010 #xBEEF)
  (let ((s16 (starlet-phys-read16 #x0D400010))
        (b16 (starlet-phys-read16 #xFFFF0000)))
    (format t "sram-boot0-16: s ~4,'0X b ~4,'0X du ~D~%"
            s16 b16 (- *starlet-unmapped* u0))))

;; 4. Subword writes to W1C IRQ flag reg (#x0D800038) do not clear unrelated pending IRQ bytes.
(setq sys.gc::*hw-arm-irq-flag* #x00010002)
(starlet-phys-write8 #x0D800038 #x02)
(let ((after8 sys.gc::*hw-arm-irq-flag*))
  (setq sys.gc::*hw-arm-irq-flag* #x00020004)
  (starlet-phys-write16 #x0D800038 #x0004)
  (format t "w1c-subword: a8 ~8,'0X a16 ~8,'0X~%"
          after8 sys.gc::*hw-arm-irq-flag*))

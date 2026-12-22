;;;; wii_hle_batch19.lisp - Wii/GC Batch 19: VI HLW=0 effective width for HCT/DI, SDIO CLOCK_CONTROL overlap & wrap guard, SHA_FINAL hw-dma-read8, KD/SO u32 wrap guards.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii/GC hardware.

(in-package :sys.gc)

(gc-reset)

;; 1. VI HLW=0 uses effective HLW 429 in vi-read16 (#x2E) and vi-half-line-event DI matching.
(vi-write16 #x06 0)
(setq *vi-line-start* *now*)
(setq *now* (+ *now* (vi-ticks-per-half-line)))
(format t "vi-hlw0: ~D ~D~%" (vi-hlw-eff) (vi-read16 #x2E))
(setq *vi-half-line* 0)
(vi-write16 #x34 (logior #x1000 1))
(vi-write16 #x36 1)
(vi-half-line-event)
(format t "vi-hlw0-di1: ~D~%" (if (logbitp 15 (vi-reg #x34)) 1 0))

;; 2. SDIO CLOCK_CONTROL (+0x2C) bit 1 set on overlapping 2- and 4-byte reads.
(ios-sdio-reset)
(format t "sdio-clk-overlap: ~8,'0X ~8,'0X ~8,'0X~%"
        (sdio-hcreg-read #x2C 2)
        (sdio-hcreg-read #x2A 4)
        (sdio-hcreg-read #x29 4))

;; 3. SDIO WRITEHCREG/READHCREG reject u32-wrapping input structs.
(format t "sdio-wrap: ~8,'0X ~8,'0X~%"
        (ios-sdio-ioctl #x01 #xFFFFFFF8 20 0 0)
        (ios-sdio-ioctl #x02 #xFFFFFFF8 16 #x1000 4))

;; 4. SHA_FINAL remainder path reads via hw-dma-read8 (matches SHA-1("abc")).
(let ((vec #x10000)
      (in-buf #x10100)
      (ctx-buf #x10200)
      (dig-buf #x10300))
  (gc-write8 in-buf #x61)
  (gc-write8 (+ in-buf 1) #x62)
  (gc-write8 (+ in-buf 2) #x63)
  (gc-write32 vec in-buf)
  (gc-write32 (+ vec 4) 3)
  (gc-write32 (+ vec 8) ctx-buf)
  (gc-write32 (+ vec 12) 28)
  (gc-write32 (+ vec 16) dig-buf)
  (gc-write32 (+ vec 20) 20)
  (let ((r0 (ios-sha-ioctlv #x00 1 2 vec))
        (r1 (ios-sha-ioctlv #x02 1 2 vec)))
    (format t "sha-final: ~D ~D ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
            r0 r1
            (gc-read32 dig-buf)
            (gc-read32 (+ dig-buf 4))
            (gc-read32 (+ dig-buf 8))
            (gc-read32 (+ dig-buf 12))
            (gc-read32 (+ dig-buf 16)))))

;; 5. KD time and SO_SOCKET reject u32-wrapping buffer spans.
(format t "net-wrap: ~8,'0X ~8,'0X ~8,'0X ~8,'0X ~8,'0X~%"
        (ios-kd-time-ioctl #x14 0 0 #xFFFFFFF8 12)
        (ios-kd-time-ioctl #x15 0 0 #xFFFFFFF8 12)
        (ios-kd-time-ioctl #x18 #xFFFFFFFC 8 0 0)
        (ios-kd-time-ioctl #x19 0 0 #xFFFFFFFC 8)
        (so-dispatch #x0E #xFFFFFFF8 12 0 0))

(format t "hle-batch19: done~%")

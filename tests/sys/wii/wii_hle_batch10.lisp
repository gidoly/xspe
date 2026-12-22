;;;; wii_hle_batch10.lisp - Wii HLE batch 10: VI per-field POFF & HCT underflow guard, bus span wraparound safety, GX FIFO/WGP mapped-RAM bounds.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii titles.

(in-package :sys.gc)

(gc-reset)
(ref-hid-reset)
;; Clear initial PI causes
(gc-write32 #x0C003000 #xFFFFFFFF)

;; 1. VI vi-xfb-address uses each field's own POFF bit (bit 28)
(gc-write32 #x0C00201C #x10001000) ; TFBL: POFF=1, FBB=#x001000 -> #x00020000
(gc-write32 #x0C002024 #x00001000) ; BFBL: POFF=0, FBB=#x001000 -> #x00001000
(let ((t1 (vi-xfb-address 0))
      (b1 (vi-xfb-address 1)))
  (gc-write32 #x0C00201C #x00002000) ; TFBL: POFF=0, FBB=#x002000 -> #x00002000
  (gc-write32 #x0C002024 #x10002000) ; BFBL: POFF=1, FBB=#x002000 -> #x00040000
  (format t "vi-poff: t1 ~8,'0X b1 ~8,'0X t2 ~8,'0X b2 ~8,'0X~%"
          t1 b1 (vi-xfb-address 0) (vi-xfb-address 1)))

;; 2. VI HCT read (#x0C00202E) does not underflow when *now* < *vi-line-start*
(setq *now* 100 *vi-line-start* 500)
(format t "vi-hct-underflow: ~D~%" (gc-read16 #x0C00202E))

;; 3. bus.lisp mem1-p / mem2-p / lc-p wraparound-safe bounds
(format t "bus-span: m1 ~A/~A/~A m2 ~A/~A/~A lc ~A/~A/~A~%"
        (mem1-p #xFFFFFFFE 32) (mem1-p #x017FFFFC 32) (mem1-p #x017FFFFD 32)
        (mem2-p #xFFFFFFFE 32) (mem2-p #x13FFFFFC 32) (mem2-p #x13FFFFFD 32)
        (lc-p #xFFFFFFFE 32) (lc-p #xE0003FFC 32) (lc-p #xE0003FFD 32))

;; 4. gx-ram-span-ok u32 wraparound, MEM1/MEM2 boundary, gap, and zero-length checks
(format t "gx-span: wrap ~A/~A m1 ~A/~A m2 ~A/~A gap ~A zero ~A~%"
        (gx-ram-span-ok #xFFFFFFE0 #x40)
        (gx-ram-span-ok #xFFFFFFE0 #x20)
        (gx-ram-span-ok #x017FFFE0 #x40)
        (gx-ram-span-ok #x017FFFE0 #x20)
        (gx-ram-span-ok #x13FFFFE0 #x40)
        (gx-ram-span-ok #x13FFFFE0 #x20)
        (gx-ram-span-ok #x02000000 #x20)
        (gx-ram-span-ok #x00001000 0))

;; 5. cp-fifo-drain skips unmapped FIFO ring span without faulting *gc-unmapped*
(cp-set-reg32 16 #x02000000) ; CP_FIFO_BASE (gap)
(cp-set-reg32 18 #x02000020) ; CP_FIFO_END
(cp-set-reg32 28 #x02000000) ; CP_FIFO_RPTR
(cp-set-reg32 26 #x02000020) ; CP_FIFO_WPTR
(gc-write16 #x0C000002 #x0001) ; CP_CR: GPReadEnable=1, GPLinkEnable=0
(format t "cp-oob: rptr ~8,'0X unmapped ~D~%" (cp-reg32 28) *gc-unmapped*)

;; 6. gx-fifo-write (non-linked) skips unmapped 32-byte flush while advancing PI_FIFO_WPTR
(gc-write16 #x0C000002 #x0000) ; disable GPReadEnable / GPLinkEnable
(gc-write32 #x0C00300C #x02000000) ; PI_FIFO_BASE (gap)
(gc-write32 #x0C003010 #x02000040) ; PI_FIFO_END
(gc-write32 #x0C003014 #x02000000) ; PI_FIFO_WPTR
(dotimes (i 8) (gc-write32 #x0C008000 #x61000000))
(format t "wgp-oob: wptr ~8,'0X count ~D unmapped ~D~%"
        (gc-read32 #x0C003014) *wgp-count* *gc-unmapped*)

(format t "hle-batch10: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)

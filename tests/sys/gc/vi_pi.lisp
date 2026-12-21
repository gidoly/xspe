;;;; vi_pi.lisp - GameCube VI display interrupts, beam counters, clock scaling, XFB POFF, and PI INTSR/INTMR/FIFO masks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED against live games.

(in-package :sys.gc)

(gc-reset)

;; VI_CLOCK 54 MHz (bit 0 = 1) vs 27 MHz (bit 0 = 0): exact 2x factor
(let ((t54 (vi-ticks-per-half-line))
      (t27 (progn (gc-write16 #x0C00206C 0) (vi-ticks-per-half-line))))
  (gc-write16 #x0C00206C 1)
  (format t "vi-clk: 54=~D 27=~D x~D~%" t54 t27 (floor t27 t54))

  ;; Configure DI2 (VCT=2, HCT=1 -> hl=2) and DI3 (VCT=2, HCT=430 -> hl=3), both with IR_MASK
  (gc-write16 #x0C002038 (logior #x1000 2))
  (gc-write16 #x0C00203A 1)
  (gc-write16 #x0C00203C (logior #x1000 2))
  (gc-write16 #x0C00203E 430)

  ;; Clear initial +int-vi+ if set
  (gc-write32 #x0C003000 +int-vi+)
  (format t "vi-init: vct=~D hct=~D vi=~D~%"
          (gc-read16 #x0C00202C) (gc-read16 #x0C00202E)
          (if (/= (logand *pi-cause* +int-vi+) 0) 1 0))

  ;; Step hl=0 -> hl=1 (line 1, second half)
  (incf *now* t54)
  (run-events)
  (format t "hl1: vct=~D hct=~D di2=~4,'0X di3=~4,'0X vi=~D~%"
          (gc-read16 #x0C00202C) (gc-read16 #x0C00202E)
          (gc-read16 #x0C002038) (gc-read16 #x0C00203C)
          (if (/= (logand *pi-cause* +int-vi+) 0) 1 0))

  ;; Step hl=1 -> hl=2 (line 2, first half): DI2 fires
  (incf *now* t54)
  (run-events)
  (format t "hl2: vct=~D hct=~D di2=~4,'0X di3=~4,'0X vi=~D~%"
          (gc-read16 #x0C00202C) (gc-read16 #x0C00202E)
          (gc-read16 #x0C002038) (gc-read16 #x0C00203C)
          (if (/= (logand *pi-cause* +int-vi+) 0) 1 0))

  ;; Clear DI2 IR_INT (keep IR_MASK, VCT=2): lowers +int-vi+
  (gc-write16 #x0C002038 (logior #x1000 2))
  (format t "di2-clr: di2=~4,'0X vi=~D~%"
          (gc-read16 #x0C002038)
          (if (/= (logand *pi-cause* +int-vi+) 0) 1 0))

  ;; Step hl=2 -> hl=3 (line 2, second half): DI3 fires
  (incf *now* t54)
  (run-events)
  (format t "hl3: vct=~D hct=~D di2=~4,'0X di3=~4,'0X vi=~D~%"
          (gc-read16 #x0C00202C) (gc-read16 #x0C00202E)
          (gc-read16 #x0C002038) (gc-read16 #x0C00203C)
          (if (/= (logand *pi-cause* +int-vi+) 0) 1 0)))

;; DCR.RST clears DI0..DI3, self-clears bit 1, lowers +int-vi+
(gc-write16 #x0C002002 #x0003)
(let ((di-sum 0))
  (dotimes (i 8) (incf di-sum (gc-read16 (+ #x0C002030 (* 2 i)))))
  (format t "dcr-rst: dcr=~4,'0X di-sum=~D vi=~D~%"
          (gc-read16 #x0C002002) di-sum
          (if (/= (logand *pi-cause* +int-vi+) 0) 1 0)))

;; vi-xfb-address POFF (bit 28 of TFBL shifts FBB left by 5)
(gc-write32 #x0C00201C #x00001234)
(let ((p0 (vi-xfb-address 0)))
  (gc-write32 #x0C00201C #x10001234)
  (gc-write32 #x0C002024 #x00002000)
  (format t "xfb: poff0=~8,'0X poff1-top=~8,'0X poff1-bot=~8,'0X~%"
          p0 (vi-xfb-address 0) (vi-xfb-address 1)))

;; PI revision, INTSR W1C preserving +rsw-up+ (bit 16), INTMR gating pi-pending-p
(format t "pi-rev: ~8,'0X~%" (gc-read32 #x0C00302C))
(pi-set +int-si+ 1)
(gc-write32 #x0C003004 0)
(let ((p-off (if (pi-pending-p) 1 0)))
  (gc-write32 #x0C003004 +rsw-up+)
  (let ((p-rsw (if (pi-pending-p) 1 0)))
    (gc-write32 #x0C003004 +int-si+)
    (let ((p-on (if (pi-pending-p) 1 0))
          (sr-pre (gc-read32 #x0C003000)))
      (gc-write32 #x0C003000 #xFFFFFFFF)
      (format t "pi-irq: pre=~8,'0X off=~D rsw=~D on=~D post=~8,'0X pend=~D~%"
              sr-pre p-off p-rsw p-on (gc-read32 #x0C003000)
              (if (pi-pending-p) 1 0)))))

;; PI FIFO base/end/wptr 32-byte alignment and GC physical width mask (#x03FFFFE0)
(gc-write32 #x0C00300C #x1FFFFFFF)
(gc-write32 #x0C003010 #x1FFFFFFF)
(gc-write32 #x0C003014 #x1FFFFFFF)
(format t "pi-fifo: ~8,'0X ~8,'0X ~8,'0X~%"
        (gc-read32 #x0C00300C) (gc-read32 #x0C003010) (gc-read32 #x0C003014))

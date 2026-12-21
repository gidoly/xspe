;;;; gx_mem2_fifo.lisp - Wii GX MEM2 access, VI BFBL POFF decode, decoupled GP FIFO drain, and Hollywood IPC IY1/IY2 level check.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gc)

(gc-reset)

;; 1. isa.gx reads/writes Wii MEM2 (10000000h+) without logging +gap-memory+, and host-pages tracking stays in bounds
(isa.gx:gx-write8 *gx* #x10010000 #xA5)
(isa.gx:gx-write8 *gx* #x10010001 #x5A)
(isa.gx:gx-host-pages-mark *gx* #x10010000 64 1)
(let ((pg1 (aref (isa.gx:fl-host-pages *gx*) (+ 6144 (ash #x10000 -12)))))
  (isa.gx:gx-host-pages-mark *gx* #x10010000 64 0)
  (let ((pg0 (aref (isa.gx:fl-host-pages *gx*) (+ 6144 (ash #x10000 -12)))))
    (format t "gx-mem2: r0=~2,'0X r1=~2,'0X mem=~4,'0X gap=~D pg=~D/~D~%"
            (isa.gx:gx-read8 *gx* #x10010000)
            (isa.gx:gx-read8 *gx* #x10010001)
            (gc-read16 #x10010000)
            (isa.gx:gx-gap-count *gx* isa.gx:+gap-memory+)
            pg1 pg0)))

;; 2. vi-xfb-address uses TFBL POFF (bit 28) for both TFBL and BFBL (MEM2 XFBs shift by 5)
(gc-write16 #x0C00201C #x1080)
(gc-write16 #x0C00201E #x0000)
(gc-write16 #x0C002024 #x0080)
(gc-write16 #x0C002026 #x8000)
(let ((t1 (vi-xfb-address 0))
      (b1 (vi-xfb-address 1)))
  (gc-write16 #x0C00201C #x0010)
  (gc-write16 #x0C00201E #x0000)
  (gc-write16 #x0C002024 #x0010)
  (gc-write16 #x0C002026 #x0500)
  (format t "vi-poff: a=~8,'0X/~8,'0X b=~8,'0X/~8,'0X~%"
          t1 b1 (vi-xfb-address 0) (vi-xfb-address 1)))

;; 3. Decoupled GP FIFO (GPLinkEnable=0) buffers 32-byte WGP bursts to RAM and drains when GPReadEnable=1 + RW_DIST > 0
(gc-write32 #x0C00300C #x10020000)
(gc-write32 #x0C003010 #x10020020)
(gc-write32 #x0C003014 #x10020000)
(gc-write16 #x0C000002 #x0000)
(gc-write16 #x0C000020 #x0000)
(gc-write16 #x0C000022 #x1002)
(gc-write16 #x0C000024 #x0020)
(gc-write16 #x0C000026 #x1002)
(gc-write16 #x0C000038 #x0000)
(gc-write16 #x0C00003A #x1002)
(gc-write16 #x0C000034 #x0000)
(gc-write16 #x0C000036 #x1002)
(gc-write16 #x0C000030 #x0000)
(gc-write16 #x0C000032 #x0000)

;; Burst 1: BP 47h token #x1357 + 27 NOPs -> written to RAM at 10020000h, not yet executed
(gc-write8 #x0C008000 #x61)
(gc-write32 #x0C008000 #x47001357)
(dotimes (i 27) (gc-write8 #x0C008000 0))
(let ((pi-wp1 (gc-read32 #x0C003014))
      (ram-w0 (gc-read32 #x10020000))
      (tok0 (gc-read16 #x0C00100E)))
  ;; Enable GPReadEnable=1 with CP_FIFO_RW_DIST=32 -> drains burst 1
  (gc-write16 #x0C000034 #x0020)
  (gc-write16 #x0C000036 #x1002)
  (gc-write16 #x0C000030 #x0020)
  (gc-write16 #x0C000032 #x0000)
  (gc-write16 #x0C000002 #x0001)
  (let ((tok1 (gc-read16 #x0C00100E))
        (rp1 (logior (ash (gc-read16 #x0C00003A) 16) (gc-read16 #x0C000038)))
        (d1 (logior (ash (gc-read16 #x0C000032) 16) (gc-read16 #x0C000030))))
    ;; Burst 2: BP 47h token #x2468 + 27 NOPs -> wraps PI_FIFO_WPTR to 10020000h | bit 29 (30020000h)
    (gc-write8 #x0C008000 #x61)
    (gc-write32 #x0C008000 #x47002468)
    (dotimes (i 27) (gc-write8 #x0C008000 0))
    (let ((pi-wp2 (gc-read32 #x0C003014)))
      ;; Update CP_FIFO_WPTR (LO then HI) to wrapped address without writing RW_DIST -> drains burst 2
      (gc-write16 #x0C000034 #x0000)
      (gc-write16 #x0C000036 #x1002)
      (format t "fifo-decoupled: pre=~8,'0X/~8,'0X/~4,'0X drain1=~4,'0X/~8,'0X/~8,'0X wrap=~8,'0X drain2=~4,'0X/~8,'0X/~8,'0X~%"
              pi-wp1 ram-w0 tok0
              tok1 rp1 d1
              pi-wp2
              (gc-read16 #x0C00100E)
              (logior (ash (gc-read16 #x0C00003A) 16) (gc-read16 #x0C000038))
              (logior (ash (gc-read16 #x0C000032) 16) (gc-read16 #x0C000030))))))

;; 4. Hollywood IPC setting IY1/IY2 while Y1/Y2 is already latched asserts +hw-irq-ipc+
(gc-write32 #x0C003000 #xFFFFFFFF)
(gc-write32 #x0D000030 #xFFFFFFFF)
(gc-write32 #x0D000034 +hw-irq-ipc+)
(gc-write32 #x10004000 0)
(gc-write32 #x0D000000 #x10004000)
(gc-write32 #x0D000004 #x01)
(let ((c0 (gc-read32 #x0D000004))
      (f0 (gc-read32 #x0D000030))
      (a0 (ldb (byte 1 14) (gc-read32 #x0C003000))))
  (gc-write32 #x0D000004 #x10)
  (let ((f1 (gc-read32 #x0D000030))
        (a1 (ldb (byte 1 14) (gc-read32 #x0C003000))))
    (gc-write32 #x0D000004 #x04)
    (gc-write32 #x0D000030 +hw-irq-ipc+)
    (let ((f2 (gc-read32 #x0D000030))
          (a2 (ldb (byte 1 14) (gc-read32 #x0C003000))))
      (gc-write32 #x0D000004 #x20)
      (format t "hw-ipc-lvl: pre=~2,'0X/~8,'0X/~D iy1=~8,'0X/~D mid=~8,'0X/~D iy2=~8,'0X/~D~%"
              c0 f0 a0 f1 a1 f2 a2
              (gc-read32 #x0D000030)
              (ldb (byte 1 14) (gc-read32 #x0C003000))))))

(format t "err: unmapped=~D unknown=~D~%" *gc-unmapped* *io-unknown-count*)

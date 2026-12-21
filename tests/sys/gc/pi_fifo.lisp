;;;; pi_fifo.lisp - shared GameCube/Wii PI (0C003000h) defaults, INTSR W1C, INTMR gating, FIFO mask, reset, and misc regs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED against live games.

(in-package :sys.gc)

(defun pi-pend-bit ()
  (if (pi-pending-p) 1 0))

(gc-reset)
(pi-reset) ; re-apply pure PI defaults after vi-reset clears +int-vi+

;; 1. Reset defaults
(format t "pi-rst: sr=~8,'0X mr=~8,'0X fifo=~8,'0X/~8,'0X/~8,'0X ec=~8,'0X ea=~8,'0X rc=~8,'0X unk=~8,'0X rev=~8,'0X bus=~8,'0X pend=~D~%"
        (gc-read32 #x0C003000)
        (gc-read32 #x0C003004)
        (gc-read32 #x0C00300C)
        (gc-read32 #x0C003010)
        (gc-read32 #x0C003014)
        (gc-read32 #x0C00301C)
        (gc-read32 #x0C003020)
        (gc-read32 #x0C003024)
        (gc-read32 #x0C003028)
        (gc-read32 #x0C00302C)
        (gc-read32 #x0C003030)
        (pi-pend-bit))

;; 2. PI_INTSR W1C keeps +rsw-up+ sticky-1; PI_INTMR gating ignores bit 16 (+rsw-up+)
(gc-write32 #x0C003004 +rsw-up+)
(let ((p-rsw-only (pi-pend-bit)))
  (gc-write32 #x0C003004 (logior +int-vi+ +int-di+))
  (let ((p-vi (pi-pend-bit)))
    (pi-set +int-di+ 1)
    (pi-set +int-si+ 1)
    (let ((sr-set (gc-read32 #x0C003000))
          (p-set (pi-pend-bit)))
      (gc-write32 #x0C003000 +int-vi+)
      (let ((sr-no-vi (gc-read32 #x0C003000))
            (p-di (pi-pend-bit)))
        (gc-write32 #x0C003000 +int-di+)
        (let ((sr-si (gc-read32 #x0C003000))
              (p-si-masked (pi-pend-bit)))
          (gc-write32 #x0C003000 #xFFFFFFFF)
          (let ((sr-clr (gc-read32 #x0C003000)))
            (format t "pi-irq: rsw=~D vi=~D set=~8,'0X/~D nov=~8,'0X/~D nodi=~8,'0X/~D clr=~8,'0X/~D~%"
                    p-rsw-only p-vi sr-set p-set sr-no-vi p-di sr-si p-si-masked sr-clr (pi-pend-bit))))))))

;; 3. PI_FIFO_BASE / END / WPTR: 32-byte alignment and GC (03FFFFE0) vs Wii (1FFFFFE0) address mask
(gc-write32 #x0C00300C #xFFFFFFFF)
(gc-write32 #x0C003010 #xFFFFFFFF)
(gc-write32 #x0C003014 #xFFFFFFFF)
(let ((b-max (gc-read32 #x0C00300C))
      (e-max (gc-read32 #x0C003010))
      (w-max (gc-read32 #x0C003014)))
  (gc-write32 #x0C00300C #x0012345F)
  (gc-write32 #x0C003010 #x0023457F)
  (gc-write32 #x0C003014 #x00123493)
  (format t "pi-fifo: max=~8,'0X/~8,'0X/~8,'0X align=~8,'0X/~8,'0X/~8,'0X~%"
          b-max e-max w-max
          (gc-read32 #x0C00300C)
          (gc-read32 #x0C003010)
          (gc-read32 #x0C003014)))

;; 4. PI_FIFO_RESET (bit 0 -> gx-fifo-reset), PI_ERROR_CAUSE (3-bit mask), PI_RESET_CODE, PI_UNKNOWN, PI_FLIPPER_REV (RO write ignored), PI_BUS_STRENGTH
(gc-write32 #x0C003018 0)
(gc-write32 #x0C003018 1)
(gc-write32 #x0C00301C #xFFFFFFFF)
(gc-write32 #x0C003024 #x12345678)
(gc-write32 #x0C003028 #xCAFEBABE)
(gc-write32 #x0C00302C 0)
(gc-write32 #x0C003030 #x0FEDCBA9)
(format t "pi-misc: ec=~8,'0X rc=~8,'0X unk=~8,'0X rev=~8,'0X bus=~8,'0X~%"
        (gc-read32 #x0C00301C)
        (gc-read32 #x0C003024)
        (gc-read32 #x0C003028)
        (gc-read32 #x0C00302C)
        (gc-read32 #x0C003030))

;; 5. pi-reset restores defaults
(pi-reset)
(format t "pi-re: sr=~8,'0X mr=~8,'0X fifo=~8,'0X/~8,'0X/~8,'0X ec=~8,'0X ea=~8,'0X rc=~8,'0X unk=~8,'0X rev=~8,'0X bus=~8,'0X pend=~D~%"
        (gc-read32 #x0C003000)
        (gc-read32 #x0C003004)
        (gc-read32 #x0C00300C)
        (gc-read32 #x0C003010)
        (gc-read32 #x0C003014)
        (gc-read32 #x0C00301C)
        (gc-read32 #x0C003020)
        (gc-read32 #x0C003024)
        (gc-read32 #x0C003028)
        (gc-read32 #x0C00302C)
        (gc-read32 #x0C003030)
        (pi-pend-bit))

;; 6. Verify no unmapped or unknown I/O accesses
(format t "err: unmapped=~D unknown=~D~%" *gc-unmapped* *io-unknown-count*)

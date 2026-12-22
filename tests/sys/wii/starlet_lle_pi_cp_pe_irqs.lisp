;;;; starlet_lle_pi_cp_pe_irqs.lisp - Wii LLE Slice 20: PI (0C003000h), CP (0C000000h), and PE (0C001000h) IRQ bringup.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(defun pi-bit (mask)
  (if (/= (logand sys.gc::*pi-cause* mask) 0) 1 0))

(defun cp-rd32 (lo)
  (logior (ash (sys.gc::gc-read16 (+ lo 2)) 16) (sys.gc::gc-read16 lo)))

(sys.gc::gc-reset)
(starlet-reset)
;; Clear initial PI causes; +rsw-up+ (bit 16) stays asserted.
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)

;; 1. PI revision, FIFO base/end/wptr alignment & Wii width mask (#x1FFFFFE0).
(let ((rev (sys.gc::gc-read32 #x0C00302C)))
  (sys.gc::gc-write32 #x0C00300C #x1FFFFFFF)
  (sys.gc::gc-write32 #x0C003010 #x1FFFFFFF)
  (sys.gc::gc-write32 #x0C003014 #x1FFFFFFF)
  (format t "pi-fifo: rev ~8,'0X base ~8,'0X end ~8,'0X wp ~8,'0X~%"
          rev
          (sys.gc::gc-read32 #x0C00300C)
          (sys.gc::gc-read32 #x0C003010)
          (sys.gc::gc-read32 #x0C003014)))

;; 2. CP FIFO in MEM2 (10008000h..100080E0h): hi/lo watermark retention, breakpoint stop & IRQ (+int-cp+).
(dotimes (i 64)
  (sys.gc::gc-write32 (+ #x10008000 (ash i 2)) 0)) ; NOP stream
(sys.gc::gc-write16 #x0C000020 #x8000) (sys.gc::gc-write16 #x0C000022 #x1000) ; BASE
(sys.gc::gc-write16 #x0C000024 #x80E0) (sys.gc::gc-write16 #x0C000026 #x1000) ; END
(sys.gc::gc-write16 #x0C000028 #x0080) (sys.gc::gc-write16 #x0C00002A #x0000) ; HIWATER
(sys.gc::gc-write16 #x0C00002C #x0020) (sys.gc::gc-write16 #x0C00002E #x0000) ; LOWATER
(sys.gc::gc-write16 #x0C000030 #x0080) (sys.gc::gc-write16 #x0C000032 #x0000) ; RW_DIST
(sys.gc::gc-write16 #x0C000034 #x8080) (sys.gc::gc-write16 #x0C000036 #x1000) ; WRITE_PTR
(sys.gc::gc-write16 #x0C000038 #x8000) (sys.gc::gc-write16 #x0C00003A #x1000) ; READ_PTR
(sys.gc::gc-write16 #x0C00003C #x8040) (sys.gc::gc-write16 #x0C00003E #x1000) ; BP
(format t "cp-wm: hi ~4,'0X lo ~4,'0X bp ~8,'0X~%"
        (cp-rd32 #x0C000028) (cp-rd32 #x0C00002C) (cp-rd32 #x0C00003C))

;; Enable GPReadEnable | GPBPEnable | BPIntEnable (0023h) -> drains to BP, sets BPInt, raises +int-cp+.
(sys.gc::gc-write16 #x0C000002 #x0023)
(let ((sr-bp (sys.gc::gc-read16 #x0C000000))
      (rp-bp (cp-rd32 #x0C000038))
      (dist-bp (cp-rd32 #x0C000030))
      (cp-bp (pi-bit sys.gc::+int-cp+)))
  ;; PI INTMR gating on +int-cp+ (0 vs +rsw-up+ vs +int-cp+).
  (sys.gc::gc-write32 #x0C003004 0)
  (let ((p0 (if (sys.gc::pi-pending-p) 1 0)))
    (sys.gc::gc-write32 #x0C003004 sys.gc::+rsw-up+)
    (let ((p-rsw (if (sys.gc::pi-pending-p) 1 0)))
      (sys.gc::gc-write32 #x0C003004 sys.gc::+int-cp+)
      (let ((p-on (if (sys.gc::pi-pending-p) 1 0)))
        ;; Disable GPBPEnable (0021h) -> clears BPInt, drops +int-cp+, drains remaining 40h bytes.
        (sys.gc::gc-write16 #x0C000002 #x0021)
        (format t "cp-bp: sr ~4,'0X/~4,'0X rp ~8,'0X/~8,'0X dist ~X/~X pi ~D/~D mask ~D/~D/~D~%"
                sr-bp (sys.gc::gc-read16 #x0C000000)
                rp-bp (cp-rd32 #x0C000038)
                dist-bp (cp-rd32 #x0C000030)
                cp-bp (pi-bit sys.gc::+int-cp+)
                p0 p-rsw p-on)))))

;; 3. CP overflow/underflow IRQs and CP_CLEAR.
(sys.gc::cp-set-status #x0003)
(sys.gc::gc-write16 #x0C000002 #x000C) ; OvfIntEn | UdfIntEn
(let ((cp-set (pi-bit sys.gc::+int-cp+)))
  (sys.gc::gc-write16 #x0C000004 #x0001) ; clear overflow
  (let ((sr0 (sys.gc::gc-read16 #x0C000000))
        (cp0 (pi-bit sys.gc::+int-cp+)))
    (sys.gc::gc-write16 #x0C000004 #x0002) ; clear underflow
    (format t "cp-ovf: set ~D clr0 ~4,'0X/~D clr1 ~4,'0X/~D~%"
            cp-set sr0 cp0 (sys.gc::gc-read16 #x0C000000) (pi-bit sys.gc::+int-cp+))))

;; 4. PE TOKEN/FINISH IRQs (+int-pe-token+ / +int-pe-finish+) via GX WGP (0C008000h) & W1C ack.
(sys.gc::gc-write16 #x0C00100A #x0003) ; enable TOKEN and FINISH IRQs
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write8 #x0C008000 #x61)
(sys.gc::gc-write32 #x0C008000 #x48005678) ; BP 48h TokenInt = 5678h
(let ((tok-val (sys.gc::gc-read16 #x0C00100E))
      (pe-tok (sys.gc::gc-read16 #x0C00100A))
      (t-on (pi-bit sys.gc::+int-pe-token+))
      (f-off (pi-bit sys.gc::+int-pe-finish+)))
  (sys.gc::gc-write16 #x0C00100A #x0007) ; W1C TOKEN_STATUS
  (let ((pe-tclr (sys.gc::gc-read16 #x0C00100A))
        (t-clr (pi-bit sys.gc::+int-pe-token+)))
    (sys.gc::gc-write8 #x0C008000 #x61)
    (sys.gc::gc-write32 #x0C008000 #x45000002) ; BP 45h DrawDone
    (let ((pe-fin (sys.gc::gc-read16 #x0C00100A))
          (f-on (pi-bit sys.gc::+int-pe-finish+)))
      (sys.gc::gc-write16 #x0C00100A #x000B) ; W1C FINISH_STATUS
      (format t "pe-irq: tok ~4,'0X pe ~4,'0X/~4,'0X/~4,'0X/~4,'0X t ~D/~D f ~D/~D/~D~%"
              tok-val pe-tok pe-tclr pe-fin (sys.gc::gc-read16 #x0C00100A)
              t-on t-clr f-off f-on (pi-bit sys.gc::+int-pe-finish+)))))

;; 5. Verify +rsw-up+ persists after PI_INTSR W1C clear.
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(format t "pi-post: sr ~8,'0X pend ~D~%"
        (sys.gc::gc-read32 #x0C003000)
        (if (sys.gc::pi-pending-p) 1 0))

(format t "err: arm-unmap ~D gc-unmap ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*gc-unmapped* sys.gc::*io-unknown-count*)

;;;; aram_dma.lisp - Shared GC/Wii ARAM DMA 64-byte round-trip, AR_* config registers, and DSP_CSR IRQ/W1C checks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED against live games.

(in-package :sys.gc)

(defun r16 (pa) (gc-read16 pa))
(defun w16 (pa v) (gc-write16 pa v))
(defun r32 (pa) (gc-read32 pa))
(defun w32 (pa v) (gc-write32 pa v))
(defun pass (cycles) (setq *now* (+ *now* cycles)) (run-events))
(defun pi-dsp () (ldb (byte 1 6) (r32 #x0C003000)))
(defun csr-arint () (ldb (byte 1 5) (r16 #x0C00500A)))

(gc-reset)
(w32 #x0C003000 #xFFFFFFFF)

;; (a1) Reset defaults: DSP_CSR has HALT (bit 2) and DSPInit (bit 11); AR_MODE bit 0 reads 1
(format t "rst: csr=~4,'0X sz=~4,'0X mode=~4,'0X ref=~4,'0X mm=~8,'0X ar=~8,'0X cnt=~8,'0X dsp=~D~%"
        (r16 #x0C00500A) (r16 #x0C005012) (r16 #x0C005016) (r16 #x0C00501A)
        (r32 #x0C005020) (r32 #x0C005024) (r32 #x0C005028) (pi-dsp))

;; (c1) AR_SIZE (7-bit), AR_MODE (bit 0 always reads 1), AR_REFRESH (11-bit) R/W and masking
(w16 #x0C005012 #xFFFF)
(w16 #x0C005016 #x0000)
(w16 #x0C00501A #xFFFF)
(let ((sz1 (r16 #x0C005012))
      (m1 (r16 #x0C005016))
      (rf1 (r16 #x0C00501A)))
  (w16 #x0C005012 #x0063)
  (w16 #x0C005016 #x0014)
  (w16 #x0C00501A #x015C)
  (format t "ar-cfg: mask=~4,'0X/~4,'0X/~4,'0X val=~4,'0X/~4,'0X/~4,'0X~%"
          sz1 m1 rf1 (r16 #x0C005012) (r16 #x0C005016) (r16 #x0C00501A)))

;; Address alignment masking on AR_DMA_MMADDR and AR_DMA_ARADDR (32-byte aligned, 26-bit mask)
(w32 #x0C005020 #xFFFFFFFF)
(w32 #x0C005024 #xFFFFFFFF)
(format t "ar-addr-mask: mm=~8,'0X ar=~8,'0X~%"
        (r32 #x0C005020) (r32 #x0C005024))

;; (b1) 64-byte MEM1 -> ARAM DMA (dir bit 31 = 0): source at 0x2000, ARAM at 0x1000
(w16 #x0C00500A #x0800)
(dotimes (i 16)
  (mem-write 32 (+ #x2000 (* i 4)) (logior #xA5000000 (ash i 8) (logxor i #x5A))))
(w32 #x0C005020 #x00002000)
(w32 #x0C005024 #x00001000)
(w32 #x0C005028 64)
(let ((cnt0 (r32 #x0C005028))
      (busy0 (ldb (byte 1 9) (r16 #x0C00500A)))
      (arint0 (csr-arint))
      (dsp0 (pi-dsp)))
  (pass 63)
  (let ((busy63 (ldb (byte 1 9) (r16 #x0C00500A)))
        (arint63 (csr-arint)))
    (pass 1)
    (let ((busy64 (ldb (byte 1 9) (r16 #x0C00500A)))
          (arint64 (csr-arint))
          (dsp64 (pi-dsp)))
      (w16 #x0C00500A #x0840)
      (let ((dsp-en (pi-dsp)))
        (w16 #x0C00500A #x0860)
        (format t "dma-wr: cnt=~8,'0X busy=~D/~D/~D arint=~D/~D/~D dsp=~D/~D/~D/~D~%"
                cnt0 busy0 busy63 busy64 arint0 arint63 arint64 dsp0 dsp64 dsp-en (pi-dsp))))))

;; (b2) 64-byte ARAM -> MEM1 DMA (dir bit 31 = 1): dest at 0x2100, ARAM at 0x1000
(dotimes (i 16)
  (mem-write 32 (+ #x2100 (* i 4)) 0))
(w32 #x0C005020 #x00002100)
(w32 #x0C005024 #x00001000)
(w32 #x0C005028 (logior #x80000000 64))
(let ((cnt-pre (r32 #x0C005028))
      (busy-pre (ldb (byte 1 9) (r16 #x0C00500A))))
  (pass 64)
  (let ((bad 0))
    (dotimes (i 16)
      (when (/= (mem-read 32 (+ #x2100 (* i 4)))
                (mem-read 32 (+ #x2000 (* i 4))))
        (setq bad (+ bad 1))))
    (format t "dma-rd: cnt=~8,'0X busy=~D/~D arint=~D dsp=~D bad=~D w0=~8,'0X w15=~8,'0X~%"
            cnt-pre busy-pre (ldb (byte 1 9) (r16 #x0C00500A))
            (csr-arint) (pi-dsp) bad (mem-read 32 #x2100) (mem-read 32 #x213C))))

;; (a2) Independent W1C clearing of AIINT (3), ARINT (5), and DSPINT (7) with masks enabled
(w16 #x0C00500A #x0820)
(setq *dspcr* (logior #x0800 #x0150 #x00A8))
(dsp-update-interrupts)
(let ((s0 (r16 #x0C00500A))
      (d0 (pi-dsp)))
  (w16 #x0C00500A #x0958)
  (let ((s1 (r16 #x0C00500A))
        (d1 (pi-dsp)))
    (w16 #x0C00500A #x0970)
    (let ((s2 (r16 #x0C00500A))
          (d2 (pi-dsp)))
      (w16 #x0C00500A #x09D0)
      (format t "w1c-all: ~4,'0X/~D -> ~4,'0X/~D -> ~4,'0X/~D -> ~4,'0X/~D~%"
              s0 d0 s1 d1 s2 d2 (r16 #x0C00500A) (pi-dsp)))))

;; (c2) dsp-reset restores DSP_CSR, AR_SIZE/MODE/REFRESH, and AR_DMA_* registers
(dsp-reset)
(dsp-update-interrupts)
(format t "dsp-rst: csr=~4,'0X sz=~4,'0X mode=~4,'0X ref=~4,'0X mm=~8,'0X ar=~8,'0X cnt=~8,'0X dsp=~D~%"
        (r16 #x0C00500A) (r16 #x0C005012) (r16 #x0C005016) (r16 #x0C00501A)
        (r32 #x0C005020) (r32 #x0C005024) (r32 #x0C005028) (pi-dsp))

;; (d) Zero unmapped and unknown I/O accesses
(format t "err: unmapped=~D unknown=~D~%" *gc-unmapped* *io-unknown-count*)

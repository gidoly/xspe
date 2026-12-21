;;;; exi_dma.lisp - shared GameCube/Wii EXI (0C006800h) channels 0..2, DMA, CSR W1C, and PI +INT-EXI+ IRQ routing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED against live games.

(in-package :sys.gc)

(defun exi-pi-bit ()
  (if (/= (logand *pi-cause* +int-exi+) 0) 1 0))

(defun exi-ch-base (ch)
  (+ #x0C006800 (* ch #x14)))

(defun exi-imm0 (data len rw)
  (gc-write32 #x0C006810 data)
  (gc-write32 #x0C00680C (logior 1 (ash rw 2) (ash (- len 1) 4)))
  (gc-read32 #x0C006810))

(gc-reset)
;; Clear initial PI causes so only EXI drives +INT-EXI+
(gc-write32 #x0C003000 #xFFFFFFFF)

;; 1. Reset defaults across channels 0, 1, 2
(let ((nz 0))
  (dotimes (ch 3)
    (let ((b (exi-ch-base ch)))
      (dotimes (r 5)
        (when (/= (gc-read32 (+ b (* r 4))) 0) (incf nz)))))
  (format t "exi-rst: nz=~D pi=~D~%" nz (exi-pi-bit)))

;; 2. Channel 0/1/2 CSR mask retention (EXT=0, EXTINTMSK ch0/1 only, ROMDIS ch0 only) & MAR/LEN/DATA R/W
(gc-write32 #x0C006800 #xFFFFFFFF)
(gc-write32 #x0C006814 #xFFFFFFFF)
(gc-write32 #x0C006828 #xFFFFFFFF)
(gc-write32 #x0C006804 #x00100020)
(gc-write32 #x0C006808 #x00000040)
(gc-write32 #x0C006810 #x11223344)
(gc-write32 #x0C006818 #x00101040)
(gc-write32 #x0C00681C #x00000060)
(gc-write32 #x0C006824 #x55667788)
(gc-write32 #x0C00682C #x00102060)
(gc-write32 #x0C006830 #x00000080)
(gc-write32 #x0C006838 #x99AABBCC)
(format t "exi-csr: ch0=~4,'0X ch1=~4,'0X ch2=~4,'0X~%"
        (gc-read32 #x0C006800) (gc-read32 #x0C006814) (gc-read32 #x0C006828))
(format t "exi-rw: ch0=~8,'0X/~X/~8,'0X ch1=~8,'0X/~X/~8,'0X ch2=~8,'0X/~X/~8,'0X~%"
        (gc-read32 #x0C006804) (gc-read32 #x0C006808) (gc-read32 #x0C006810)
        (gc-read32 #x0C006818) (gc-read32 #x0C00681C) (gc-read32 #x0C006824)
        (gc-read32 #x0C00682C) (gc-read32 #x0C006830) (gc-read32 #x0C006838))
(gc-write32 #x0C006800 0)
(gc-write32 #x0C006814 0)
(gc-write32 #x0C006828 0)

;; 3. TCINT mask gating & multi-channel PI +INT-EXI+ aggregation + W1C clearing
(gc-write32 #x0C00680C #x31) ; ch0 immediate 4B read, TCINTMSK=0
(let ((cr0 (gc-read32 #x0C00680C))
      (csr0 (gc-read32 #x0C006800))
      (pi0 (exi-pi-bit)))
  (gc-write32 #x0C006800 #x04) ; enable ch0 TCINTMSK without clearing TCINT
  (let ((csr1 (gc-read32 #x0C006800))
        (pi1 (exi-pi-bit)))
    ;; Trigger ch1 DMA read (32B, empty slot) with TCINTMSK=1
    (gc-write32 #x0C006814 #x04)
    (gc-write32 #x0C006818 #x00101040)
    (gc-write32 #x0C00681C 32)
    (gc-write32 #x0C006820 #x03)
    (let ((cr1 (gc-read32 #x0C006820))
          (csr-ch1 (gc-read32 #x0C006814)))
      ;; Clear ch0 TCINT; ch1 still drives PI +INT-EXI+
      (gc-write32 #x0C006800 #x0C)
      (let ((pi2 (exi-pi-bit)))
        ;; Trigger ch2 DMA read (32B, empty slot) with TCINTMSK=1
        (gc-write32 #x0C006828 #x04)
        (gc-write32 #x0C00682C #x00102060)
        (gc-write32 #x0C006830 32)
        (gc-write32 #x0C006834 #x03)
        (let ((cr2 (gc-read32 #x0C006834))
              (csr-ch2 (gc-read32 #x0C006828)))
          ;; Clear ch1 TCINT; ch2 still drives PI +INT-EXI+
          (gc-write32 #x0C006814 #x0C)
          (let ((pi3 (exi-pi-bit)))
            ;; Clear ch2 TCINT; PI +INT-EXI+ drops
            (gc-write32 #x0C006828 #x0C)
            (format t "exi-irq: cr0=~2,'0X csr0=~2,'0X/~2,'0X cr1=~2,'0X csr1=~2,'0X cr2=~2,'0X csr2=~2,'0X pi=~D/~D/~D/~D/~D~%"
                    cr0 csr0 csr1 cr1 csr-ch1 cr2 csr-ch2 pi0 pi1 pi2 pi3 (exi-pi-bit))))))))

;; 4. IPL SRAM immediate + DMA read into MEM1 + DMA write-back/read-back
(gc-write32 #x0C006800 #x104)
(exi-imm0 #x20000100 4 1)
(let ((hdr-imm (exi-imm0 0 4 0)))
  (gc-write32 #x0C006800 #x00C)
  (let ((pi-clr (exi-pi-bit)))
    (gc-write32 #x0C006800 #x104)
    (exi-imm0 #x20000100 4 1)
    (gc-write32 #x0C006804 #x00100000)
    (gc-write32 #x0C006808 64)
    (gc-write32 #x0C00680C #x03)
    (let ((cr (gc-read32 #x0C00680C))
          (hdr-dma (gc-read32 #x00100000))
          (flags (gc-read8 #x00100013))
          (tc (ldb (byte 1 3) (gc-read32 #x0C006800)))
          (pi-dma (exi-pi-bit)))
      (gc-write32 #x0C006800 #x00C)
      (format t "exi-sram: imm=~8,'0X dma=~8,'0X flags=~2,'0X cr=~2,'0X tc=~D pi=~D/~D/~D~%"
              hdr-imm hdr-dma flags cr tc pi-clr pi-dma (exi-pi-bit)))))

;; DMA write modified byte #xA5 at SRAM offset 20, then DMA read back into #x00100100
(gc-write8 #x00100014 #xA5)
(gc-write32 #x0C006800 #x104)
(exi-imm0 #xA0000100 4 1)
(gc-write32 #x0C006804 #x00100000)
(gc-write32 #x0C006808 64)
(gc-write32 #x0C00680C #x07) ; TSTART | DMA | RW=1 (write)
(gc-write32 #x0C006800 #x00C)
(gc-write32 #x0C006800 #x104)
(exi-imm0 #x20000100 4 1)
(gc-write32 #x0C006804 #x00100100)
(gc-write32 #x0C006808 64)
(gc-write32 #x0C00680C #x03) ; TSTART | DMA | RW=0 (read)
(format t "exi-dma-wr: byte=~2,'0X cr=~2,'0X tc=~D pi=~D~%"
        (gc-read8 #x00100114) (gc-read32 #x0C00680C)
        (ldb (byte 1 3) (gc-read32 #x0C006800)) (exi-pi-bit))
(gc-write32 #x0C006800 #x00C)

;; 5. On Wii, verify EXI DMA into MEM2 (10100000h) preserves bit 28
(when (= +gc-wii+ 1)
  (gc-write32 #x0C006800 #x104)
  (exi-imm0 #x20000100 4 1)
  (gc-write32 #x0C006804 #x10100000)
  (gc-write32 #x0C006808 64)
  (gc-write32 #x0C00680C #x03)
  (format t "exi-mem2: hdr=~8,'0X flags=~2,'0X cr=~2,'0X tc=~D pi=~D~%"
          (gc-read32 #x10100000) (gc-read8 #x10100013)
          (gc-read32 #x0C00680C) (ldb (byte 1 3) (gc-read32 #x0C006800)) (exi-pi-bit))
  (gc-write32 #x0C006800 #x00C))

;; 6. RTC immediate read advances with *now*
(gc-write32 #x0C006800 #x104)
(exi-imm0 #x20000000 4 1)
(let ((t0 (exi-imm0 0 4 0)))
  (gc-write32 #x0C006800 #x00C)
  (setq *now* (+ *now* (* 3 +cpu-hz+)))
  (gc-write32 #x0C006800 #x104)
  (exi-imm0 #x20000000 4 1)
  (let ((t1 (exi-imm0 0 4 0)))
    (gc-write32 #x0C006800 #x00C)
    (format t "exi-rtc: t0=~D t1=~D pi=~D~%" t0 t1 (exi-pi-bit))))

;; 7. Verify no unmapped or unknown I/O accesses
(format t "err: unmapped=~D unknown=~D~%" *gc-unmapped* *io-unknown-count*)

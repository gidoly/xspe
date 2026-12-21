;;;; di_irq.lisp - shared GameCube/Wii DI_SR / DI_CVR W1C, register retention, and PI +INT-DI+ IRQ routing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED against live games.

(in-package :sys.gc)

(defun di-pi-bit ()
  (if (/= (logand *pi-cause* +int-di+) 0) 1 0))

(gc-reset)
;; Clear initial PI causes so only DI drives +INT-DI+
(gc-write32 #x0C003000 #xFFFFFFFF)

;; 1. Reset defaults and read-only DI_CFG (24h)
(let ((sr0 (gc-read32 #x0C006000))
      (cvr0 (gc-read32 #x0C006004))
      (cfg0 (gc-read32 #x0C006024))
      (pi0 (di-pi-bit)))
  (gc-write32 #x0C006024 #xDEADBEEF)
  (format t "di-rst: sr=~8,'0X cvr=~8,'0X cfg=~8,'0X cfg-ro=~8,'0X pi=~D~%"
          sr0 cvr0 cfg0 (gc-read32 #x0C006024) pi0))

;; 2. Mount tiny synthetic 512-byte disc image so commands execute and CVR becomes 0 (closed)
(let ((img (make-array #x200 :element-type '(unsigned-byte 8) :initial-element 0)))
  (ref-host-file-put "di_irq.gcm" img)
  (setq *ref-host-args* '("di_irq.gcm")))
(let* ((name (stage-alloc 64))
       (nlen (host-arg 0 name 64))
       (h (host-file-open name (wrap 32 nlen))))
  (di-mount-handle h #x200))
(gc-write32 #x0C006004 1) ; try setting CVR=1 while mounted: must stay 0
(format t "di-mnt: cvr=~8,'0X pi=~D~%" (gc-read32 #x0C006004) (di-pi-bit))

;; 3. Register retention and alignment masking: CMDBUF0..2, MAR, LENGTH, IMMBUF
(gc-write32 #x0C006008 #x12345678)
(gc-write32 #x0C00600C #x00000E80)
(gc-write32 #x0C006010 #x00000040)
(gc-write32 #x0C006014 #x0001005F)
(gc-write32 #x0C006018 #x0000007F)
(gc-write32 #x0C006020 #xCAFEBABE)
(format t "di-ret: cmd=~8,'0X ~8,'0X ~8,'0X mar=~8,'0X len=~8,'0X imm=~8,'0X~%"
        (gc-read32 #x0C006008) (gc-read32 #x0C00600C) (gc-read32 #x0C006010)
        (gc-read32 #x0C006014) (gc-read32 #x0C006018) (gc-read32 #x0C006020))

;; 4. INQUIRY (12h) -> TCINT latched -> mask gating -> W1C clear drops PI +INT-DI+
(gc-write32 #x0C006000 0)
(gc-write32 #x0C006008 #x12000000)
(gc-write32 #x0C00600C 0)
(gc-write32 #x0C006010 #x20)
(gc-write32 #x0C006014 #x00010000)
(gc-write32 #x0C006018 #x20)
(gc-write32 #x0C00601C 3)
(let ((sr-tc (gc-read32 #x0C006000))
      (pi-unmsk (di-pi-bit))
      (mar1 (gc-read32 #x0C006014))
      (len1 (gc-read32 #x0C006018))
      (cr1 (gc-read32 #x0C00601C)))
  (gc-write32 #x0C006000 #x02) ; DEINTMSK only: no overlap with TCINT
  (let ((pi-miss (di-pi-bit)))
    (gc-write32 #x0C006000 #x08) ; TCINTMSK: raises PI +INT-DI+
    (let ((pi-hit (di-pi-bit)))
      (gc-write32 #x0C006000 #x18) ; W1C TCINT, keep TCINTMSK
      (format t "di-tc: sr=~8,'0X mar=~8,'0X len=~8,'0X cr=~8,'0X pi=~D/~D/~D/~D sr2=~8,'0X~%"
              sr-tc mar1 len1 cr1 pi-unmsk pi-miss pi-hit (di-pi-bit) (gc-read32 #x0C006000)))))

;; 5. BRK (bit 0) -> BRKINT latched (bit 6) -> BRKINTMSK (bit 5) -> W1C clear
(gc-write32 #x0C006000 #x01)
(let ((sr-brk (gc-read32 #x0C006000))
      (pi-brk0 (di-pi-bit)))
  (gc-write32 #x0C006000 #x20) ; enable BRKINTMSK
  (let ((pi-brk1 (di-pi-bit)))
    (gc-write32 #x0C006000 #x60) ; W1C BRKINT, keep BRKINTMSK
    (format t "di-brk: sr=~8,'0X pi=~D/~D/~D sr2=~8,'0X~%"
            sr-brk pi-brk0 pi-brk1 (di-pi-bit) (gc-read32 #x0C006000))))

;; 6. Out-of-range READ (A8h) -> DEINT latched (bit 2) -> DEINTMSK (bit 1) -> W1C clear
(gc-write32 #x0C006000 0)
(gc-write32 #x0C006008 #xA8000000)
(gc-write32 #x0C00600C #x00002000)
(gc-write32 #x0C006010 #x20)
(gc-write32 #x0C006014 #x00010080)
(gc-write32 #x0C006018 #x20)
(gc-write32 #x0C00601C 3)
(let ((sr-de (gc-read32 #x0C006000))
      (pi-de0 (di-pi-bit)))
  (gc-write32 #x0C006000 #x02) ; enable DEINTMSK
  (let ((pi-de1 (di-pi-bit)))
    (gc-write32 #x0C006000 #x06) ; W1C DEINT, keep DEINTMSK
    (format t "di-de: sr=~8,'0X pi=~D/~D/~D sr2=~8,'0X~%"
            sr-de pi-de0 pi-de1 (di-pi-bit) (gc-read32 #x0C006000))))

;; 7. Unmount -> DI_CVR CVR=1 + CVRINT=1 -> CVRINTMSK gating -> W1C clear
(gc-write32 #x0C006000 0)
(di-unmount)
(let ((cvr1 (gc-read32 #x0C006004))
      (pi-c0 (di-pi-bit)))
  (gc-write32 #x0C006004 #x02) ; enable CVRINTMSK, write CVR=0 (must stay 1)
  (let ((cvr2 (gc-read32 #x0C006004))
        (pi-c1 (di-pi-bit)))
    (gc-write32 #x0C006004 #x06) ; W1C CVRINT, keep CVRINTMSK
    (format t "di-cvr: cvr=~8,'0X/~8,'0X/~8,'0X pi=~D/~D/~D~%"
            cvr1 cvr2 (gc-read32 #x0C006004) pi-c0 pi-c1 (di-pi-bit))))

;; 8. Verify no unmapped or unknown I/O accesses
(format t "err: unmapped=~D unknown=~D~%" *gc-unmapped* *io-unknown-count*)

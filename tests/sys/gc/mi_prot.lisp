;;;; mi_prot.lisp - shared GameCube/Wii MI protection registers (0C004000h) and PI +INT-MI+ IRQ routing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED against live games.

(in-package :sys.gc)

(gc-reset)

;; MI reset defaults: protection regions 0..3 (00h..0Eh), MI_PROT_TYPE (10h),
;; MI_IMR (1Ch), MI_ICR (1Eh), MI_MAR (20h), MI_ADDR_LO (22h), MI_ADDR_HI (24h) all 0
(let ((rst-sum (+ (gc-read16 #x0C004000) (gc-read16 #x0C004002)
                  (gc-read16 #x0C004004) (gc-read16 #x0C004006)
                  (gc-read16 #x0C004008) (gc-read16 #x0C00400A)
                  (gc-read16 #x0C00400C) (gc-read16 #x0C00400E)
                  (gc-read16 #x0C004010) (gc-read16 #x0C00401C)
                  (gc-read16 #x0C00401E) (gc-read16 #x0C004020)
                  (gc-read16 #x0C004022) (gc-read16 #x0C004024))))
  (format t "mi-rst: sum=~D pi-mi=~D~%"
          rst-sum (if (/= (logand *pi-cause* +int-mi+) 0) 1 0)))

;; 16-bit R/W retention for protection regions 0..3 and MI_PROT_TYPE
(gc-write16 #x0C004000 #x0100)
(gc-write16 #x0C004002 #x01FF)
(gc-write16 #x0C004004 #x0200)
(gc-write16 #x0C004006 #x02FF)
(gc-write16 #x0C004008 #x0300)
(gc-write16 #x0C00400A #x03FF)
(gc-write16 #x0C00400C #x0400)
(gc-write16 #x0C00400E #x04FF)
(gc-write16 #x0C004010 #x00AA)
(format t "mi-rgn: ~4,'0X-~4,'0X ~4,'0X-~4,'0X ~4,'0X-~4,'0X ~4,'0X-~4,'0X type=~4,'0X~%"
        (gc-read16 #x0C004000) (gc-read16 #x0C004002)
        (gc-read16 #x0C004004) (gc-read16 #x0C004006)
        (gc-read16 #x0C004008) (gc-read16 #x0C00400A)
        (gc-read16 #x0C00400C) (gc-read16 #x0C00400E)
        (gc-read16 #x0C004010))

;; 16-bit R/W retention for MI_MAR (20h), MI_ADDR_LO (22h), MI_ADDR_HI (24h)
(gc-write16 #x0C004020 #x0001)
(gc-write16 #x0C004022 #x5678)
(gc-write16 #x0C004024 #x1234)
(format t "mi-addr: mar=~4,'0X lo=~4,'0X hi=~4,'0X~%"
        (gc-read16 #x0C004020) (gc-read16 #x0C004022) (gc-read16 #x0C004024))

;; Clear initial PI causes, then exercise MI_IMR / MI_ICR W1C -> PI +INT-MI+ (bit 7)
(gc-write32 #x0C003000 #xFFFFFFFF)
(gc-write16 #x0C00401C #x0000)
(mi-raise-irq #x0005)
(let ((icr0 (gc-read16 #x0C00401E))
      (pi0 (if (/= (logand *pi-cause* +int-mi+) 0) 1 0)))
  ;; Mask bit 1 only (no overlap with 0x0005): PI +INT-MI+ stays 0
  (gc-write16 #x0C00401C #x0002)
  (let ((pi-miss (if (/= (logand *pi-cause* +int-mi+) 0) 1 0)))
    ;; Mask bit 0 (overlaps 0x0005): PI +INT-MI+ rises to 1
    (gc-write16 #x0C00401C #x0001)
    (let ((pi-hit (if (/= (logand *pi-cause* +int-mi+) 0) 1 0)))
      ;; W1C ack bit 0 only: bit 2 remains in MI_ICR, PI +INT-MI+ drops to 0
      (gc-write16 #x0C00401E #x0001)
      (let ((icr1 (gc-read16 #x0C00401E))
            (pi-ack1 (if (/= (logand *pi-cause* +int-mi+) 0) 1 0)))
        ;; Enable bit 2 -> PI +INT-MI+ rises again; W1C ack bit 2 -> drops to 0
        (gc-write16 #x0C00401C #x0005)
        (let ((pi-hit2 (if (/= (logand *pi-cause* +int-mi+) 0) 1 0)))
          (gc-write16 #x0C00401E #x0004)
          (format t "mi-irq: icr=~4,'0X pi0=~D miss=~D hit=~D icr1=~4,'0X ack1=~D hit2=~D icr2=~4,'0X ack2=~D~%"
                  icr0 pi0 pi-miss pi-hit icr1 pi-ack1 pi-hit2
                  (gc-read16 #x0C00401E)
                  (if (/= (logand *pi-cause* +int-mi+) 0) 1 0)))))))

;; Reset clears MI registers and lowers PI +INT-MI+
(mi-raise-irq #x0008)
(gc-write16 #x0C00401C #x0008)
(let ((pre (if (/= (logand *pi-cause* +int-mi+) 0) 1 0)))
  (bus-reset)
  (format t "mi-bus-rst: pre=~D post=~D imr=~4,'0X icr=~4,'0X rgn0=~4,'0X~%"
          pre (if (/= (logand *pi-cause* +int-mi+) 0) 1 0)
          (gc-read16 #x0C00401C) (gc-read16 #x0C00401E) (gc-read16 #x0C004000)))

;; Verify no unmapped or unknown I/O accesses
(format t "err: unmapped=~D unknown=~D~%" *gc-unmapped* *io-unknown-count*)

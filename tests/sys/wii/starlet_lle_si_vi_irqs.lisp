;;;; starlet_lle_si_vi_irqs.lisp - Wii LLE Slice 19: SI (0C006400h / 0D806400h) joybus/poll IRQs and VI (0C002000h) DI0..DI3/DCR.RST IRQs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(defun si-pi-bit ()
  (if (/= (logand sys.gc::*pi-cause* sys.gc::+int-si+) 0) 1 0))

(defun vi-pi-bit ()
  (if (/= (logand sys.gc::*pi-cause* sys.gc::+int-vi+) 0) 1 0))

(sys.gc::gc-reset)
(starlet-reset)
(ref-hid-reset)
;; Clear initial PI causes so only SI/VI drive their bits.
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)

;; 1. Hollywood SI mirror (0D806400h / 0D006400h) <-> Broadway SI (0C006400h) aliasing.
(sys.gc::hw-write32 #x643C #x5A5AA5A5)
(let ((m1 (sys.gc::gc-read32 #x0C00643C)))
  (sys.gc::gc-write32 #x0D00643C #xA5A55A5A)
  (format t "si-alias: m1 ~8,'0X m2 ~8,'0X~%" m1 (sys.gc::hw-read32 #x643C)))

;; 2. Joybus GetType (00h) via Hollywood SI buffer (0D806480h): TCINTMSK gating & W1C ack.
(sys.gc::hw-write32 #x6480 #x00000000)
(sys.gc::hw-write32 #x6434 #x00010301) ; OUTLNGTH=1 INLNGTH=3 CH=0 TSTART=1 TCINTMSK=0
(let ((id0 (sys.gc::gc-read32 #x0C006480))
      (csr0 (sys.gc::hw-read32 #x6434))
      (pi0 (si-pi-bit)))
  (sys.gc::hw-write32 #x6434 #x40010300) ; enable TCINTMSK without clearing TCINT
  (let ((csr1 (sys.gc::hw-read32 #x6434))
        (pi1 (si-pi-bit)))
    (sys.gc::hw-write32 #x6434 #xC0010300) ; W1C TCINT, keep TCINTMSK
    (format t "si-cmd0: id ~8,'0X csr ~8,'0X/~8,'0X/~8,'0X pi ~D/~D/~D~%"
            id0 csr0 csr1 (sys.gc::hw-read32 #x6434) pi0 pi1 (si-pi-bit))))

;; 3. Joybus ReadStatus (40h mode 3) on connected ch0 via Hollywood SI.
(sys.gc::hw-write32 #x6480 #x40030000)
(sys.gc::hw-write32 #x6434 #x40030801) ; OUTLNGTH=3 INLNGTH=8 CH=0 TSTART=1 TCINTMSK=1
(let ((hi (sys.gc::hw-read32 #x6480))
      (lo (sys.gc::hw-read32 #x6484))
      (pi0 (si-pi-bit)))
  (sys.gc::hw-write32 #x6434 #xC0030800) ; W1C TCINT
  (format t "si-cmd40: hi ~8,'0X lo ~8,'0X pi ~D/~D~%" hi lo pi0 (si-pi-bit)))

;; 4. SI_POLL EN0|EN1 -> RDST0/RDSTINT + NOREP1, RDSTINTMSK gating, INBUFH read clears RDST0, W1C clears NOREP1.
(sys.gc::hw-write32 #x6430 #xC0)
(sys.gc::hw-write32 #x6434 #x00000000)
(sys.gc::si-poll-field)
(let ((sr0 (sys.gc::hw-read32 #x6438))
      (csr0 (sys.gc::hw-read32 #x6434))
      (pi0 (si-pi-bit)))
  (sys.gc::hw-write32 #x6434 #x08000000) ; enable RDSTINTMSK
  (let ((csr1 (sys.gc::hw-read32 #x6434))
        (pi1 (si-pi-bit))
        (in0h (sys.gc::hw-read32 #x6404))) ; reading INBUFH clears RDST0
    (let ((sr1 (sys.gc::hw-read32 #x6438))
          (pi2 (si-pi-bit)))
      (sys.gc::hw-write32 #x6438 #x00080000) ; W1C NOREP1
      (format t "si-poll: sr ~8,'0X/~8,'0X/~8,'0X csr ~8,'0X/~8,'0X in ~8,'0X pi ~D/~D/~D~%"
              sr0 sr1 (sys.gc::hw-read32 #x6438) csr0 csr1 in0h pi0 pi1 pi2))))

;; 5. VI display config, clock scaling (54 MHz vs 27 MHz), XFB POFF, and DI2/DI3 -> PI +int-vi+ & W1C/DCR.RST ack.
(let ((t54 (sys.gc::vi-ticks-per-half-line))
      (t27 (progn (sys.gc::gc-write16 #x0C00206C 0) (sys.gc::vi-ticks-per-half-line))))
  (sys.gc::gc-write16 #x0C00206C 1)
  (sys.gc::gc-write32 #x0C00201C #x10002000)
  (format t "vi-cfg: clk-ratio x~D w ~D stride ~D xfb ~8,'0X~%"
          (floor t27 t54) (sys.gc::vi-width) (sys.gc::vi-stride-bytes)
          (sys.gc::vi-xfb-address 0))

  ;; Configure DI2 (VCT=2, HCT=1 -> hl=2) and DI3 (VCT=2, HCT=430 -> hl=3) with IR_MASK.
  (sys.gc::gc-write16 #x0C002038 (logior #x1000 2))
  (sys.gc::gc-write16 #x0C00203A 1)
  (sys.gc::gc-write16 #x0C00203C (logior #x1000 2))
  (sys.gc::gc-write16 #x0C00203E 430)

  ;; Step hl=0 -> hl=1: no match.
  (incf sys.gc::*now* t54)
  (sys.gc::run-events)
  (let ((v1 (sys.gc::gc-read16 #x0C00202C))
        (vi1 (vi-pi-bit)))
    ;; Step hl=1 -> hl=2: DI2 fires.
    (incf sys.gc::*now* t54)
    (sys.gc::run-events)
    (let ((v2 (sys.gc::gc-read16 #x0C00202C))
          (di2-set (sys.gc::gc-read16 #x0C002038))
          (vi2 (vi-pi-bit)))
      ;; Clear DI2 IR_INT (keep IR_MASK, VCT=2).
      (sys.gc::gc-write16 #x0C002038 (logior #x1000 2))
      (let ((di2-clr (sys.gc::gc-read16 #x0C002038))
            (vi2-clr (vi-pi-bit)))
        ;; Step hl=2 -> hl=3: DI3 fires.
        (incf sys.gc::*now* t54)
        (sys.gc::run-events)
        (let ((di3-set (sys.gc::gc-read16 #x0C00203C))
              (vi3 (vi-pi-bit)))
          ;; DCR.RST self-clears bit 1, clears DI0..DI3, and lowers +int-vi+.
          (sys.gc::gc-write16 #x0C002002 #x0003)
          (let ((di-sum 0))
            (dotimes (i 8) (incf di-sum (sys.gc::gc-read16 (+ #x0C002030 (* 2 i)))))
            (format t "vi-irq: hl1 ~D/~D hl2 ~D/~4,'0X/~D clr ~4,'0X/~D hl3 ~4,'0X/~D rst ~4,'0X/~D/~D~%"
                    v1 vi1 v2 di2-set vi2 di2-clr vi2-clr di3-set vi3
                    (sys.gc::gc-read16 #x0C002002) di-sum (vi-pi-bit))))))))

(format t "err: arm-unmap ~D gc-unmap ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*gc-unmapped* sys.gc::*io-unknown-count*)

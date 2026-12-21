;;;; si_poll.lisp - shared GameCube/Wii SI (0C006400h) channels 0..3, SI_IOBUF, SI_SR WR/WRST, SI_POLL, SI_COMCSR W1C, and PI +INT-SI+ IRQ routing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED against live games.

(in-package :sys.gc)

(defun si-pi-bit ()
  (if (/= (logand *pi-cause* +int-si+) 0) 1 0))

(gc-reset)
(ref-hid-reset)
;; Clear initial PI causes so only SI drives +INT-SI+
(gc-write32 #x0C003000 #xFFFFFFFF)

;; 1. Reset defaults across channels 0..3 and control registers
(let ((nz 0))
  (dotimes (i 12)
    (when (/= (gc-read32 (+ #x0C006400 (* i 4))) 0) (incf nz)))
  (format t "si-rst: nz=~D poll=~8,'0X csr=~8,'0X sr=~8,'0X exilk=~8,'0X pi=~D~%"
          nz (gc-read32 #x0C006430) (gc-read32 #x0C006434)
          (gc-read32 #x0C006438) (gc-read32 #x0C00643C) (si-pi-bit)))

;; 2. Channels 0..3 OUTBUF writes set WRST0..3; SI_SR.WR latches all shadows and clears WRST0..3; SI_EXILK retention
(gc-write32 #x0C006400 #x00400300)
(gc-write32 #x0C00640C #x00400101)
(gc-write32 #x0C006418 #x00400202)
(gc-write32 #x0C006424 #x00400303)
(gc-write32 #x0C00643C #x5A5AA5A5)
(let ((sr-wrst (gc-read32 #x0C006438))
      (sh-pre (logior (aref *si-out-shadow* 0) (aref *si-out-shadow* 1)
                      (aref *si-out-shadow* 2) (aref *si-out-shadow* 3))))
  (gc-write32 #x0C006438 #x80000000)
  (format t "si-wr: sr=~8,'0X/~8,'0X pre=~X sh=~8,'0X/~8,'0X/~8,'0X/~8,'0X exilk=~8,'0X~%"
          sr-wrst (gc-read32 #x0C006438) sh-pre
          (aref *si-out-shadow* 0) (aref *si-out-shadow* 1)
          (aref *si-out-shadow* 2) (aref *si-out-shadow* 3)
          (gc-read32 #x0C00643C)))

;; Pending WRST2 committed on vblank poll even with SI_POLL=0
(gc-write32 #x0C006418 #x00400004)
(let ((before (gc-read32 #x0C006438)))
  (si-poll-field)
  (format t "si-vwr: sr=~8,'0X/~8,'0X sh2=~8,'0X~%"
          before (gc-read32 #x0C006438) (aref *si-out-shadow* 2)))

;; 3. SI_IOBUF (80h..FFh) 128-byte R/W retention
(gc-write32 #x0C006480 #x11223344)
(gc-write32 #x0C0064FC #xAABBCCDD)
(format t "si-buf: first=~8,'0X last=~8,'0X~%"
        (gc-read32 #x0C006480) (gc-read32 #x0C0064FC))

;; 4. TSTART GetType (00h) on connected ch0: TCINT mask gating + W1C clear
(gc-write32 #x0C006480 #x00000000)
(gc-write32 #x0C006434 #x00010301) ; OUTLNGTH=1 INLNGTH=3 CH=0 TSTART=1 TCINTMSK=0
(let ((csr0 (gc-read32 #x0C006434))
      (pi0 (si-pi-bit))
      (id0 (gc-read32 #x0C006480)))
  (gc-write32 #x0C006434 #x40010300) ; enable TCINTMSK without clearing TCINT
  (let ((csr1 (gc-read32 #x0C006434))
        (pi1 (si-pi-bit)))
    (gc-write32 #x0C006434 #xC0010300) ; W1C TCINT, keep TCINTMSK
    (format t "si-cmd0: id=~8,'0X csr=~8,'0X/~8,'0X/~8,'0X pi=~D/~D/~D~%"
            id0 csr0 csr1 (gc-read32 #x0C006434) pi0 pi1 (si-pi-bit))))

;; 5. TSTART ReadStatus (40h mode 3) and ReadOrigin (41h) on connected ch0
(gc-write32 #x0C006480 #x40030000)
(gc-write32 #x0C006434 #x40030801) ; OUTLNGTH=3 INLNGTH=8 CH=0 TSTART=1 TCINTMSK=1
(let ((hi (gc-read32 #x0C006480))
      (lo (gc-read32 #x0C006484))
      (csr (gc-read32 #x0C006434))
      (pi-st (si-pi-bit)))
  (gc-write32 #x0C006434 #xC0030800)
  (format t "si-cmd40: hi=~8,'0X lo=~8,'0X csr=~8,'0X pi=~D/~D~%"
          hi lo csr pi-st (si-pi-bit)))

(gc-write32 #x0C006480 #x41000000)
(gc-write32 #x0C006434 #x40010A01) ; OUTLNGTH=1 INLNGTH=10 CH=0 TSTART=1 TCINTMSK=1
(let ((w0 (gc-read32 #x0C006480))
      (w1 (gc-read32 #x0C006484))
      (w2 (gc-read32 #x0C006488)))
  (gc-write32 #x0C006434 #xC0010A00)
  (format t "si-cmd41: w=~8,'0X/~8,'0X/~8,'0X pi=~D~%"
          w0 w1 w2 (si-pi-bit)))

;; 6. TSTART on disconnected ch2: COMERR + NOREP2 + TCINT + W1C clears
(gc-write32 #x0C006480 #x00000000)
(gc-write32 #x0C006434 #x40010305) ; OUTLNGTH=1 INLNGTH=3 CH=2 TSTART=1 TCINTMSK=1
(let ((csr0 (gc-read32 #x0C006434))
      (sr0 (gc-read32 #x0C006438))
      (pi0 (si-pi-bit)))
  (gc-write32 #x0C006434 #xC0010304)
  (gc-write32 #x0C006438 #x00000800)
  (format t "si-ch2: csr=~8,'0X/~8,'0X sr=~8,'0X/~8,'0X pi=~D/~D~%"
          csr0 (gc-read32 #x0C006434) sr0 (gc-read32 #x0C006438) pi0 (si-pi-bit)))

;; 7. SI_POLL EN0 -> RDST0 + RDSTINT -> RDSTINTMSK gating -> INBUFH read clears
(gc-write32 #x0C006430 #x80)
(gc-write32 #x0C006434 #x00000000)
(si-poll-field)
(let ((sr0 (gc-read32 #x0C006438))
      (csr0 (gc-read32 #x0C006434))
      (pi0 (si-pi-bit)))
  (gc-write32 #x0C006434 #x08000000) ; enable RDSTINTMSK
  (let ((csr1 (gc-read32 #x0C006434))
        (pi1 (si-pi-bit))
        (in0h (gc-read32 #x0C006404))
        (in0l (gc-read32 #x0C006408)))
    (format t "si-poll0: sr=~8,'0X/~8,'0X csr=~8,'0X/~8,'0X/~8,'0X in=~8,'0X/~8,'0X pi=~D/~D/~D~%"
            sr0 (gc-read32 #x0C006438) csr0 csr1 (gc-read32 #x0C006434)
            in0h in0l pi0 pi1 (si-pi-bit))))

;; 8. SI_POLL EN0|EN1: ch0 sets RDST0, disconnected ch1 sets NOREP1; INBUFL clears RDST0, W1C clears NOREP1
(gc-write32 #x0C006430 #xC0)
(si-poll-field)
(let ((sr0 (gc-read32 #x0C006438))
      (csr0 (gc-read32 #x0C006434))
      (pi0 (si-pi-bit)))
  (gc-read32 #x0C006408)
  (let ((pi1 (si-pi-bit)))
    (gc-write32 #x0C006438 #x00080000)
    (format t "si-poll1: sr=~8,'0X/~8,'0X csr=~8,'0X/~8,'0X pi=~D/~D~%"
            sr0 (gc-read32 #x0C006438) csr0 (gc-read32 #x0C006434) pi0 pi1)))

;; 9. Verify no unmapped or unknown I/O accesses
(format t "err: unmapped=~D unknown=~D~%" *gc-unmapped* *io-unknown-count*)

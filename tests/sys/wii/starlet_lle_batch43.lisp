;;;; starlet_lle_batch43.lisp - Wii LLE Batch 43: PE_INTR level-sensitive PI
;;;; reassertion, CP_FIFO_BP breakpoint halt/reassertion/resume, EXI IPL ROMDIS /
;;;; partial-command CS abort / UART CR+LF collapse / DMA bounds guard, and SI
;;;; INLNGTH partial-reply preservation & per-channel NOREP W1C isolation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.wii.lle)

(gc-reset)
(starlet-reset)

;; 1. PE (0C001000h) & CP (0C000000h): PE_INTR level-sensitive PI +INT-PE-TOKEN+
;;    (bit 9) and +INT-PE-FINISH+ (bit 10) reassertion on PI INTSR W1C, CP_FIFO_BP
;;    breakpoint halt with BPInt (bit 4) & PI +INT-CP+ (bit 11) level reassertion
;;    and resume on GPBPEnable clear, and out-of-range PE/CP >= 80h accounting.
;; UNVERIFIED against live Hollywood/GC PE/CP hardware.
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write16 #x0C00100A #x0003) ; enable PE token (bit 0) + finish (bit 1)
(sys.gc::gc-write8  #x0C008000 #x61)
(sys.gc::gc-write32 #x0C008000 #x48005A3C) ; BP 48h TokenInt (#x5A3C)
(sys.gc::gc-write8  #x0C008000 #x61)
(sys.gc::gc-write32 #x0C008000 #x45000002) ; BP 45h DrawDone
(let ((tok    (sys.gc::gc-read16 #x0C00100E))
      (pe-on  (sys.gc::gc-read16 #x0C00100A))
      (pi-on  (logand (ash (sys.gc::gc-read32 #x0C003000) -9) 3)))
  ;; PI INTSR W1C must reassert both level-sensitive PE lines.
  (sys.gc::gc-write32 #x0C003000 (logior sys.gc::+int-pe-token+ sys.gc::+int-pe-finish+))
  (let ((pi-re (logand (ash (sys.gc::gc-read32 #x0C003000) -9) 3)))
    (sys.gc::gc-write16 #x0C00100A #x0007) ; W1C token status
    (let ((pe-mid (sys.gc::gc-read16 #x0C00100A))
          (pi-mid (logand (ash (sys.gc::gc-read32 #x0C003000) -9) 3)))
      (sys.gc::gc-write16 #x0C00100A #x000B) ; W1C finish status
      (let ((pe-off (sys.gc::gc-read16 #x0C00100A))
            (pi-off (logand (ash (sys.gc::gc-read32 #x0C003000) -9) 3)))
        ;; CP_FIFO_BP breakpoint mid-ring in MEM2 (BASE=10020000h, END=10020040h, BP=10020020h).
        (dotimes (i 16) (sys.gc::mem-write 32 (+ #x10020000 (* i 4)) 0))
        (sys.gc::gc-write16 #x0C000020 #x0000) (sys.gc::gc-write16 #x0C000022 #x1002)
        (sys.gc::gc-write16 #x0C000024 #x0040) (sys.gc::gc-write16 #x0C000026 #x1002)
        (sys.gc::gc-write16 #x0C000030 #x0040) (sys.gc::gc-write16 #x0C000032 #x0000)
        (sys.gc::gc-write16 #x0C000034 #x0040) (sys.gc::gc-write16 #x0C000036 #x1002)
        (sys.gc::gc-write16 #x0C000038 #x0000) (sys.gc::gc-write16 #x0C00003A #x1002)
        (sys.gc::gc-write16 #x0C00003C #x0020) (sys.gc::gc-write16 #x0C00003E #x1002)
        (sys.gc::gc-write16 #x0C000002 #x0023) ; GPReadEnable | GPBPEnable | BPIntMsk
        (let ((sr-bp (sys.gc::gc-read16 #x0C000000))
              (rp-bp (logior (ash (sys.gc::gc-read16 #x0C00003A) 16) (sys.gc::gc-read16 #x0C000038)))
              (cp-on (ldb (byte 1 11) (sys.gc::gc-read32 #x0C003000))))
          (sys.gc::gc-write32 #x0C003000 sys.gc::+int-cp+)
          (let ((cp-re (ldb (byte 1 11) (sys.gc::gc-read32 #x0C003000))))
            (sys.gc::gc-write16 #x0C000002 #x0021) ; clear GPBPEnable -> resume drain
            (let ((sr-end (sys.gc::gc-read16 #x0C000000))
                  (rp-end (logior (ash (sys.gc::gc-read16 #x0C00003A) 16) (sys.gc::gc-read16 #x0C000038)))
                  (cp-off (ldb (byte 1 11) (sys.gc::gc-read32 #x0C003000)))
                  (u0 sys.gc::*io-unknown-count*))
              (sys.gc::gc-read16 #x0C001080)
              (sys.gc::gc-read16 #x0C000080)
              (format t "pe-cp-bp: tok ~4,'0X pe ~4,'0X/~4,'0X/~4,'0X pi ~D/~D/~D/~D sr ~4,'0X/~4,'0X rp ~8,'0X/~8,'0X cp ~D/~D/~D du ~D~%"
                      tok pe-on pe-mid pe-off pi-on pi-re pi-mid pi-off
                      sr-bp sr-end rp-bp rp-end cp-on cp-re cp-off
                      (- sys.gc::*io-unknown-count* u0)))))))))

;; 2. EXI (0C006800h): ROMDIS (bit 13) suppresses missing-ROM log, EXT (bit 12) RO=0,
;;    CS deselection aborts partial IPL command, DMA bounds/u32-wraparound guards, and
;;    out-of-range/unaligned access accounting.
;; UNVERIFIED against live Hollywood/GC EXI hardware.
(gc-reset)
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C006800 #x3104) ; try EXT (bit 12) + ROMDIS (bit 13) + CS1 + TCINTMSK
(let ((csr-ro (sys.gc::gc-read32 #x0C006800)))
  ;; IPL ROM read with ROMDIS=1 -> returns 0 and leaves *ipl-said*=0.
  (sys.gc::gc-write32 #x0C006810 #x00000000)
  (sys.gc::gc-write32 #x0C00680C #x35) ; 4B write
  (sys.gc::gc-write32 #x0C006810 #xFFFFFFFF)
  (sys.gc::gc-write32 #x0C00680C #x31) ; 4B read
  (let ((rom-val  (sys.gc::gc-read32 #x0C006810))
        (said-rom sys.gc::*ipl-said*))
    ;; Deselect CS, start partial 2B command, then deselect CS to abort it.
    (sys.gc::gc-write32 #x0C006800 #x2004)
    (sys.gc::gc-write32 #x0C006800 #x2104)
    (sys.gc::gc-write32 #x0C006810 #x20000000)
    (sys.gc::gc-write32 #x0C00680C #x15) ; 2B write
    (let ((got-mid sys.gc::*ipl-got*))
      (sys.gc::gc-write32 #x0C006800 #x2004)
      (let ((got-rst sys.gc::*ipl-got*))
        ;; Clean SRAM header read after partial-command abort.
        (sys.gc::gc-write32 #x0C006800 #x2104)
        (sys.gc::gc-write32 #x0C006810 #x20000100)
        (sys.gc::gc-write32 #x0C00680C #x35)
        (sys.gc::gc-write32 #x0C00680C #x31)
        (let ((sram-hdr (sys.gc::gc-read32 #x0C006810)))
          ;; Invalid EXI DMAs: MEM1-end straddle and u32 wraparound.
          (sys.gc::gc-write32 #x0C006804 #x017FFFE0)
          (sys.gc::gc-write32 #x0C006808 64)
          (sys.gc::gc-write32 #x0C00680C #x03)
          (sys.gc::gc-write32 #x0C006804 #xFFFFFFE0)
          (sys.gc::gc-write32 #x0C006808 64)
          (sys.gc::gc-write32 #x0C00680C #x03)
          (let ((said-dma sys.gc::*ipl-said*)
                (tc-on    (ldb (byte 1 3) (sys.gc::gc-read32 #x0C006800)))
                (u0       sys.gc::*io-unknown-count*))
            (sys.gc::gc-read32 #x0C00683C)
            (sys.gc::gc-write32 #x0C006802 #x12345678)
            (format t "exi-ipl: csr ~4,'0X rom ~D said ~D/~D got ~D/~D hdr ~8,'0X tc ~D du ~D~%"
                    csr-ro rom-val said-rom said-dma got-mid got-rst sram-hdr tc-on
                    (- sys.gc::*io-unknown-count* u0))))))))

;; 3. EXI IPL UART (800400h): CR+LF collapse and NUL byte skip.
;; UNVERIFIED against live Hollywood/GC EXI UART hardware.
(let ((u0 sys.gc::*uart-bytes*))
  (sys.gc::gc-write32 #x0C006800 #x2004)
  (sys.gc::gc-write32 #x0C006800 #x2104)
  (sys.gc::gc-write32 #x0C006810 #xA0010000) ; write cmd to IPL UART 800400h
  (sys.gc::gc-write32 #x0C00680C #x35)
  (sys.gc::gc-write32 #x0C006810 #x4F4B000D) ; "OK\0\r"
  (sys.gc::gc-write32 #x0C00680C #x35)
  (sys.gc::gc-write32 #x0C006810 #x0A000000) ; "\n" collapses with preceding CR
  (sys.gc::gc-write32 #x0C00680C #x05)
  (format t "exi-uart-st: n ~D cr ~D len ~D~%"
          (- sys.gc::*uart-bytes* u0) sys.gc::*uart-cr* sys.gc::*uart-len*))

;; 4. SI (0C006400h): INLNGTH partial-reply preservation in SI_IOBUF, per-channel
;;    NOREP W1C isolation, and out-of-range/unaligned access accounting.
;; UNVERIFIED against live Hollywood/GC SI hardware.
(gc-reset)
(sys.gc::gc-write32 #x0C003000 #xFFFFFFFF)
(sys.gc::gc-write32 #x0C006480 #x11223344)
(sys.gc::gc-write32 #x0C006484 #x55667788)
(sys.gc::gc-write32 #x0C006488 #x99AABBCC)
;; Disconnected ch1 (CH=1, INLNGTH=2, OUTLNGTH=1, TCINTMSK=1).
(sys.gc::gc-write32 #x0C006434 (logior 1 2 (ash 2 8) (ash 1 16) (ash 1 30)))
(let ((b0 (sys.gc::gc-read32 #x0C006480))
      (b1 (sys.gc::gc-read32 #x0C006484))
      (b2 (sys.gc::gc-read32 #x0C006488))
      (sr1 (sys.gc::gc-read32 #x0C006438)))
  ;; Disconnected ch2 adds NOREP2 (bit 11) without disturbing NOREP1 (bit 19).
  (sys.gc::gc-write32 #x0C006434 (logior 1 4 (ash 2 8) (ash 1 16) (ash 1 30)))
  (let ((sr12 (sys.gc::gc-read32 #x0C006438))
        (comerr (ldb (byte 1 29) (sys.gc::gc-read32 #x0C006434))))
    (sys.gc::gc-write32 #x0C006438 #x00080000) ; W1C NOREP1 only
    (let ((sr2 (sys.gc::gc-read32 #x0C006438)))
      (sys.gc::gc-write32 #x0C006438 #x00000800) ; W1C NOREP2
      (sys.gc::gc-write32 #x0C006434 (ash 1 31)) ; W1C TCINT
      (let ((sr0   (sys.gc::gc-read32 #x0C006438))
            (pi-si (ldb (byte 1 3) (sys.gc::gc-read32 #x0C003000)))
            (u0    sys.gc::*io-unknown-count*))
        (sys.gc::gc-read32 #x0C006500)
        (sys.gc::gc-read32 #x0C006432)
        (format t "si-bounds: buf ~8,'0X/~8,'0X/~8,'0X sr ~8,'0X/~8,'0X/~8,'0X/~8,'0X ce ~D pi ~D du ~D~%"
                b0 b1 b2 sr1 sr12 sr2 sr0 comerr pi-si
                (- sys.gc::*io-unknown-count* u0))))))

(format t "err: unmapped ~D unknown ~D~%"
        *starlet-unmapped* sys.gc::*io-unknown-count*)

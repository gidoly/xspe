;;;; wii_hle_batch9.lisp - Wii HLE batch 9: DSP/ARAM/IFX DMA bounds, EXI DMA bounds & ROMDIS, SI INLNGTH guard, AI schedule wraparound.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii titles.

(in-package :sys.gc)

(defun b9-pass (cycles)
  (setq *now* (+ *now* cycles))
  (run-events))

(gc-reset)
(ref-hid-reset)
;; Clear initial PI causes
(gc-write32 #x0C003000 #xFFFFFFFF)

;; 1. dsp-ram-span-ok u32 wraparound & MEM1/MEM2 boundary checks
(format t "dsp-span: wrap ~A mem1-oob ~A mem1-ok ~A mem2-oob ~A mem2-ok ~A~%"
        (dsp-ram-span-ok #xFFFFFFE0 #x40)
        (dsp-ram-span-ok #x017FFFE0 #x40)
        (dsp-ram-span-ok #x017FFFE0 #x20)
        (dsp-ram-span-ok #x13FFFFE0 #x40)
        (dsp-ram-span-ok #x13FFFFE0 #x20))

;; 2. ARAM DMA OOB is skipped (no unmapped fault), still clears cnt and raises ARINT
(gc-write16 #x0C00500A #x0840) ; DSPInit=1, ARINTMSK=1
(gc-write32 #x0C005020 #x017FFFE0)
(gc-write32 #x0C005024 #x00001000)
(gc-write32 #x0C005028 64)
(let ((cnt (gc-read32 #x0C005028))
      (busy0 (ldb (byte 1 9) (gc-read16 #x0C00500A))))
  (b9-pass 64)
  (let ((busy1 (ldb (byte 1 9) (gc-read16 #x0C00500A)))
        (arint (ldb (byte 1 5) (gc-read16 #x0C00500A))))
    (gc-write16 #x0C00500A #x0860) ; W1C ARINT
    (format t "aram-oob: cnt ~8,'0X busy ~D/~D arint ~D unmapped ~D~%"
            cnt busy0 busy1 arint *gc-unmapped*)))

;; 3. DSP IFX DMA OOB (crossing MEM1 end) is skipped without clobbering IRAM or faulting
(setf (aref (gcdsp-iram *dsp*) #x10) #xDEAD)
(gcdsp-ifx-write *dsp* #xFFCE #x017F)
(gcdsp-ifx-write *dsp* #xFFCF #xFFE0)
(gcdsp-ifx-write *dsp* #xFFCD #x0010)
(gcdsp-ifx-write *dsp* #xFFC9 #x0002) ; RAM -> IRAM
(gcdsp-ifx-write *dsp* #xFFCB 64)
(format t "ifx-oob: iram ~4,'0X unmapped ~D~%"
        (aref (gcdsp-iram *dsp*) #x10) *gc-unmapped*)

;; 4. EXI DMA OOB (crossing MEM2 end on Wii) is skipped, still clears TSTART and raises TCINT
(gc-write32 #x0C006800 #x04) ; TCINTMSK=1
(gc-write32 #x0C006804 #x13FFFFE0)
(gc-write32 #x0C006808 64)
(gc-write32 #x0C00680C #x03) ; TSTART | DMA | read
(let ((cr (gc-read32 #x0C00680C))
      (tc (ldb (byte 1 3) (gc-read32 #x0C006800))))
  (gc-write32 #x0C006800 #x0C) ; W1C TCINT
  (format t "exi-oob: span ~A/~A cr ~2,'0X tc ~D unmapped ~D~%"
          (exi-ram-span-ok #xFFFFFFE0 #x40)
          (exi-ram-span-ok #x13FFFFE0 #x20)
          cr tc *gc-unmapped*))

;; 5. EXI ROMDIS (bit 13 on ch0) suppresses IPL ROM missing warning silently
(gc-write32 #x0C006800 #x2100) ; ROMDIS=1, CS1=1
(gc-write32 #x0C006810 #x00000000) ; read addr 0 (IPL ROM)
(gc-write32 #x0C00680C #x35) ; TSTART | RW=1 (write cmd) | TLEN=4B
(gc-write32 #x0C006810 #x00000000)
(gc-write32 #x0C00680C #x31) ; TSTART | RW=0 (read) | TLEN=4B
(format t "exi-romdis: data ~8,'0X said-bit0 ~D~%"
        (gc-read32 #x0C006810) (logand *ipl-said* 1))

;; 6. SI_COMCSR INLNGTH bounds: cmd #x41 (10-byte origin reply) with INLNGTH=4 preserves bytes 4..9
(gc-write32 #x0C006480 #x41000000)
(gc-write32 #x0C006484 #xAABBCCDD)
(gc-write32 #x0C006488 #x11223344)
(gc-write32 #x0C006434 #x00010401) ; OUTLNGTH=1 INLNGTH=4 CH=0 TSTART=1
(format t "si-inlen: w0 ~8,'0X w1 ~8,'0X w2 ~8,'0X~%"
        (gc-read32 #x0C006480) (gc-read32 #x0C006484) (gc-read32 #x0C006488))

;; 7. AI schedule wraparound safety: counter wrapped past 2^32 with AIIT ahead of wrapped count
(gc-write32 #x0C006C0C 5000)
(setq *aicr* #x03 ; PSTAT=1, AFR=48kHz
      *aiscnt* #xFFFFFFF0
      *ai-start* *now*)
;; Advance enough cycles for 4816 samples (~32-bit wrap to 4800)
(setq *now* (+ *now* (ceiling (* 4816 +cpu-hz+) 48000)))
(ai-schedule)
(let ((cnt (ai-count))
      (armed (if (/= (aref *ev-at* ev-ai) ev-never) 1 0))
      (future (if (> (aref *ev-at* ev-ai) *now*) 1 0)))
  (format t "ai-wrap: cnt ~D armed ~D future ~D~%" cnt armed future))

(format t "hle-batch9: unknown ~D unmapped ~D~%" *io-unknown-count* *gc-unmapped*)

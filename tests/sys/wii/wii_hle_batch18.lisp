;;;; wii_hle_batch18.lisp - Wii/GC Batch 18: di-mount-handle negative guard, di-dma-read-handle/di-cmd-inquiry u32 wrap, dsp-load-irom/coef guards, dsp-iram-has-word16 MEM2, rvz-read uninit guard.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Status: UNVERIFIED against live commercial Wii/GC hardware.

(in-package :sys.gc)

(gc-reset)

;; 1. di-mount-handle rejects negative handles without clearing DICVR.CVR_OPEN.
(format t "di-mount-neg: ~S ~D~%" (di-mount-handle -1 #x1000) (aref *di-regs* 1))

;; 2. di-dma-read-handle and di-cmd-inquiry reject u32-wrapping MAR + len spans.
(format t "di-dma-wrap: ~D~%" (di-dma-read-handle 0 0 #xFFFFFFF0 32))
(di-cmd-inquiry #xFFFFFFF0 32)
(format t "di-inquiry-wrap: ~6,'0X ~D~%" *di-error* (logand (aref *di-regs* 0) +di-sr-de-int+))

;; 3. dsp-load-irom and dsp-load-coef zero-fill on null or u32-wrapping source spans.
(setf (aref (gcdsp-irom *dsp*) 0) #x1234
      (aref (gcdsp-coef *dsp*) 0) #x5678)
(dsp-load-irom 0 16)
(dsp-load-coef #xFFFFFFFC 8)
(format t "dsp-load-guards: ~4,'0X ~4,'0X~%"
        (aref (gcdsp-irom *dsp*) 0)
        (aref (gcdsp-coef *dsp*) 0))

;; 4. dsp-iram-has-word16 scans MEM2 on Wii and clamps out-of-range addresses to 0.
(gc-write8 #x10001000 #xF3)
(gc-write8 #x10001001 #x55)
(setq *dsp-iram-mm* #x10001000 *dsp-iram-len* #x100)
(format t "dsp-iram-mem2: ~D ~D~%"
        (dsp-iram-has-word16 #xF355)
        (dsp-iram-has-word16 #x8888))
(setq *dsp-iram-mm* #x14000000 *dsp-iram-len* #x100)
(format t "dsp-iram-oob: ~D~%" (dsp-iram-has-word16 #xF355))

;; 5. rvz-read returns -1 when *rvz-work* is not initialized.
(let ((saved *rvz-work*))
  (setq *rvz-work* 0)
  (format t "rvz-uninit: ~D~%" (rvz-read 0 0 #x1000 16))
  (setq *rvz-work* saved))

(format t "hle-batch18: done~%")

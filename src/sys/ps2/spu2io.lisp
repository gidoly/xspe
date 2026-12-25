;;;; spu2io.lisp - the SPU2 on the IOP: its registers at 1F900000h, its DMA channels 4 and 7, its line 9, its clock.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The SPU2 is src/dev/audio/spu2's description; the IOP ([PS2TEK] "Memory Map",
;;;; "IOP DMA", "IOP Interrupts") maps its 2 KiB of registers ([PS2TEK] says 1
;;;; KB; libsd's and [PCSX2]'s reach 7FFh, IRQINFO at 7C2h for one) at
;;;; 1F900000h (16-bit; a 32-bit access is two, a byte one half of one), gives
;;;; it DMA channel 4 (core 0) and 7 (core 1), whose BCR counts words in blocks
;;;; and whose CHCR bit 0 says to the SPU2, and takes its interrupt on line 9.
;;;; Its time runs at 48 kHz, 768 of the IOP's cycles a sample: it is brought
;;;; up to the IOP's clock at each access, and at its event (the counters'
;;;; event, iopcnt.lisp): each sample while a core's interrupt is enabled,
;;;; each block of output while a voice is on or sound data plays, and when
;;;; a DMA waiting on AutoDMA's halves is due. Its output, 256 stereo frames
;;;; a block, goes to the platform as the PS1's SPU's does (host-audio-block,
;;;; host-audio-period, src/lib/hosts.lisp).

(in-package :sys.ps2)

(defvar *spu2* (make-spu2))
(defconstant +spu2-cycles+ 768)           ; the IOP's cycles a sample: 36.864 MHz / 48 kHz
(defconstant +iop-spu2-line+ 9)
(declaim (type (unsigned-byte 64) *spu2-last* *spu2-event*))
(defparameter *spu2-last* 0)              ; the IOP cycle the SPU2's time was brought to, a whole sample
(defparameter *spu2-event* #xFFFFFFFFFFFFFFFF) ; the IOP cycle of the SPU2's next event
;; the SPU2's frames, 48 kHz, to the platform's audio
(define-sound-out iop-spu2-frame (:rate 48000) (:full 32768))

(defun iop-spu2-reset ()
  (spu2-reset *spu2*)
  (setq *spu2-last* *iop-cycles* *spu2-event* #xFFFFFFFFFFFFFFFF)
  nil)

(defun iop-spu2-out ()
  "the SPU2's 256 frames to the platform's audio: a block, a period"
  (dotimes (k 256)
    (iop-spu2-frame (aref (spu2-out *spu2*) (* 2 k)) (aref (spu2-out *spu2*) (+ (* 2 k) 1))))
  (setf (spu2-out-n *spu2*) 0)
  nil)

(defun iop-spu2-sync ()
  "the SPU2 brought up to the IOP's clock in whole samples, its output given to the platform a block at a time; the
   DMAs that ended done, its interrupt raised, its next event set"
  (with-time-bucket-void (:audio)
    ;; the IOP's clock starts again at its kernel's reset
    (when (< *iop-cycles* *spu2-last*) (setq *spu2-last* *iop-cycles*))
    (let ((n (floor (- *iop-cycles* *spu2-last*) +spu2-cycles+)))
      (declare (type (unsigned-byte 64) n))
      (setq *spu2-last* (+ *spu2-last* (* n +spu2-cycles+)))
      ;; a block of output at a time: its frames taken before the SPU2 makes more
      (loop while (> n 0) do
        (let ((k (wrap 32 (min n (- 256 (spu2-out-n *spu2*))))))
          (declare (type (unsigned-byte 32) k))
          (spu2-advance *spu2* k)
          (setq n (- n k))
          (when (= (spu2-out-n *spu2*) 256) (iop-spu2-out)))))
    (let ((e (spu2-take-dma-ends *spu2*)) (i (spu2-take-irq *spu2*)) (w (spu2-to-event *spu2*)))
      (declare (type (unsigned-byte 32) e i w))
      (when (logbitp 0 e) (iop-dma-done 4))
      (when (logbitp 1 e) (iop-dma-done 7))
      (unless (= i 0) (iop-intc-raise +iop-spu2-line+))
      (setq *spu2-event* (if (= w +spu2-never+) #xFFFFFFFFFFFFFFFF (+ *spu2-last* (* w +spu2-cycles+)))))
    (icnt-next-update))
  nil)

(defun iop-spu2-read16 (off)
  (declare (type (unsigned-byte 32) off))
  (iop-spu2-sync)
  (spu2-read16 *spu2* off))

(defun iop-spu2-write16 (off v)
  (declare (type (unsigned-byte 32) off v))
  (iop-spu2-sync)
  (spu2-write16 *spu2* off (wrap 16 v))
  (iop-spu2-sync)
  nil)

(defun iop-spu2-dma (core)
  "channel 4 (CORE 0) or 7 (1) started: its BCR's words from MADR to the SPU2 (CHCR bit 0) or back; done at once,
   or when AutoDMA's halves take its last block"
  (declare (type (unsigned-byte 32) core))
  (with-time-bucket-void (:audio)
    (let* ((ch (if (= core 0) 4 7)) (bcr (aref *iop-dma* (iop-dma-ch-reg ch 1)))
           (words (* (logand bcr #xFFFF) (max 1 (ash bcr -16)))))
      (declare (type (unsigned-byte 32) ch bcr words))
      (iop-spu2-sync)
      (let ((write (logand (aref *iop-dma* (iop-dma-ch-reg ch 2)) 1))
            (at (iop-flat (logand (aref *iop-dma* (iop-dma-ch-reg ch 0)) #xFFFFFF))))
        ;; back: the device writes guest memory itself, past MEM-WRITE of mem.lisp
        (when (= write 0) (code-written at (* 4 words)))
        (when (= (spu2-dma-start *spu2* core write at (* 2 words)) 1)
          (iop-dma-done ch)))
      (iop-spu2-sync)))
  nil)

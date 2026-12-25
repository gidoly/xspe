;;;; dsp_dma.lisp - GameCube DSP audio DMA MEM1 read, s16be stereo PCM decode, audio sink delivery, and double-buffered reload.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.gc)

(defun r16 (pa) (gc-read16 pa))
(defun w16 (pa v) (gc-write16 pa v))
(defun r32 (pa) (gc-read32 pa))
(defun w32 (pa v) (gc-write32 pa v))
(defun pass (cycles) (setq *now* (+ *now* cycles)) (run-events))

(setq *ref-aout-keep* t *ref-aout-interp* 255 *ref-aout-rate* 48000)
(gc-reset)
(setq *audio-on* 1)

;; Fill two 16-block (512-byte = 128-frame) buffers in MEM1 with deterministic big-endian RL-ordered stereo s16 PCM:
;; Buffer A at 00100000h: frames 0..127 (including s16 extremes on frame 0)
;; Buffer B at 00100400h: frames 128..255
(defparameter *expect-l* (make-array 256 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *expect-r* (make-array 256 :element-type '(signed-byte 32) :initial-element 0))

(dotimes (i 256)
  (let* ((l (if (= i 0) -32768 (sext 16 (logand (+ (* i 257) 100) #xFFFF))))
         (r (if (= i 0) 32767 (sext 16 (logand (- (* i 389)) #xFFFF))))
         ;; GC/Wii AI DMA stores big-endian RL-ordered pairs: (right << 16) | left
         (word (logior (ash (logand r #xFFFF) 16) (logand l #xFFFF)))
         (pa (if (< i 128) (+ #x00100000 (* 4 i)) (+ #x00100400 (* 4 (- i 128))))))
    (setf (aref *expect-l* i) l (aref *expect-r* i) r)
    (w32 pa word)))

;; Start 48 kHz audio DMA: 16 blocks from Buffer A, AIDINTMSK enabled (bit 4)
(let ((blk (aid-block-cycles)))
  (w16 #x0C00500A #x0010)
  (w32 #x0C005030 #x00100000)
  (w16 #x0C005036 #x8010)

  ;; Run 8 blocks (half of Buffer A), then queue Buffer B in AID_START (double-buffered)
  (pass (* 8 blk))
  (format t "mid-a: left ~D aidint ~D pi ~D~%"
          (r16 #x0C00503A) (ldb (byte 1 3) (r16 #x0C00500A)) (ldb (byte 1 6) (r32 #x0C003000)))
  (w32 #x0C005030 #x00100400)

  ;; Finish Buffer A (8 more blocks): AIDINT fires, reloads left=16 and cur-addr=00100400h
  (pass (* 8 blk))
  (format t "end-a: left ~D aidint ~D pi ~D~%"
          (r16 #x0C00503A) (ldb (byte 1 3) (r16 #x0C00500A)) (ldb (byte 1 6) (r32 #x0C003000)))
  (w16 #x0C00500A #x0018)

  ;; Finish Buffer B (16 blocks): total 256 frames = 1 full reference period committed
  (pass (* 16 blk))
  (format t "end-b: left ~D aidint ~D commits ~D frames ~D~%"
          (r16 #x0C00503A) (ldb (byte 1 3) (r16 #x0C00500A)) *ref-aout-commits* *ref-aout-frames*)

  ;; Verify all 256 stereo s16 PCM frames match Buffer A followed by Buffer B
  (let ((kept (coerce (reverse *ref-aout-kept*) 'vector))
        (bad 0))
    (dotimes (i 256)
      (unless (and (= (aref kept (* 2 i)) (aref *expect-l* i))
                   (= (aref kept (+ (* 2 i) 1)) (aref *expect-r* i)))
        (incf bad)))
    (format t "pcm48: frames ~D bad ~D first (~D ~D) mid (~D ~D) last (~D ~D)~%"
            (floor (length kept) 2) bad
            (aref kept 0) (aref kept 1)
            (aref kept 256) (aref kept 257)
            (aref kept 510) (aref kept 511)))

  ;; Switch to 32 kHz (AICR.AIDFR = 1) and run 32 blocks (256 input -> 384 output frames -> +1 period)
  (w16 #x0C005036 #x0010)
  (w32 #x0C006C00 #x40)
  (let ((blk32 (aid-block-cycles)))
    (w32 #x0C005030 #x00100000)
    (w16 #x0C005036 #x8020)
    (pass (* 32 blk32))
    (format t "pcm32: rate ~D rs-rate ~D commits ~D frames ~D~%"
            (aid-rate) *aid-rs-rate* *ref-aout-commits* *ref-aout-frames*))

  ;; Out-of-MEM1 address delivers silence without faulting or incrementing *gc-unmapped*
  (w16 #x0C005036 #x0020)
  (w32 #x0C006C00 0)
  (let ((blk48 (aid-block-cycles))
        (unmapped-before *gc-unmapped*))
    (w32 #x0C005030 #x01800000)
    (w16 #x0C005036 #x8020)
    (pass (* 32 blk48))
    (format t "oob: unmapped-delta ~D commits ~D frames ~D~%"
            (- *gc-unmapped* unmapped-before) *ref-aout-commits* *ref-aout-frames*)))

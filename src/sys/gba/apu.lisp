;;;; apu.lisp - the sound: the Game Boy's four channels, the two DMA FIFOs, the mixer, out to the host.
;;;; SPDX-License-Identifier: GPL-3.0-or-later AND BSD-2-Clause
;;;; Copyright 2026 Mireille Meyer, Gloria Goertz
;;;;
;;;; A port of [NBA] Sources/HW/APU (APU.cc, Registers.cc, PSG/FIFO.hh; its
;;;; BSD-2-Clause notice below), the registers 060h-0A7h (GBATEK "GBA Sound
;;;; Controller" *(unverified)*):
;;;;
;;;; - The PSG, the Game Boy's four channels, is src/dev/audio/psg (NBA's PSG/*.cc,
;;;;   shared with the Game Boy's APU): the registers 060h-084h are its NR10 to
;;;;   NR52 (NR-OF-BYTE), the wave channel with the GBA's two banks (the bank
;;;;   not playing at 090h-09Fh). Its frame sequencer steps every 32768 cycles
;;;;   (512 Hz).
;;;; - The two FIFOs (seven words and a word being played), written at 0A0h
;;;;   and 0A4h: at an overflow of the timer SOUNDCNT_H names, the FIFO asks
;;;;   its DMA for more when it holds 3 words or fewer and plays its next
;;;;   byte (TIMER-FIFO).
;;;; - The mixer samples at 32768 << SOUNDBIAS's resolution Hz: the PSG's sum
;;;;   at its volume (25%, 50%, 100%) and each side's master volume, the
;;;;   FIFOs' latched samples at 50% or 100%, plus the bias, clamped to 0-3FFh
;;;;   and centred: 10 bits a side. SOUNDCNT_X's bit 7 off: silence, the
;;;;   registers but SOUNDCNT_X, SOUNDBIAS and wave RAM ignore writes.
;;;; - Out to the host's 48 kHz blocks (host-audio-block, as the DS's sound
;;;;   is): each mixed sample repeated as the rates' ratio says (the nearest).
;;;;
;;;; Not described: the console's analog filter, the sweep's second overflow
;;;; check at its start ([NBA]'s TODO), the BIOS's sound driver (bios/).
;;;;
;;;; NanoBoyAdvance's notice: Redistribution and use in source and binary
;;;; forms, with or without modification, are permitted provided that the
;;;; following conditions are met: 1. Redistributions of source code must
;;;; retain the above copyright notice, this list of conditions and the
;;;; following disclaimer. 2. Redistributions in binary form must reproduce
;;;; the above copyright notice, this list of conditions and the following
;;;; disclaimer in the documentation and/or other materials provided with the
;;;; distribution. THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND
;;;; CONTRIBUTORS "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT
;;;; NOT LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
;;;; A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
;;;; HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
;;;; SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED
;;;; TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR
;;;; PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF
;;;; LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING
;;;; NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
;;;; SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.

(in-package :sys.gba)

;; host audio (src/lib/hosts.lisp): a block of 256 stereo frames, f32, to the platform's sink
(defhost host-audio-block ((port u32) (ea u32) (channels u32) (level u32)) nil nil)
(defhost host-audio-period ((counter u64)) nil nil)

(defconstant +seq-cycles+ 32768)         ; the frame sequencer's step: 512 Hz
;; SOUNDCNT, SOUNDBIAS
(declaim (type u8 *snd-master* *psg-vol* *dma-ctl* *dma-vols* *bias-res*)
         (type u16 *bias-level*))
(defparameter *snd-master* 0)            ; SOUNDCNT_X bit 7
(defparameter *psg-vol* 0)               ; SOUNDCNT_H bits 0-1 (SOUNDCNT_L is NR50 and NR51, src/dev/audio/psg)
(defparameter *dma-vols* 0)              ; bits 2-3
(defparameter *dma-ctl* 0)               ; bits 8-15 but the resets: A right, left, timer, B right, left, timer
(defparameter *bias-level* #x200)
(defparameter *bias-res* 0)

;; the FIFOs: seven words each, the word being played (its bytes left), the sample latched
(declaim (type (simple-array u32 (14)) *ff-data*) (type (simple-array u8 (2)) *ff-read* *ff-write* *ff-count* *ff-left*)
         (type (simple-array u32 (2)) *ff-word*) (type (simple-array s32 (2)) *ff-latch*))
(defparameter *ff-data* (make-array 14 :element-type 'u32 :initial-element 0))
(defparameter *ff-read* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *ff-write* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *ff-count* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *ff-left* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *ff-word* (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *ff-latch* (make-array 2 :element-type 's32 :initial-element 0))

;; the mixer's samples since the reset
(declaim (type u64 *snd-samples*))
(defparameter *snd-samples* 0)

(defmacro snd-interval () `(ash 512 (- *bias-res*)))

;;; ---- the FIFOs ------------------------------------------------------------------------------------------

(defun ff-reset (f)
  (declare (type u8 f))
  (setf (aref *ff-read* f) 0 (aref *ff-write* f) 0 (aref *ff-count* f) 0)
  (dotimes (k 7) (setf (aref *ff-data* (+ (* 7 f) k)) 0))
  nil)

(defun ff-write-word (f v)
  "a word into FIFO F; a full FIFO is emptied"
  (declare (type u8 f) (type u32 v))
  (if (< (aref *ff-count* f) 7)
      (setf (aref *ff-data* (+ (* 7 f) (aref *ff-write* f))) v
            (aref *ff-write* f) (if (= (aref *ff-write* f) 6) 0 (+ (aref *ff-write* f) 1))
            (aref *ff-count* f) (+ (aref *ff-count* f) 1))
      (ff-reset f))
  nil)

(defun ff-write (f lane width v)
  "WIDTH bits of V at byte LANE of FIFO F's register: the word being written, then pushed"
  (declare (type u8 f lane width) (type u32 v))
  (let* ((old (aref *ff-data* (+ (* 7 f) (aref *ff-write* f)))) (mask (if (= width 8) #xFF #xFFFF))
         (sh (* 8 lane)))
    (declare (type u32 old mask sh))
    (ff-write-word f (if (= width 32) v (logior (logand old (lognot (ash mask sh))) (wrap 32 (ash (logand v mask) sh))))))
  nil)

(defun ff-read-word (f)
  (declare (type u8 f))
  (let ((v (aref *ff-data* (+ (* 7 f) (aref *ff-read* f)))))
    (declare (type u32 v))
    (when (> (aref *ff-count* f) 0)
      (setf (aref *ff-read* f) (if (= (aref *ff-read* f) 6) 0 (+ (aref *ff-read* f) 1))
            (aref *ff-count* f) (- (aref *ff-count* f) 1)))
    v))

(defun timer-fifo (i)
  "timer I (0 or 1) overflowed: each FIFO it drives asks its DMA for more (3 words or fewer) and plays a byte"
  (declare (type u8 i))
  (when (= *snd-master* 1)
    (dotimes (f 2)
      (when (= (bit-at *dma-ctl* (+ 2 (* 4 f))) i)
        (when (<= (aref *ff-count* f) 3) (dma-trigger (if (= f 0) +dma-fifo-a+ +dma-fifo-b+)))
        (when (and (= (aref *ff-left* f) 0) (> (aref *ff-count* f) 0))
          (setf (aref *ff-word* f) (ff-read-word f) (aref *ff-left* f) 4))
        (setf (aref *ff-latch* f) (sext 8 (logand (aref *ff-word* f) #xFF)))
        (when (> (aref *ff-left* f) 0)
          (setf (aref *ff-word* f) (ash (aref *ff-word* f) -8) (aref *ff-left* f) (- (aref *ff-left* f) 1))))))
  nil)

;;; ---- the sequencer and the mixer ----------------------------------------------------------------------

(defun sound-seq-event (at)
  "the frame sequencer's step at cycle AT (src/dev/audio/psg)"
  (declare (type u64 at))
  (psg-seq-step at)
  (board-schedule +ev-sound-seq+ (+ at +seq-cycles+))
  nil)

;; a mixed sample, -200h to 1FFh a side, every SND-INTERVAL cycles, to the host's 48 kHz blocks
(define-sound-out sound-out (:rate +cpu-hz+ (snd-interval)) (:full 512))

(defunit gba-apu
  :body gba-apu-item
  :items 64 :batch 16 :arity 2
  :role :io-wait :work-ns 35000 :switches 1
  :writes (pcm)
  :syncs ((apu-drain :wait-ns 10000 :late-weight 2)))

(sched:define-unit-stream gba-apu)

(defun gba-apu-item (left right)
  "stream unit body for GBA-APU: forward signed stereo sample to SOUND-OUT"
  (declare (type u64 left right))
  (sound-out (sext 32 left) (sext 32 right))
  nil)

(defun mix-side (side)
  "the sample of SIDE (0 right, 1 left): -200h to 1FFh"
  (declare (type u8 side))
  (let ((psg 0) (s 0))
    (declare (type s32 psg s))
    (dotimes (i 4)
      (when (= (bit-at *psg-enables* (+ i (* 4 side))) 1) (setq psg (+ psg (aref *ps-sample* i)))))
    (setq s (ash (* psg (case *psg-vol* (0 1) (1 2) (2 4) (t 0)) (+ (if (= side 0) *psg-right* *psg-left*) 1)) -5))
    (dotimes (f 2)
      (when (= (bit-at *dma-ctl* (+ side (* 4 f))) 1)
        (setq s (+ s (* (aref *ff-latch* f) (if (= (bit-at *dma-vols* f) 1) 4 2))))))
    (- (min #x3FF (max 0 (+ s *bias-level*))) #x200)))

(defun sound-mix-event (at)
  "the mixer's sample at cycle AT"
  (declare (type u64 at))
  (psg-catch-up at)
  (setq *snd-samples* (+ *snd-samples* 1))
  (if (= *snd-master* 1)
      (gba-apu-push (logand (mix-side 1) #xFFFFFFFF) (logand (mix-side 0) #xFFFFFFFF))
      (gba-apu-push 0 0))
  (board-schedule +ev-sound-mix+ (+ at (snd-interval)))
  nil)

;;; ---- the registers ------------------------------------------------------------------------------------

;; a byte a register: the Game Boy's NR10 to NR52 (psg-read-nr counts them from NR10) in the GBA's halfwords
;; [GBATEK "GBA Sound Controller"], the GBA's own, and the wave RAM's bank that is not playing
(defdevice gba-sound :size #x1000000 :width 8)
(defmacro def-nr (name byte nr)
  `(defdevreg gba-sound ,name ,byte :access :ro :read (psg-read-nr ,nr) :write ((psg-write-nr ,nr v *cycles*))))
(def-nr nr10 #x60 #x00)
(def-nr nr11 #x62 #x01)
(def-nr nr12 #x63 #x02)
(def-nr nr13 #x64 #x03)
(def-nr nr14 #x65 #x04)
(def-nr nr21 #x68 #x06)
(def-nr nr22 #x69 #x07)
(def-nr nr23 #x6C #x08)
(def-nr nr24 #x6D #x09)
(def-nr nr30 #x70 #x0A)
(def-nr nr31 #x72 #x0B)
(def-nr nr32 #x73 #x0C)
(def-nr nr33 #x74 #x0D)
(def-nr nr34 #x75 #x0E)
(def-nr nr41 #x78 #x10)
(def-nr nr42 #x79 #x11)
(def-nr nr43 #x7C #x12)
(def-nr nr44 #x7D #x13)
(def-nr nr50 #x80 #x14)
(def-nr nr51 #x81 #x15)
(defdevreg gba-sound soundcnt-h-low #x82 :access :ro :read (logior *psg-vol* (ash *dma-vols* 2))
  :write ((setq *psg-vol* (logand v 3) *dma-vols* (bit-field v 2 2))))
(defdevreg gba-sound soundcnt-h-high #x83 :place *dma-ctl* :keep #x77
  :write ((when (= (bit-at v 3) 1) (ff-reset 0))
          (when (= (bit-at v 7) 1) (ff-reset 1))))
(defdevreg gba-sound nr52 #x84 :access :ro :read (logior (psg-read-nr #x16) (ash *snd-master* 7))
  :write ((let ((was *snd-master*))
            (setq *snd-master* (bit-at v 7))
            (when (and (= was 0) (= *snd-master* 1)) (psg-power-on))
            (when (and (= was 1) (= *snd-master* 0))
              (psg-power-off)
              (ff-reset 0) (ff-reset 1)))))
(defdevreg gba-sound soundbias-low #x88 :place (ldb (byte 8 0) *bias-level*) :keep #xFE)
(defdevreg gba-sound soundbias-high #x89 :access :ro
  :read (logior (logand (ash *bias-level* -8) 3) (ash *bias-res* 6))
  :write ((let ((nr (ash v -6)))
            (declare (type u8 nr))
            (unless (= nr *bias-res*) (gba-apu-sync))
            (setq *bias-level* (logior (logand *bias-level* #xFF) (ash (logand v 3) 8)) *bias-res* nr))))
(defdevreg gba-sound wave-ram (#x90 :count 16 :stride 1) :place (aref *wv-ram* (+ (* 16 (logxor *wv-bank* 1)) i)))
(define-device-access gba-sound :read apu-read8 :write sound-write8)

(defun apu-read (byte)
  "the sound's register halfword at BYTE"
  (declare (type u32 byte))
  (logior (apu-read8 byte) (ash (apu-read8 (+ byte 1)) 8)))

(defun apu-write8 (byte v)
  "the byte V written to the sound's register at BYTE (060h-09Fh): ignored with the sound off, but SOUNDCNT_X,
   SOUNDBIAS and wave RAM"
  (declare (type u32 byte) (type u8 v))
  (psg-catch-up *cycles*)
  (when (or (= *snd-master* 1) (= byte #x84) (and (>= byte #x88) (< byte #xA0)))
    (sound-write8 byte v))
  nil)

(defun apu-write (byte v mask)
  "the bits MASK selects of V written to the sound's register halfword at BYTE (060h-09Eh), each byte apart"
  (declare (type u32 byte) (type u16 v mask))
  (when (/= (logand mask #xFF) 0) (apu-write8 byte (logand v #xFF)))
  (when (/= (logand mask #xFF00) 0) (apu-write8 (+ byte 1) (ash v -8)))
  nil)

(defun apu-fifo-write (byte width v)
  "WIDTH bits of V written at BYTE (0A0h-0A7h, the FIFOs' registers), the sound on"
  (declare (type u32 byte v) (type u8 width))
  (when (= *snd-master* 1) (ff-write (if (< byte #xA4) 0 1) (logand byte 3) width v))
  nil)

(defun apu-reset ()
  (setq *psg-banks* 1)
  (psg-reset)
  (dotimes (k 32) (setf (aref *wv-ram* k) 0))
  (ff-reset 0) (ff-reset 1)
  (dotimes (f 2) (setf (aref *ff-left* f) 0 (aref *ff-word* f) 0 (aref *ff-latch* f) 0))
  (gba-apu-sync)
  (gba-apu-stream-reset)
  (setq *snd-master* 0 *psg-vol* 0 *dma-ctl* 0 *dma-vols* 0
        *bias-level* #x200 *bias-res* 0 *snd-samples* 0)
  (sound-out-reset)
  (board-schedule +ev-sound-mix+ (+ *cycles* (snd-interval)))
  (board-schedule +ev-sound-seq+ (+ *cycles* +seq-cycles+))
  nil)

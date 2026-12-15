;;;; apu.lisp - the Game Boy's sound: its registers over the four channels, the DIV-APU sequencer, the mixer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [PANDOCS "Audio Overview", "Audio Registers", "Audio Details"]. The four channels
;;;; are src/dev/audio/psg's, the ones the GBA's sound makes too: this file maps the
;;;; registers NR10-NR52 at $FF10-$FF26 onto them (register N at $FF10 + N),
;;;; the wave RAM at $FF30-$FF3F (the channels' one bank), and gives them their
;;;; time in the GBA's clock, four to a dot. A register reads back with its
;;;; write-only and unused bits at 1 (the masks below: the "Power-Up Sequence"
;;;; table's values are each register's through them).
;;;;
;;;; The frame sequencer steps at each DIV-APU event (timer.lisp, 512 Hz).
;;;; NR52's bit 7 off turns every channel off and clears NR10-NR51; while it is
;;;; off the registers take no write but the wave RAM's and, on the monochrome
;;;; console, the NRx1 lengths ["Audio Registers", NR52]. Turned on, the
;;;; sequencer's next step is 0.
;;;;
;;;; The mixer: each channel's sample (src/dev/audio/psg: -128 to 128, 0 with its DAC
;;;; off) on the sides NR51 gives it, each side scaled by NR50's 1-8: at most
;;;; 4 x 128 x 8 = 4096 a side, times 8 to s16 (saturated: 4096 gives 32767).
;;;; The channels are a held level in the audio state (src/core/audio/audio.lisp,
;;;; format LEVEL): the output samples it at the host's rate by the HOLD rule
;;;; over the dot clock (a frame each time the host's rate in dots passes
;;;; 4194304, the channels' value then; no high-pass filter: a choice), written
;;;; in place into the host's ring (src/lib/audout.lisp).

(in-package :sys.gb)

(declaim (type u8 *apu-on* *audio-on* *vin* *apu-out*))
(defparameter *apu-on* 0)               ; NR52 bit 7
(defvar *apu-rs* (make-aud-rs) "the dot clock to the host's rate: HOLD")
(defparameter *apu-out* 0)              ; 1: the output is open, 2: none
(defparameter *audio-on* 1)             ; 0: no samples made (the binary's audio off)
(defparameter *vin* 0)                  ; NR50's VIN bits (3, 7): kept for reads, no cartridge sound is mixed

;; the bits each register reads at 1 (write-only or unused), $FF10-$FF2F
(declaim (type (simple-array u8 (32)) *nr-or*))
(defparameter *nr-or*
  (make-array 32 :element-type 'u8 :initial-contents
              '(#x80 #x3F #x00 #xFF #xBF #xFF #x3F #x00 #xFF #xBF #x7F #xFF #x9F #xFF #xBF #xFF
                #xFF #x00 #x00 #xBF #x00 #x00 #x70 #xFF #xFF #xFF #xFF #xFF #xFF #xFF #xFF #xFF)))

(defun psg-now () (* *dots* 4))

(defun apu-read (a)
  "a read of $FF10-$FF3F"
  (declare (type u16 a))
  (cond ((>= a #xFF30) (aref *wv-ram* (- a #xFF30)))
        ((= a #xFF26) (logior (ash *apu-on* 7) #x70 (psg-read-nr #x16)))
        ((= a #xFF24) (logior (psg-read-nr #x14) *vin*))
        ((> a #xFF26) #xFF)
        (t (logior (psg-read-nr (- a #xFF10)) (aref *nr-or* (- a #xFF10))))))

(defun apu-write (a v)
  "a write to $FF10-$FF3F"
  (declare (type u16 a) (type u8 v))
  (cond ((>= a #xFF30) (psg-catch-up (psg-now)) (setf (aref *wv-ram* (- a #xFF30)) v))
        ((= a #xFF26)
         (let ((was *apu-on*))
           (setq *apu-on* (ash v -7))
           (psg-catch-up (psg-now))
           (when (and (= was 0) (= *apu-on* 1)) (psg-power-on))
           (when (and (= was 1) (= *apu-on* 0))
             (setq *vin* 0)
             (psg-power-off))))
        ((> a #xFF25) nil)
        ((= *apu-on* 0)
         ;; a monochrome console takes the NRx1 lengths with the sound off
         (when (and (= *psg-dmg* 1) (or (= a #xFF11) (= a #xFF16) (= a #xFF1B) (= a #xFF20)))
           (psg-write-len (- a #xFF10) v)))
        (t (when (= a #xFF24) (setq *vin* (logand v #x88)))
           (psg-write-nr (- a #xFF10) v (psg-now))))
  nil)

(defun apu-div-event ()
  "a DIV-APU event: the frame sequencer's next step"
  (when (= *apu-on* 1) (psg-seq-step (psg-now)))
  nil)

(defun apu-sample ()
  "one frame at the host's rate: the channels on each side, scaled by NR50, into the ring"
  (psg-catch-up (psg-now))
  (let ((l 0) (r 0) (en *psg-enables*))
    (declare (type s32 l r))
    (when (= *apu-on* 1)
      (dotimes (c 4)
        (let ((s (aref *ps-sample* c)))
          (when (logbitp (+ c 4) en) (setq l (+ l s)))
          (when (logbitp c en) (setq r (+ r s)))))
      (setq l (* l (+ *psg-left* 1)) r (* r (+ *psg-right* 1))))
    (when (= *apu-out* 1)
      (aout-frame (aud-sat16 (* 8 l)) (aud-sat16 (* 8 r)))))
  nil)

(defun apu-tick (dots)
  "DOTS dots: the frames they bring"
  (declare (type u8 dots))
  (when (= *apu-out* 0)
    ;; the output opens with the first dots: the ring's rate, else 48 kHz's pace with no output
    (setq *apu-out* (if (and (= *audio-on* 1) (= (aout-start 0) 1)) 1 2))
    (aud-rs-set *apu-rs* 4194304 (if (= *apu-out* 1) (aout-rate) 48000) (aud-code aud-interp hold)))
  (aud-rs-hold-ticks (*apu-rs* dots)
    (apu-sample))
  nil)

(defun apu-power-on ()
  "the sound off, its channels cleared, the wave RAM $00 (a choice)"
  (setq *psg-banks* 0 *psg-dmg* (if (= *cgb* 1) 0 1) *apu-on* 0 *vin* 0)
  (aud-rs-set *apu-rs* 4194304 (aud-rs-out *apu-rs*) (aud-code aud-interp hold))
  (psg-reset)
  (dotimes (k 16) (setf (aref *wv-ram* k) 0))
  nil)

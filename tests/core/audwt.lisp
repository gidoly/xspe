;;;; audwt.lisp - tests of the wavetable voices (src/core/audio/audwt.lisp): gains, pitch, loops, ramps, notes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each value checked is worked out from the file's rules by hand (in the
;;;; comment beside it); the last line's hash is a regression of a voice
;;;; with every part on, not a value from elsewhere.

(in-package :core)

(declaim (type u32 *fails*) (type aud-wt *w*) (type aud-wti *wi*))
(defparameter *fails* 0)
(defparameter *w* (make-aud-wt))
(defparameter *wi* (make-aud-wti))

(defun chk (what got want)
  (declare (type s64 got want))
  (host-write-string (if (= got want) "ok " "FAIL ")) (host-write-string what) (host-write-string ": ")
  (host-write-dec got)
  (unless (= got want)
    (host-write-string " want ") (host-write-dec want)
    (setq *fails* (+ *fails* 1)))
  (host-newline))

(defun q16 (n) (declare (type u32 n)) (ash n 16))

(defun voice (v start end step mode)
  (declare (type u32 v start end step mode))
  (setf (aref (aud-wt-pos *w*) v) (q16 start) (aref (aud-wt-start *w*) v) (q16 start) (aref (aud-wt-end *w*) v) (q16 end)
        (aref (aud-wt-step *w*) v) step (aref (aud-wt-mode *w*) v) mode (aref (aud-wt-vol *w*) v) 4095
        (aref (aud-wt-vmode *w*) v) 0 (aref (aud-wt-gl *w*) v) 32767 (aref (aud-wt-gr *w*) v) 32767))

(defun frames (n) (declare (type u32 n)) (dotimes (k n) (aud-wt-frame *w*)))
(defun pos (v) (declare (type u32 v)) (aref (aud-wt-pos *w*) v))

(defun main ()
  ;; the memory: byte i is i x 16 (a signed byte: 0, 16, .. 112, -128, ..)
  (dotimes (k 4096) (setf (aref (aud-wt-mem *w*) k) (logand (* k 16) #xFF)))
  (setf (aud-wt-voices *w*) 1 (aud-wt-scale *w*) +wt-log12+)
  ;; gains: (256 + m) x 2^e / 2^9
  (chk "log gain of 4095: 511 x 2^15 / 2^9" (aud-wt-log-gain 4095) 32704)
  (chk "log gain of 800h: 256 x 2^8 / 2^9" (aud-wt-log-gain #x800) 128)
  (chk "log gain of 0" (aud-wt-log-gain 0) 0)
  ;; [GUS-SDK] VOL1.C's table: linear 3 is log 880h, 5 is 940h: the gain 64 x the linear value
  (chk "log gain of 880h: 64 x 3" (aud-wt-log-gain #x880) 192)
  (chk "log gain of 940h: 64 x 5" (aud-wt-log-gain #x940) 320)
  ;; pitch: 2^(c/1200)
  (chk "bend +1200 cents" (aud-wt-bend 65536 1200) 131072)
  (chk "bend -1200 cents" (aud-wt-bend 65536 -1200) 32768)
  (chk "bend +700 cents: 65536 x 1.498307 rounded" (aud-wt-bend 65536 700) 98193)
  (chk "bend -100 cents: 65536 x 2^(1100/1200) rounded, halved, floored" (aud-wt-bend 65536 -100) 61857)
  ;; between two samples: at 4.5, (64 x 256 x 256 + 80 x 256 x 256) / 512
  (voice 0 4 8 #x18000 +wt-on+)
  (setf (aref (aud-wt-pos *w*) 0) (+ (q16 4) #x8000))
  (frames 1)
  (chk "the sample at 4.5" (aref (aud-wt-last *w*) 0) 18432)
  ;; a forward loop 4..8, step 1.5: 4 5.5 7 8.5->4.5 6 7.5 9->5
  (voice 0 4 8 #x18000 (logior +wt-on+ +wt-loop+))
  (frames 3)
  (chk "loop: 3 steps from 4" (pos 0) (+ (q16 4) #x8000))
  (frames 3)
  (chk "loop: 6 steps from 4" (pos 0) (q16 5))
  ;; bidi: 4 5.5 7 8.5->7.5 back 6 4.5 3->5 forward
  (voice 0 4 8 #x18000 (logior +wt-on+ +wt-loop+ +wt-bidi+))
  (frames 3)
  (chk "bidi: reflected at 8" (pos 0) (+ (q16 7) #x8000))
  (chk "bidi: going back" (logand (aref (aud-wt-mode *w*) 0) +wt-back+) +wt-back+)
  (frames 3)
  (chk "bidi: reflected at 4" (pos 0) (q16 5))
  (chk "bidi: going forward" (logand (aref (aud-wt-mode *w*) 0) +wt-back+) 0)
  ;; no loop: stopped at the end, the IRQ flag
  (voice 0 4 8 #x18000 (logior +wt-on+ +wt-irq+))
  (frames 2)
  (chk "no IRQ before the end" (aud-wt-irq-wave *w*) 0)
  (frames 1)
  (chk "the IRQ flag at the end" (aud-wt-irq-wave *w*) 1)
  (chk "stopped there" (logand (aref (aud-wt-mode *w*) 0) +wt-on+) 0)
  (chk "at the end" (pos 0) (q16 8))
  ;; a volume ramp 100h -> 200h by 10h every 8 frames: its end after 16 steps, 128 frames
  (setf (aud-wt-irq-wave *w*) 0)
  (voice 0 4 8 #x10000 (logior +wt-on+ +wt-loop+))
  (setf (aref (aud-wt-vol *w*) 0) #x100 (aref (aud-wt-vstart *w*) 0) #x100 (aref (aud-wt-vend *w*) 0) #x200
        (aref (aud-wt-vinc *w*) 0) #x10 (aref (aud-wt-vperiod *w*) 0) 8 (aref (aud-wt-vcount *w*) 0) 8
        (aref (aud-wt-vmode *w*) 0) (logior +wtr-on+ +wtr-irq+))
  (frames 127)
  (chk "ramp: no IRQ after 127 frames" (aud-wt-irq-vol *w*) 0)
  (chk "ramp: its level after 127 frames (15 steps)" (aref (aud-wt-vol *w*) 0) #x1F0)
  (frames 1)
  (chk "ramp: the IRQ at 128" (aud-wt-irq-vol *w*) 1)
  (chk "ramp: at its end" (aref (aud-wt-vol *w*) 0) #x200)
  (chk "ramp: stopped" (logand (aref (aud-wt-vmode *w*) 0) +wtr-on+) 0)
  ;; a note: a 22050 Hz sample an octave above its root at 44100 Hz: step 1.0
  (setf (aref (aud-wti-start *wi*) 3) 100 (aref (aud-wti-lstart *wi*) 3) 200 (aref (aud-wti-lend *wi*) 3) 300
        (aref (aud-wti-mode *wi*) 3) +wt-loop+ (aref (aud-wti-root *wi*) 3) 60 (aref (aud-wti-rate *wi*) 3) 22050
        (aref (aud-wti-attack *wi*) 3) 8192 (aref (aud-wti-decay *wi*) 3) 1024 (aref (aud-wti-sustain *wi*) 3) 16384
        (aref (aud-wti-release *wi*) 3) 4096)
  (aud-wt-key-on *w* 1 *wi* 3 72 127 0)
  (setf (aud-wt-voices *w*) 2 (aref (aud-wt-mode *w*) 0) 0)
  (chk "note: the step" (aref (aud-wt-step *w*) 1) #x10000)
  ;; the attack: 0 8192 16384 24576 32767 (its top, 4 frames), then the decay to 16384 by 1024: 16 frames
  (dotimes (k 4) (aud-wt-notes-frame *w* *wi*))
  (chk "note: the attack's top after 4 frames" (aref (aud-wt-vol *w*) 1) 32767)
  (dotimes (k 16) (aud-wt-notes-frame *w* *wi*))
  (chk "note: the decay at its 16th frame" (aref (aud-wt-vol *w*) 1) 16384)
  (chk "note: sustained" (aref (aud-wt-env *w*) 1) 3)
  (dotimes (k 100) (aud-wt-notes-frame *w* *wi*))
  (chk "note: the sustain holds" (aref (aud-wt-vol *w*) 1) 16384)
  (chk "note: the loop keeps it in 200..300" (if (and (>= (pos 1) (q16 200)) (< (pos 1) (q16 300))) 1 0) 1)
  (aud-wt-key-off *w* *wi* 1)
  (dotimes (k 3) (aud-wt-notes-frame *w* *wi*))
  (chk "note: 3 frames of release by 4096" (aref (aud-wt-vol *w*) 1) 4096)
  (aud-wt-notes-frame *w* *wi*)
  (chk "note: the release's end stops the voice" (logand (aref (aud-wt-mode *w*) 1) +wt-on+) 0)
  ;; every part: a 16-bit bidi voice, linear volume, an LFO on pitch and volume, panned; 2000 frames hashed
  (setf (aud-wt-scale *w*) +wt-linear+ (aud-wt-voices *w*) 1)
  (voice 0 16 1000 #x13579 (logior +wt-on+ +wt-16bit+ +wt-loop+ +wt-bidi+))
  (setf (aref (aud-wt-vol *w*) 0) 20000 (aref (aud-wt-gl *w*) 0) 30000 (aref (aud-wt-gr *w*) 0) 9000
        (aref (aud-wt-lrate *w*) 0) 97 (aref (aud-wt-lpitch *w*) 0) 50 (aref (aud-wt-lvol *w*) 0) 3000)
  (let ((h 2166136261))
    (declare (type u32 h))
    (dotimes (k 2000)
      (let ((f (aud-wt-frame *w*)))
        (declare (type u32 f))
        (setq h (wrap 32 (* (logxor h f) 16777619)))))
    (host-write-string "every part: 2000 frames, FNV-1a ") (host-write-hex h 8) (host-newline))
  (host-write-string (if (= *fails* 0) "PASS" "FAILED")) (host-newline))

(main)

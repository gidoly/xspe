;;;; audrs.lisp - the audio state's resampling rules evaluated and lowered: both print the same hashes.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A signal of our own (a triangle on the left, a 32-bit LCG's noise on the
;;;; right, 44100 Hz, 4410 frames) through each rule of AUD-RS-FEED
;;;; (src/core/audio/audio.lisp) to 48000 and 32000 Hz. Each line: the rule, the rate,
;;;; the frames out, the FNV-1a of their s16le bytes. core_audrs evaluates it,
;;;; lower_audrs runs it as C: the reference's rules give the same frames in both.
(in-package :core)

(declaim (type u32 *audrs-seed* *audrs-hash* *audrs-n*))
(defparameter *audrs-seed* 1)
(defparameter *audrs-hash* 0)
(defparameter *audrs-n* 0)
(defvar *audrs-rs* (make-aud-rs))

(defun audrs-byte (b)
  (declare (type u32 b))
  (setq *audrs-hash* (wrap 32 (* (logxor *audrs-hash* b) 16777619))))

(defun audrs-sample (s)
  (declare (type s32 s))
  (audrs-byte (logand s #xFF))
  (audrs-byte (logand (ash s -8) #xFF)))

(defun audrs-run (interp rate)
  (declare (type u8 interp) (type u32 rate))
  (aud-rs-set *audrs-rs* 44100 rate interp)
  (setq *audrs-seed* 1 *audrs-hash* 2166136261 *audrs-n* 0)
  (dotimes (i 4410)
    (let* ((p (mod i 200)) (tri (* 300 (if (< p 100) (- p 50) (- 150 p))))
           (noise (- (logand (ash *audrs-seed* -16) #xFFFF) 32768)))
      (declare (type s32 tri noise))
      (setq *audrs-seed* (wrap 32 (+ (* *audrs-seed* 1103515245) 12345)))
      (aud-rs-feed (*audrs-rs* tri noise l r)
        (audrs-sample l) (audrs-sample r) (setq *audrs-n* (+ *audrs-n* 1)))))
  (host-write-dec interp)
  (host-write-string " to ")
  (host-write-dec rate)
  (host-write-string ": ")
  (host-write-dec *audrs-n*)
  (host-write-string " frames, FNV-1a ")
  (host-write-hex *audrs-hash* 8)
  (host-newline))

(define-entry main "main" ()
  (dotimes (k 5) (audrs-run k 48000))
  (audrs-run 2 32000)
  (audrs-run 4 32000))

#-ctil (main)

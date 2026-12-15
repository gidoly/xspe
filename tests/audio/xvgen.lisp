;;;; xvgen.lisp - the reference host's output stage on a test signal, for the cross-verification against SDL 3's.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A stereo signal of our own at 44100 Hz (left a 1 kHz sine, right 5 kHz and
;;;; 300 Hz sines, 0.2 s) through the output stage of the audio state
;;;; (AUD-RS-FEED, src/core/audio/audio.lisp) by each rule, to 48000 Hz and, by LINEAR
;;;; and SINC, to 32000 Hz. Each stream's FNV-1a is the golden: the reference
;;;; host's frames. The files (xv-in.raw, xv-<rule>-<rate>.raw, stereo s16le) are
;;;; written into the test's folder for tests/audio/xverify.c, which converts
;;;; xv-in.raw with SDL 3's own resampler and compares.

(in-package :core)

(defparameter *xv-frames* 8820)

(defun xv-sine (i hz amp)
  (round (* amp (sin (/ (* 2 3.141592653589793d0 hz i) 44100d0)))))

(defun xv-input ()
  (loop for i below *xv-frames*
        collect (cons (xv-sine i 1000 12000) (+ (xv-sine i 5000 8000) (xv-sine i 300 4000)))))

(defun xv-hash (samples)
  (let ((h 2166136261))
    (dolist (s samples h)
      (dolist (b (list (ldb (byte 8 0) s) (ldb (byte 8 8) s)))
        (setq h (ldb (byte 32 0) (* (logxor h b) 16777619)))))))

(defun xv-write (path frames)
  (with-open-file (f path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
    (dolist (s frames)
      (write-byte (ldb (byte 8 0) s) f) (write-byte (ldb (byte 8 8) s) f))))

(defun xv-flat (pairs) (loop for (l . r) in pairs append (list l r)))

(defun xv-run (input rate interp)
  (let ((rs (make-aud-rs)) (out nil))
    (aud-rs-set rs 44100 rate interp)
    (dolist (f input)
      (aud-rs-feed (rs (car f) (cdr f) l r) (push l out) (push r out)))
    (nreverse out)))

(let* ((input (xv-input)) (flat (xv-flat input)))
  (xv-write "xv-in.raw" flat)
  (format t "in: ~D frames at 44100 Hz, FNV-1a ~8,'0X~%" *xv-frames* (xv-hash flat))
  (loop for (name code rates) in `(("hold" ,(aud-code aud-interp hold) (48000)) ("nearest" ,(aud-code aud-interp nearest) (48000))
                                   ("linear" ,(aud-code aud-interp linear) (48000 32000))
                                   ("gauss-spu" ,(aud-code aud-interp gauss-spu) (48000))
                                   ("sinc" ,(aud-code aud-interp sinc) (48000 32000)))
        do (dolist (rate rates)
             (let ((out (xv-run input rate code)))
               (xv-write (format nil "xv-~A-~D.raw" name rate) out)
               (format t "~A to ~D Hz: ~D frames, FNV-1a ~8,'0X~%" name rate (floor (length out) 2) (xv-hash out))))))

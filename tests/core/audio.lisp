;;;; audio.lisp - tests of the audio state's rules (src/core/audio/audio.lisp): resampling, the tables, envelopes, effects, events.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each rule against values worked out by hand from its definition: the
;;;; HOLD rule's frame counts (44100 frames to 48000 Hz give 48000), LINEAR's
;;;; values one frame late, a constant through every rule unchanged (the sinc's
;;;; phases each sum to 32768), the equal-power law's ends and middle, the
;;;; biquad's identity and a one-pole's step, the echo, an event queue's order.

(in-package :core)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (format t "FAIL ~A: got ~S, want ~S~%" label got want)))

(defun run-rs (in out interp frames)
  "the left outputs of FRAMES through a resampler from IN to OUT by INTERP"
  (let ((rs (make-aud-rs)) (outs nil))
    (aud-rs-set rs in out interp)
    (dolist (x frames) (aud-rs-feed (rs x (- x) l r) (declare (ignore r)) (push l outs)))
    (reverse outs)))

;; HOLD: the accumulator rule
(let ((rs (make-aud-rs)) (n 0))
  (aud-rs-set rs 44100 48000 (aud-code aud-interp hold))
  (dotimes (i 44100) (aud-rs-feed (rs i i l r) (setq n (+ n 1))))
  (check "hold: 44100 frames to 48000 Hz" n 48000))
(check "hold: 3 to 2, the frames that reach the sum" (run-rs 3 2 0 '(10 20 30 40 50 60)) '(20 30 50 60))
(check "hold: 2 to 3" (run-rs 2 3 0 '(10 20 30 40)) '(10 20 20 30 40 40))
;; equal rates: every rule the identity
(dotimes (k 5)
  (check (format nil "rule ~D at equal rates: the identity" k) (run-rs 44100 44100 k '(5 -7 300 0 1)) '(5 -7 300 0 1)))
;; LINEAR, one frame late: 4 to 6 Hz, positions 0, 2/3, 4/3, ...
(check "linear: 4 to 6" (run-rs 4 6 (aud-code aud-interp linear) '(0 600 1200 600 0)) '(0 0 200 600 1000 1000 600 200))
(check "linear: negative steps floor" (run-rs 2 3 2 '(0 -1 -2)) '(0 0 -1 -1 -2))
(check "nearest: 4 to 6" (run-rs 4 6 (aud-code aud-interp nearest) '(0 600 1200 600 0)) '(0 0 0 600 1200 1200 600 0))
;; a constant through every rule: unchanged once the history is full
(dolist (k '(1 2 4))
  (let ((outs (run-rs 44100 48000 k (make-list 40 :initial-element 1000))))
    (check (format nil "rule ~D: a constant 1000 out as 1000 past the history" k) (remove 1000 (nthcdr 10 outs)) nil)))
(check "gauss-spu: a constant 1000 out as 993 to 995 (the table sums to about 32640, and each product floors)"
       (remove-if (lambda (x) (<= 993 x 995)) (nthcdr 10 (run-rs 44100 48000 3 (make-list 40 :initial-element 1000)))) nil)
(check "sinc: every phase sums to 32768"
       (loop for p below 256 always (= 32768 (loop for k below 8 sum (aref *aud-sinc* (+ (* 8 p) k))))) t)
(check "sinc: phase 0 is the sample itself" (loop for k below 8 collect (aref *aud-sinc* k)) '(0 0 0 32768 0 0 0 0))
(check "gauss-spu: the table's sum at phases 0 and 128 (the SPU's own, not 32768)"
       (list (+ (aref *aud-gauss-spu* 255) (aref *aud-gauss-spu* 511) (aref *aud-gauss-spu* 256) (aref *aud-gauss-spu* 0))
             (+ (aref *aud-gauss-spu* 127) (aref *aud-gauss-spu* 383) (aref *aud-gauss-spu* 384) (aref *aud-gauss-spu* 128)))
       '(32640 32639))
;; the arithmetic
(check "q15 floors" (list (aud-q15 -1 16384) (aud-q15 1 16384) (aud-q15 -32768 32767)) '(-1 0 -32767))
(check "sat16" (list (aud-sat16 40000) (aud-sat16 -40000) (aud-sat16 12)) '(32767 -32768 12))
(check "f32 to s16: x 32767, truncated" (list (aud-f32-s16 1.0) (aud-f32-s16 -1.0) (aud-f32-s16 (/ 1.0 4096.0))
                                              (aud-f32-s16 2.0) (aud-f32-s16 -0.00001))
       '(32767 -32767 7 32767 0))
(check "the clock: the PS1's sample at 768 x 1000 cycles" (aud-clock-sample (* 768 1000) 33868800 44100) 1000)
(check "adpcm: filter 1 on 64" (aud-adpcm-predict 0 64 0 1) 60)
(check "adpcm: saturated" (aud-adpcm-predict 30000 32767 0 4) 32767)
;; envelopes and pan
(check "linear envelope: up to its target" (list (aud-env-linear 100 50 120) (aud-env-linear 100 -50 80) (aud-env-linear 0 8 100))
       '(120 80 8))
(check "exponential envelope: an eighth of the way" (aud-env-exp 0 32000 4096) 4000)
(check "equal power: left, middle, right"
       (list (aud-pan-gain 0 0) (aud-pan-gain 0 1) (aud-pan-gain 64 0) (aud-pan-gain 64 1) (aud-pan-gain 128 1))
       '(32767 0 23170 23170 32767))
;; effects
(let ((q (make-aud-biquad)))
  (check "biquad: b0 1.0 is the identity" (list (aud-biquad-step q 1234) (aud-biquad-step q -5)) '(1234 -5)))
(let ((q (make-aud-biquad :b0 8192 :b1 8192)))
  (check "biquad: a two-tap average" (list (aud-biquad-step q 100) (aud-biquad-step q 300) (aud-biquad-step q -301))
         '(50 200 -1)))
(check "one-pole: a quarter of the way" (aud-one-pole 0 1000 8192) 250)
(let ((d (make-aud-delay :len 2)))
  (check "echo: the sample two before, half back in, a quarter out"
         (loop for x in '(1000 0 0 0 0 0) collect (aud-echo-step d x 16384 8192))
         '(1000 0 250 0 125 0)))
;; events
(let ((q (make-aud-evq)) (seen nil))
  (aud-ev-post q 10 (aud-code aud-ev key-on) 3 0)
  (aud-ev-post q 12 (aud-code aud-ev pitch) 3 #x1000)
  (check "events: one stamped before the last refused" (aud-ev-post q 11 (aud-code aud-ev key-off) 3 0) 1)
  (aud-ev-due (q 9 op arg val) (push (list op arg val) seen))
  (check "events: none due at 9" seen nil)
  (aud-ev-due (q 12 op arg val) (push (list op arg val) seen))
  (check "events: both due at 12, in order" (reverse seen) (list (list 0 3 0) (list 2 3 #x1000)))
  (check "events: the queue empty, one refused" (list (aud-evq-n q) (aud-evq-refused q)) '(0 1)))

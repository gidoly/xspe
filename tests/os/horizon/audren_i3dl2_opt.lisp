;;;; audren_i3dl2_opt.lisp - Regression tests for Horizon AudRen DSP optimizations
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; Regression tests for src/os/horizon/service/audrdsp.lisp DSP optimizations:
;;   1) Negative Q14 truncation toward zero and exact non-dyadic float dry gain (no floor-shift, no dry-q loss)
;;   2) Exact float lp0/shelf IIR state decay with zero negative DC fixed point
;;   3) Full 14-line delay drain horizon scaling at 48/96/192 kHz
;;   4) *ai3-tail* param-update reset and queued-energy preservation when egain/lgain unmute
;;   5) Silent-block fast path zeroing distinct output channels once drained
;;   6) Hoisted ard-resample exact outputs across all three LUT buckets (#x8000, 36000, 48000) and qualities 0/1/2
;;   7) Silent-then-impulse after init: O(1) pointer advance prevents early.buf[max] write, 400 ms ghost echo,
;;      and allows clean re-entry to *ai3-tail* = 0
(in-package :os.horizon.service)

(defun opt-put-u32 (e off v)
  (let ((b (+ (* e ard-fx-p) off)))
    (setf (aref *ae-p* (+ b 0)) (ldb (byte 8 0) v)
          (aref *ae-p* (+ b 1)) (ldb (byte 8 8) v)
          (aref *ae-p* (+ b 2)) (ldb (byte 8 16) v)
          (aref *ae-p* (+ b 3)) (ldb (byte 8 24) v))))

(defun opt-put-f32 (e off f)
  (opt-put-u32 e off (core::f32-bits f)))

(defun opt-setup-i3dl2 (e rate room-hf ref-hf decay-time hf-ratio room refl-gain rev-gain diff refl-del rev-del dens dry)
  (ard-effect-zero e)
  (setf (aref *ae-type* e) ard-fx-i3dl2)
  (opt-put-u32 e #x14 rate)
  (opt-put-f32 e #x18 room-hf)
  (opt-put-f32 e #x1C ref-hf)
  (opt-put-f32 e #x20 decay-time)
  (opt-put-f32 e #x24 hf-ratio)
  (opt-put-f32 e #x28 room)
  (opt-put-f32 e #x2C refl-gain)
  (opt-put-f32 e #x30 rev-gain)
  (opt-put-f32 e #x34 diff)
  (opt-put-f32 e #x38 refl-del)
  (opt-put-f32 e #x3C rev-del)
  (opt-put-f32 e #x40 dens)
  (opt-put-f32 e #x44 dry)
  (ard-i3dl2-init e))

(defun opt-zero-buf (ch n)
  (let ((base (* ch n)))
    (dotimes (i n) (setf (aref *ard-buf* (+ base i)) 0.0))))

(defun opt-max-abs-buf (ch n)
  (let ((base (* ch n)) (mx 0.0))
    (dotimes (i n)
      (let ((a (abs (aref *ard-buf* (+ base i)))))
        (when (> a mx) (setq mx a))))
    mx))

(defun opt-check (name got want)
  (if (equal got want)
      (format t "ok: ~A~%" name)
      (format t "FAIL: ~A got ~S want ~S~%" name got want)))

(setf (aref *ard-on* 0) 1)
(setf (aref *ard-frame* 0) 240)
(setf (aref *ard-fin* 0) 0 (aref *ard-fin* 1) 1
      (aref *ard-fout* 0) 0 (aref *ard-fout* 1) 1)

;; ---- Test 1: Negative Q14 truncation toward zero + non-dyadic dry=0.8 precision ----
(format t "~%---- Test 1: negative truncation and non-dyadic dry gain~%")
(opt-check "init 48kHz muted wet"
           (opt-setup-i3dl2 0 48000 -100.0 5000.0 1.49 0.83 -10000.0 -10000.0 -10000.0 100.0 0.007 0.011 100.0 0.8)
           t)
(opt-zero-buf 0 240)
(opt-zero-buf 1 240)
(setf (aref *ard-buf* 0) -1.0
      (aref *ard-buf* 1) -3.0
      (aref *ard-buf* 2) 10000.0
      (aref *ard-buf* 3) -10000.0
      (aref *ard-buf* 4) 32767.0
      (aref *ard-buf* 5) -32767.0)
(ard-i3dl2-run 0 0 2)
(opt-check "dry=0.8 exact samples (no floor-shift, no dry-q loss)"
           (list (truncate (aref *ard-buf* 0))
                 (truncate (aref *ard-buf* 1))
                 (truncate (aref *ard-buf* 2))
                 (truncate (aref *ard-buf* 3))
                 (truncate (aref *ard-buf* 4))
                 (truncate (aref *ard-buf* 5)))
           '(0 -2 8000 -8000 26213 -26213))

;; ---- Test 2: Zero negative DC fixed point in lp0 and shelf after negative impulse ----
(format t "~%---- Test 2: lp0 and shelf decay without negative DC fixed point~%")
(opt-check "init 48kHz active reverb"
           (opt-setup-i3dl2 1 48000 -100.0 5000.0 0.25 0.83 -1000.0 -2602.0 200.0 100.0 0.007 0.011 100.0 0.0)
           t)
(opt-zero-buf 0 240)
(opt-zero-buf 1 240)
(setf (aref *ard-buf* 0) -16384.0 (aref *ard-buf* 240) -16384.0)
(ard-i3dl2-run 0 1 2)
(dotimes (f 600)
  (opt-zero-buf 0 240)
  (opt-zero-buf 1 240)
  (ard-i3dl2-run 0 1 2))
(opt-check "lp0 decayed to exact zero (no DC lock)" (= (aref *ai3-lp0* 1) 0.0) t)
(opt-check "shelf 0..3 decayed near zero (no DC lock)"
           (and (< (abs (aref *ai3-shelf* (+ 4 0))) 1.0)
                (< (abs (aref *ai3-shelf* (+ 4 1))) 1.0)
                (< (abs (aref *ai3-shelf* (+ 4 2))) 1.0)
                (< (abs (aref *ai3-shelf* (+ 4 3))) 1.0))
           t)
(opt-check "final silent frame output decayed below DC-lock floor"
           (and (< (opt-max-abs-buf 0 240) 50.0) (< (opt-max-abs-buf 1 240) 50.0))
           t)

;; ---- Test 3: Drain horizon scales with all 14 delay-line lengths at 96/192 kHz ----
(format t "~%---- Test 3: 14-line drain horizon scaling at 48/96/192 kHz~%")
(let ((d48 (ard-i3-drain-samples 1)))
  (opt-check "init 96kHz"
             (opt-setup-i3dl2 2 96000 -100.0 5000.0 1.49 0.83 -1000.0 -2602.0 200.0 100.0 0.007 0.011 100.0 0.8)
             t)
  (let ((d96 (ard-i3-drain-samples 2)))
    (opt-check "init 192kHz"
               (opt-setup-i3dl2 3 192000 -100.0 5000.0 1.49 0.83 -1000.0 -2602.0 200.0 100.0 0.007 0.011 100.0 0.8)
               t)
    (let ((d192 (ard-i3-drain-samples 3)))
      (opt-check "drain horizon grows with rate (>60k at 96kHz, >120k at 192kHz)"
                 (and (> d48 30000) (> d96 60000) (> d192 120000) (> d96 d48) (> d192 d96))
                 t))))

;; ---- Test 4: *ai3-tail* reset on param update + queued energy preserved while muted ----
(format t "~%---- Test 4: queued energy preservation and param-update tail reset~%")
(opt-check "init 48kHz muted early/late"
           (opt-setup-i3dl2 4 48000 -100.0 5000.0 1.49 0.83 -10000.0 -10000.0 -10000.0 100.0 0.020 0.020 100.0 0.0)
           t)
(opt-check "fresh init has tail=0" (aref *ai3-tail* 4) 0)
(opt-zero-buf 0 240)
(opt-zero-buf 1 240)
(setf (aref *ard-buf* 0) 16384.0 (aref *ard-buf* 240) 16384.0)
(ard-i3dl2-run 0 4 2)
(let ((full-drain (ard-i3-drain-samples 4)))
  (opt-check "impulse with muted gains still arms full drain tail" (aref *ai3-tail* 4) full-drain)
  ;; Run 3 silent frames while impulse travels through early line
  (dotimes (f 3)
    (opt-zero-buf 0 240)
    (opt-zero-buf 1 240)
    (ard-i3dl2-run 0 4 2))
  (opt-check "tail remains active while muted" (> (aref *ai3-tail* 4) 0) t)
  ;; Unmute gains via ard-i3dl2-params
  (opt-put-f32 4 #x28 -1000.0)
  (opt-put-f32 4 #x2C -200.0)
  (opt-put-f32 4 #x30 200.0)
  (ard-i3dl2-params 4)
  (opt-check "ard-i3dl2-params resets tail to full drain horizon" (aref *ai3-tail* 4) full-drain)
  ;; Run 20 silent frames and confirm live reverb tail emerges (non-zero!)
  (let ((peak 0.0))
    (dotimes (f 20)
      (opt-zero-buf 0 240)
      (opt-zero-buf 1 240)
      (ard-i3dl2-run 0 4 2)
      (let ((p (opt-max-abs-buf 0 240)))
        (when (> p peak) (setq peak p))))
    (opt-check "live reverb tail emerges after unmuting" (> peak 10.0) t)))

;; ---- Test 5: Silent-block fast path zeros distinct output channel when drained ----
(format t "~%---- Test 5: silent-block fast path distinct output zeroing~%")
(opt-check "init 48kHz fresh for fast path"
           (opt-setup-i3dl2 5 48000 -100.0 5000.0 1.49 0.83 -1000.0 -2602.0 200.0 100.0 0.007 0.011 100.0 0.8)
           t)
(setf (aref *ard-fin* 0) 0 (aref *ard-fin* 1) 1
      (aref *ard-fout* 0) 2 (aref *ard-fout* 1) 3)
(opt-zero-buf 0 240)
(opt-zero-buf 1 240)
(dotimes (i 240)
  (setf (aref *ard-buf* (+ (* 2 240) i)) 1234.0
        (aref *ard-buf* (+ (* 3 240) i)) -5678.0))
(ard-i3dl2-run 0 5 2)
(opt-check "fast path zeroed distinct out buffers"
           (and (= (opt-max-abs-buf 2 240) 0.0) (= (opt-max-abs-buf 3 240) 0.0))
           t)
(opt-check "fast path kept tail=0" (aref *ai3-tail* 5) 0)

;; ---- Test 6: Hoisted ard-resample exact outputs across all 3 LUT buckets and qualities 0/1/2 ----
(format t "~%---- Test 6: ard-resample exact outputs across LUT buckets (#x8000, 36000, 48000)~%")
(defun opt-run-resample (ratio quality)
  (dotimes (i 32) (setf (aref *ard-temp* i) (* i 100)))
  (setf (aref *ac-fraction* 0) 0)
  (ard-resample 0 ratio 0 4 quality)
  (list (truncate (aref *ard-buf* 0))
        (truncate (aref *ard-buf* 1))
        (truncate (aref *ard-buf* 2))
        (truncate (aref *ard-buf* 3))))

(opt-check "ard-resample q=2 ratio=#x8000" (opt-run-resample #x8000 2) '(0 100 200 300))
(opt-check "ard-resample q=2 ratio=36000"  (opt-run-resample 36000  2) '(0 100 200 300))
(opt-check "ard-resample q=2 ratio=48000"  (opt-run-resample 48000  2) '(0 100 300 400))
(opt-check "ard-resample q=0 ratio=#x8000" (opt-run-resample #x8000 0) '(99 199 299 398))
(opt-check "ard-resample q=0 ratio=36000"  (opt-run-resample 36000  0) '(100 209 319 429))
(opt-check "ard-resample q=0 ratio=48000"  (opt-run-resample 48000  0) '(100 246 393 539))
(opt-check "ard-resample q=1 ratio=#x8000" (opt-run-resample #x8000 1) '(300 399 499 599))
(opt-check "ard-resample q=1 ratio=36000"  (opt-run-resample 36000  1) '(300 409 519 629))
(opt-check "ard-resample q=1 ratio=48000"  (opt-run-resample 48000  1) '(300 446 593 739))

;; ---- Test 7: Silent-then-impulse after init (O(1) pointer advance prevents ghost echo) ----
(format t "~%---- Test 7: silent-then-impulse after init (no early.buf[max] ghost echo)~%")
(setf (aref *ard-fin* 0) 0 (aref *ard-fin* 1) 1
      (aref *ard-fout* 0) 0 (aref *ard-fout* 1) 1)
(opt-check "init 48kHz early-only reverb"
           (opt-setup-i3dl2 6 48000 -100.0 5000.0 0.5 0.83 -1000.0 -200.0 -10000.0 100.0 0.007 0.011 100.0 0.0)
           t)
(let* ((early (+ (* 6 14) 13))
       (ebase (aref *al-base* early))
       (emax (aref *al-max* early)))
  ;; Run 2 silent frames immediately after init (silent-block fast path must advance *al-in*/*al-out*)
  (dotimes (f 2)
    (opt-zero-buf 0 240)
    (opt-zero-buf 1 240)
    (ard-i3dl2-run 0 6 2))
  (opt-check "fast path advanced early *al-in* below *al-max*" (< (aref *al-in* early) emax) t)
  ;; Inject impulse at sample 0 of the next frame
  (opt-zero-buf 0 240)
  (opt-zero-buf 1 240)
  (setf (aref *ard-buf* 0) 16384.0 (aref *ard-buf* 240) 16384.0)
  (ard-i3dl2-run 0 6 2)
  (opt-check "early.buf[max] remains zero after impulse" (aref *ard-lines* (+ ebase emax)) 0)
  ;; Run 110 silent frames (26,400 samples > early.max=19,200 / 400 ms); verify early tail appears
  ;; then stays 0.0 past 400 ms (no ghost re-trigger)
  (let ((early-peak 0.0) (ghost-peak 0.0))
    (dotimes (f 110)
      (opt-zero-buf 0 240)
      (opt-zero-buf 1 240)
      (ard-i3dl2-run 0 6 2)
      (let ((p (opt-max-abs-buf 0 240)))
        (if (< f 20)
            (when (> p early-peak) (setq early-peak p))
            (when (>= f 60)
              (when (> p ghost-peak) (setq ghost-peak p))))))
    (opt-check "early reflections emerged cleanly" (> early-peak 10.0) t)
    (opt-check "no 400 ms ghost re-trigger past early.max" (= ghost-peak 0.0) t)
    (opt-check "early.buf[max] still zero past early.max" (aref *ard-lines* (+ ebase emax)) 0))
  ;; Drain remaining frames so *ai3-tail* cleanly re-enters 0
  (dotimes (f 200)
    (opt-zero-buf 0 240)
    (opt-zero-buf 1 240)
    (ard-i3dl2-run 0 6 2))
  (opt-check "cleanly re-entered *ai3-tail* = 0" (aref *ai3-tail* 6) 0))

;; Silent-on-pass Test 8: 6-channel I3DL2 hoisted delay-line cursors & LFE accumulation
(dotimes (c 6)
  (setf (aref *ard-fin* c) c (aref *ard-fout* c) c))
(unless (opt-setup-i3dl2 7 48000 -100.0 5000.0 0.5 0.83 -1000.0 -200.0 -100.0 100.0 0.007 0.011 100.0 0.5)
  (error "audren_i3dl2_opt: failed to init 6ch I3DL2 reverb"))
(dotimes (c 6)
  (opt-zero-buf c 240)
  (setf (aref *ard-buf* (* c 240)) 8192.0))
(ard-i3dl2-run 0 7 6)
(let ((l (* 7 14)) (lfe-peak 0.0) (ctr-peak 0.0))
  (dotimes (f 8)
    (dotimes (c 6) (opt-zero-buf c 240))
    (ard-i3dl2-run 0 7 6)
    (let ((p3 (opt-max-abs-buf 3 240))
          (p2 (opt-max-abs-buf 2 240)))
      (when (> p3 lfe-peak) (setq lfe-peak p3))
      (when (> p2 ctr-peak) (setq ctr-peak p2))))
  (unless (and (> lfe-peak 1.0) (> ctr-peak 1.0)
               (< (aref *al-in* (+ l 12)) (aref *al-max* (+ l 12)))
               (< (aref *al-out* (+ l 12)) (aref *al-max* (+ l 12))))
    (error "audren_i3dl2_opt: 6ch hoisted cursors failed (lfe=~A ctr=~A)" lfe-peak ctr-peak)))

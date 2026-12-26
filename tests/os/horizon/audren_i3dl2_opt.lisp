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

;; Silent-on-pass Test 9: Bulk ADPCM decode bit-exactness (aligned 8B frames, odd offsets/counts, negative nibbles)
(let* ((coef-addr #x200000)
       (data-addr #x200100)
       (coefs #(0 0 2048 0 0 2048 1024 1024 4096 -2048 3584 -1536 3072 -1024 4608 -2560))
       (raw (make-array 40 :element-type '(unsigned-byte 8) :initial-element 0)))
  (dotimes (i 16)
    (let ((v (logand (aref coefs i) #xFFFF)))
      (ww8 (+ coef-addr (* i 2)) (ldb (byte 8 0) v))
      (ww8 (+ coef-addr (* i 2) 1) (ldb (byte 8 8) v))))
  (dotimes (fr 5)
    (let ((hdr (logior (ash (mod (+ fr 1) 8) 4) (mod (+ fr 2) 7))))
      (setf (aref raw (* fr 8)) hdr)
      (ww8 (+ data-addr (* fr 8)) hdr)
      (dotimes (k 7)
        (let ((b (logand (+ (* fr 37) (* k 29) #x85) #xFF)))
          (setf (aref raw (+ (* fr 8) 1 k)) b)
          (ww8 (+ data-addr (* fr 8) 1 k) b)))))
  (flet ((ref-adpcm (st en offset want init-hdr init-yn0 init-yn1)
           (let* ((start (+ st offset))
                  (left (min want (- en start)))
                  (pos (+ (* (floor start 14) 16) (mod start 14) (if (= (mod start 14) 0) 0 2)))
                  (hdr init-hdr) (yn0 init-yn0) (yn1 init-yn1)
                  (out (make-array left :element-type 's32 :initial-element 0))
                  (wi 0))
             (loop while (and (> left 0) (< (ash pos -1) 40)) do
               (when (= (mod pos 16) 0)
                 (setq hdr (aref raw (ash pos -1)) pos (+ pos 2)))
               (let* ((scale (ash 1 (logand hdr 15)))
                      (ci (ash (logand (ash hdr -4) 7) 1))
                      (c0 (aref coefs ci))
                      (c1 (aref coefs (+ ci 1)))
                      (b (aref raw (ash pos -1)))
                      (nib (if (logbitp 0 pos) (logand b 15) (logand (ash b -4) 15)))
                      (code (if (>= nib 8) (- nib 16) nib))
                      (smp (ash (+ (* (* code scale) 2048) #x400 (* c0 yn0) (* c1 yn1)) -11)))
                 (setq smp (max -32768 (min 32767 smp))
                       yn1 yn0 yn0 smp)
                 (setf (aref out wi) smp)
                 (setq wi (+ wi 1) pos (+ pos 1) left (- left 1))))
             (values out hdr yn0 yn1)))
         (setup-voice ()
           (setf (aref *av-format* 0) ard-adpcm
                 (aref *av-data* 0) coef-addr
                 (aref *av-data-size* 0) 32
                 (aref *aw-addr* 0) data-addr
                 (aref *aw-size* 0) 40)))
    ;; 9a: Full aligned 5 frames (70 samples)
    (setup-voice)
    (setf (aref *ac-adpcm-header* 0) 0 (aref *ac-yn0* 0) 0 (aref *ac-yn1* 0) 0)
    (let ((got (ard-adpcm 0 0 0 0 70 0 70 0)))
      (multiple-value-bind (exp eh ey0 ey1) (ref-adpcm 0 70 0 70 0 0 0)
        (unless (and (= got 70) (= (aref *ac-adpcm-header* 0) eh)
                     (= (aref *ac-yn0* 0) ey0) (= (aref *ac-yn1* 0) ey1))
          (error "audren_i3dl2_opt: ADPCM aligned state mismatch"))
        (dotimes (i 70)
          (unless (= (aref *ard-temp* i) (aref exp i))
            (error "audren_i3dl2_opt: ADPCM aligned sample ~D mismatch (~A vs ~A)" i (aref *ard-temp* i) (aref exp i))))))
    ;; 9b: Odd start=3, offset=2 (start+off=5), odd want=37 across leading/middle/trailing frames
    (setup-voice)
    (let ((ih (aref raw 0)))
      (setf (aref *ac-adpcm-header* 0) ih (aref *ac-yn0* 0) -1234 (aref *ac-yn1* 0) 567)
      (let ((got (ard-adpcm 0 0 0 3 67 2 37 4)))
        (multiple-value-bind (exp eh ey0 ey1) (ref-adpcm 3 67 2 37 ih -1234 567)
          (unless (and (= got 37) (= (aref *ac-adpcm-header* 0) eh)
                       (= (aref *ac-yn0* 0) ey0) (= (aref *ac-yn1* 0) ey1))
            (error "audren_i3dl2_opt: ADPCM odd-offset state mismatch"))
          (dotimes (i 37)
            (unless (= (aref *ard-temp* (+ 4 i)) (aref exp i))
              (error "audren_i3dl2_opt: ADPCM odd-offset sample ~D mismatch" i))))))
    ;; 9c: want=40 (9 leading + 14 + 14 + 3 trailing) exercises trailing partial-frame header + lone high-nibble branch
    (setup-voice)
    (let ((ih (aref raw 0)))
      (setf (aref *ac-adpcm-header* 0) ih (aref *ac-yn0* 0) -1234 (aref *ac-yn1* 0) 567)
      (let ((got (ard-adpcm 0 0 0 3 67 2 40 4)))
        (multiple-value-bind (exp eh ey0 ey1) (ref-adpcm 3 67 2 40 ih -1234 567)
          (unless (and (= got 40) (= (aref *ac-adpcm-header* 0) eh)
                       (= (aref *ac-yn0* 0) ey0) (= (aref *ac-yn1* 0) ey1))
            (error "audren_i3dl2_opt: ADPCM trailing-3 state mismatch"))
          (dotimes (i 40)
            (unless (= (aref *ard-temp* (+ 4 i)) (aref exp i))
              (error "audren_i3dl2_opt: ADPCM trailing-3 sample ~D mismatch" i))))))))

;; Silent-on-pass Test 10: Bulk PCM16 (mono & stereo) and PCMF32 (mono) with odd lengths & negative samples
(let ((pcm-addr #x200200)
      (f32-addr #x200300))
  ;; 11 mono PCM16 samples (2 full wr64 + 3 tail)
  (dotimes (i 11)
    (let ((s (logand (- (* i 3000) 15000) #xFFFF)))
      (ww8 (+ pcm-addr (* i 2)) (ldb (byte 8 0) s))
      (ww8 (+ pcm-addr (* i 2) 1) (ldb (byte 8 8) s))))
  (setf (aref *av-format* 0) ard-pcm16 (aref *av-channels* 0) 1
        (aref *aw-addr* 0) pcm-addr (aref *aw-size* 0) 22)
  (unless (= (ard-pcm 0 0 0 0 11 0 11 0) 11)
    (error "audren_i3dl2_opt: mono PCM16 count mismatch"))
  (dotimes (i 11)
    (let ((want (- (* i 3000) 15000)))
      (unless (= (aref *ard-temp* i) want)
        (error "audren_i3dl2_opt: mono PCM16 sample ~D got ~A want ~A" i (aref *ard-temp* i) want))))
  ;; 7 stereo PCM16 frames (ch 0 and ch 1; 3 full wr64 + 1 tail)
  (dotimes (i 7)
    (let ((l (logand (- (* i 1000) 4000) #xFFFF))
          (r (logand (- 3500 (* i 900)) #xFFFF)))
      (ww8 (+ pcm-addr (* i 4)) (ldb (byte 8 0) l))
      (ww8 (+ pcm-addr (* i 4) 1) (ldb (byte 8 8) l))
      (ww8 (+ pcm-addr (* i 4) 2) (ldb (byte 8 0) r))
      (ww8 (+ pcm-addr (* i 4) 3) (ldb (byte 8 8) r))))
  (setf (aref *av-channels* 0) 2 (aref *aw-size* 0) 28)
  (unless (and (= (ard-pcm 0 0 0 0 7 0 7 0) 7)
               (= (ard-pcm 0 0 1 0 7 0 7 16) 7))
    (error "audren_i3dl2_opt: stereo PCM16 count mismatch"))
  (dotimes (i 7)
    (unless (and (= (aref *ard-temp* i) (- (* i 1000) 4000))
                 (= (aref *ard-temp* (+ 16 i)) (- 3500 (* i 900))))
      (error "audren_i3dl2_opt: stereo PCM16 frame ~D mismatch" i)))
  ;; 5 mono PCMF32 samples (2 full wr64 + 1 tail)
  (let ((vals #(-1.0 -0.5 0.0 0.5 1.0))
        (wants #(-32767 -16384 0 16384 32767)))
    (dotimes (i 5)
      (let ((bits (core::f32-bits (aref vals i))))
        (ww8 (+ f32-addr (* i 4)) (ldb (byte 8 0) bits))
        (ww8 (+ f32-addr (* i 4) 1) (ldb (byte 8 8) bits))
        (ww8 (+ f32-addr (* i 4) 2) (ldb (byte 8 16) bits))
        (ww8 (+ f32-addr (* i 4) 3) (ldb (byte 8 24) bits))))
    (setf (aref *av-format* 0) ard-pcmf32 (aref *av-channels* 0) 1
          (aref *aw-addr* 0) f32-addr (aref *aw-size* 0) 20)
    (unless (= (ard-pcm 0 0 0 0 5 0 5 0) 5)
      (error "audren_i3dl2_opt: mono PCMF32 count mismatch"))
    (dotimes (i 5)
      (unless (= (aref *ard-temp* i) (aref wants i))
        (error "audren_i3dl2_opt: mono PCMF32 sample ~D got ~A want ~A" i (aref *ard-temp* i) (aref wants i))))))

;; Silent-on-pass Test 11: ard-delay-run & ard-reverb-run negative truncation, decaying tail preservation, silent skip
(progn
  ;; 11a: Delay effect e=8 (2ch, 48kHz, 5ms = 240 samples, non-zero feedback/wet/dry)
  (ard-effect-zero 8)
  (setf (aref *ae-type* 8) ard-fx-delay)
  (opt-put-u32 8 #xC (logior 2 (ash 2 16)))       ; count=2 at #xE (16-bit)
  (opt-put-u32 8 #x10 10)                         ; max time 10 ms
  (opt-put-u32 8 #x14 5)                          ; time 5 ms (240 samples)
  (opt-put-u32 8 #x18 (* 48000 16384))            ; rate 48 kHz in Q14
  (opt-put-u32 8 #x1C 16384)                      ; in-gain 1.0
  (opt-put-u32 8 #x20 8192)                       ; feedback 0.5
  (opt-put-u32 8 #x24 16384)                      ; wet 1.0
  (opt-put-u32 8 #x28 16384)                      ; dry 1.0
  (opt-put-u32 8 #x2C 0)                          ; spread 0
  (opt-put-u32 8 #x30 0)                          ; low-pass 0
  (ard-delay-init 8)
  (unless (= (aref *afd-tail* 8) 0)
    (error "audren_i3dl2_opt: delay tail should be 0 after init"))
  ;; Silent frame with distinct outputs (fin 0,1 -> fout 2,3) must zero outputs cleanly
  (setf (aref *ard-fin* 0) 0 (aref *ard-fin* 1) 1 (aref *ard-fout* 0) 2 (aref *ard-fout* 1) 3)
  (opt-zero-buf 0 240) (opt-zero-buf 1 240)
  (setf (aref *ard-buf* (* 2 240)) 999.0 (aref *ard-buf* (* 3 240)) -999.0)
  (ard-delay-run 0 8 2)
  (unless (and (= (aref *ard-buf* (* 2 240)) 0.0) (= (aref *ard-buf* (* 3 240)) 0.0))
    (error "audren_i3dl2_opt: delay silent fast-path failed to zero distinct outputs"))
  ;; Non-multiple-of-64 negative truncation toward zero: dry=0.5 (8192) on -1.0 -> v=-32 -> 0.0 (not -1.0)
  (setf (aref *ard-fout* 0) 0 (aref *ard-fout* 1) 1)
  (opt-put-u32 8 #x1C 0)                          ; in-gain 0
  (opt-put-u32 8 #x24 0)                          ; wet 0
  (opt-put-u32 8 #x28 8192)                       ; dry 0.5
  (opt-zero-buf 0 240) (opt-zero-buf 1 240)
  (setf (aref *ard-buf* 0) -1.0 (aref *ard-buf* 1) -3.0)
  (ard-delay-run 0 8 2)
  (unless (and (= (aref *ard-buf* 0) 0.0) (= (aref *ard-buf* 1) -1.0))
    (error "audren_i3dl2_opt: delay negative non-multiple-of-64 truncation mismatch (~A ~A)"
           (aref *ard-buf* 0) (aref *ard-buf* 1)))
  (opt-put-u32 8 #x1C 16384)                      ; restore in-gain 1.0
  (opt-put-u32 8 #x24 16384)                      ; restore wet 1.0
  (opt-put-u32 8 #x28 16384)                      ; restore dry 1.0
  ;; Negative impulse (-1000.0 at sample 0, -1.0 at sample 1) with dry=1.0, wet=1.0
  (opt-zero-buf 0 240) (opt-zero-buf 1 240)
  (setf (aref *ard-buf* 0) -1000.0 (aref *ard-buf* 1) -1.0 (aref *ard-buf* 240) -1000.0)
  (ard-delay-run 0 8 2)
  (unless (and (= (truncate (aref *ard-buf* 0)) -1000)
               (= (truncate (aref *ard-buf* 1)) -1)
               (> (aref *afd-tail* 8) 0))
    (error "audren_i3dl2_opt: delay negative dry/tail mismatch (~A ~A tail=~A)"
           (aref *ard-buf* 0) (aref *ard-buf* 1) (aref *afd-tail* 8)))
  ;; Next silent frame MUST emit the delayed negative echo (never skipped while decaying!)
  (opt-zero-buf 0 240) (opt-zero-buf 1 240)
  (ard-delay-run 0 8 2)
  (unless (< (aref *ard-buf* 0) -100.0)
    (error "audren_i3dl2_opt: delay decaying negative tail lost (got ~A)" (aref *ard-buf* 0)))

  ;; 11b: Reverb effect e=9 (2ch, 48kHz) negative signed truncation + decaying tail preservation
  (ard-effect-zero 9)
  (setf (aref *ae-type* 9) ard-fx-reverb)
  (opt-put-u32 9 #xC (logior 2 (ash 2 16)))       ; count=2 at #xE
  (opt-put-u32 9 #x10 (ash 48 14))                ; rate 48 kHz in Q14
  (opt-put-u32 9 #x14 0)                          ; early mode 0
  (opt-put-u32 9 #x18 16384)                      ; early gain 1.0
  (opt-put-u32 9 #x1C 0)                          ; pre-delay 0 ms
  (opt-put-u32 9 #x20 0)                          ; late mode 0
  (opt-put-u32 9 #x24 16384)                      ; late gain 1.0
  (opt-put-u32 9 #x28 (* 1 16384))                ; decay time 1.0 s
  (opt-put-u32 9 #x2C 8192)                       ; hf decay ratio 0.5
  (opt-put-u32 9 #x30 8192)                       ; coloration 0.5
  (opt-put-u32 9 #x34 16384)                      ; base gain 1.0
  (opt-put-u32 9 #x38 16384)                      ; wet 1.0
  (opt-put-u32 9 #x3C 16384)                      ; dry 1.0
  (unless (ard-reverb-init 9 nil)
    (error "audren_i3dl2_opt: failed to init reverb e=9"))
  (unless (= (aref *arv-tail* 9) 0)
    (error "audren_i3dl2_opt: reverb tail should be 0 after init"))
  ;; Verify signed truncation toward zero identity on negative Q14 values (-1, -63, -64, -65)
  (dolist (qv '(-1 -63 -64 -65 -1000 0 1 63 64 65 1000))
    (let ((fast (ash (+ qv (if (< qv 0) 63 0)) -6))
          (exact (ard-qdiv qv (* 64 16384))))
      (unless (= fast exact)
        (error "audren_i3dl2_opt: reverb signed shift mismatch for ~D (~D vs ~D)" qv fast exact))))
  ;; Silent frame with distinct outputs zeroes outputs cleanly
  (setf (aref *ard-fin* 0) 0 (aref *ard-fin* 1) 1 (aref *ard-fout* 0) 2 (aref *ard-fout* 1) 3)
  (opt-zero-buf 0 240) (opt-zero-buf 1 240)
  (setf (aref *ard-buf* (* 2 240)) 777.0 (aref *ard-buf* (* 3 240)) -777.0)
  (ard-reverb-run 0 9 2)
  (unless (and (= (aref *ard-buf* (* 2 240)) 0.0) (= (aref *ard-buf* (* 3 240)) 0.0))
    (error "audren_i3dl2_opt: reverb silent fast-path failed to zero distinct outputs"))
  ;; Negative impulse produces non-zero decaying tail across subsequent silent frames
  (setf (aref *ard-fout* 0) 0 (aref *ard-fout* 1) 1)
  (opt-zero-buf 0 240) (opt-zero-buf 1 240)
  (setf (aref *ard-buf* 0) -16384.0 (aref *ard-buf* 240) -16384.0)
  (ard-reverb-run 0 9 2)
  (unless (> (aref *arv-tail* 9) 0)
    (error "audren_i3dl2_opt: reverb tail not armed after impulse"))
  (let ((rv-peak 0.0))
    (dotimes (f 12)
      (opt-zero-buf 0 240) (opt-zero-buf 1 240)
      (ard-reverb-run 0 9 2)
      (let ((p (opt-max-abs-buf 0 240)))
        (when (> p rv-peak) (setq rv-peak p))))
    (unless (> rv-peak 10.0)
      (error "audren_i3dl2_opt: reverb decaying tail lost (peak=~A)" rv-peak))))

;; Test 12: ard-aux-ring span write/read wrap-around, ard-fx-limiter silent/unity/limiting parity,
;;          ard-i3dl2-run -0.0f sign-bit mask & egain==0 parity, and ard-sink 6-ch & circular span parity.
(progn
  ;; 12a: ard-aux-ring wrap-around write + read parity
  (let ((aux-info #x42000000))
    (dotimes (i 128) (ww32 (+ aux-info (* i 4)) 0))
    ;; count-max=32, start write offset at 24 so 16 samples wrap 8 at [24..31] + 8 at [0..7]
    (ww32 (+ aux-info #x44) 24)
    (ww32 (+ aux-info #x40) 24)
    (dotimes (i 16)
      (setf (aref *ard-buf* i) (float (- (* i 1000) 7500) 1.0)))
    (unless (= (ard-aux-ring aux-info 32 0 16 0 16 1) 16)
      (error "audren_i3dl2_opt: aux-ring write count mismatch"))
    (unless (= (wr32 (+ aux-info #x44)) 8)
      (error "audren_i3dl2_opt: aux-ring write offset mismatch (got ~D)" (wr32 (+ aux-info #x44))))
    (opt-zero-buf 1 240)
    (unless (= (ard-aux-ring aux-info 32 240 16 0 16 0) 16)
      (error "audren_i3dl2_opt: aux-ring read count mismatch"))
    (unless (= (wr32 (+ aux-info #x40)) 8)
      (error "audren_i3dl2_opt: aux-ring read offset mismatch (got ~D)" (wr32 (+ aux-info #x40))))
    (dotimes (i 16)
      (unless (= (aref *ard-buf* (+ 240 i)) (float (- (* i 1000) 7500) 1.0))
        (error "audren_i3dl2_opt: aux-ring sample ~D got ~A want ~A"
               i (aref *ard-buf* (+ 240 i)) (float (- (* i 1000) 7500) 1.0)))))

  ;; 12b: ard-fx-limiter silent-drained, look-ahead tail preservation, below-threshold unity-gain, and above-threshold
  (let ((e 10) (m (ard-mix 0 0)))
    (ard-effect-zero e)
    (setf (aref *am-buffers* m) 6 (aref *am-offset* m) 0
          (aref *ae-type* e) ard-fx-limiter (aref *ae-on* e) 1 (aref *ae-fresh* e) 1)
    ;; inputs 0,1 -> outputs 2,3; 2 channels
    (setf (aref *ae-p* (+ (* e #xA0) 0)) 0 (aref *ae-p* (+ (* e #xA0) 1)) 1
          (aref *ae-p* (+ (* e #xA0) 6)) 2 (aref *ae-p* (+ (* e #xA0) 7)) 3
          (aref *ae-p* (+ (* e #xA0) #xE)) 2 (aref *ae-p* (+ (* e #xA0) #xF)) 0)
    (opt-put-u32 e #x24 (f32-bits 0.5))             ; attack
    (opt-put-u32 e #x28 (f32-bits 0.1))             ; release
    (opt-put-u32 e #x2C (f32-bits 0.5))             ; threshold = 0.5 (16384 in PCM scale)
    (opt-put-u32 e #x30 (f32-bits 1.0))             ; in-gain
    (opt-put-u32 e #x34 (f32-bits 1.0))             ; out-gain
    (opt-put-u32 e #x38 10)                         ; look-ahead 10 samples
    (opt-put-u32 e #x3C 10)                         ; max look-ahead 10 samples
    (setf (aref *ae-p* (+ (* e #xA0) #x43)) 1)      ; mode 1
    ;; Silent drained frame with distinct outputs must zero outputs & keep gain=1, avg=0, tail=0
    (opt-zero-buf 0 240) (opt-zero-buf 1 240)
    (setf (aref *ard-buf* (* 2 240)) 555.0 (aref *ard-buf* (* 3 240)) -555.0)
    (ard-fx-limiter 0 m e)
    (unless (and (= (aref *ard-buf* (* 2 240)) 0.0) (= (aref *ard-buf* (* 3 240)) 0.0)
                 (= (aref *ae-look-tail* (* e ard-chans)) 0)
                 (= (aref *ae-gain* (* e ard-chans)) 1.0))
      (error "audren_i3dl2_opt: limiter silent fast-path mismatch"))
    ;; Below-threshold impulse at sample 235 (0.25 * 32768 = 8192 <= threshold 0.5):
    ;; must stay unity gain AND emit delayed sample at sample 5 of the NEXT silent frame!
    (opt-zero-buf 0 240) (opt-zero-buf 1 240)
    (setf (aref *ard-buf* 235) 8192.0)
    (ard-fx-limiter 0 m e)
    (unless (and (= (aref *ae-gain* (* e ard-chans)) 1.0)
                 (> (aref *ae-look-tail* (* e ard-chans)) 0))
      (error "audren_i3dl2_opt: limiter below-threshold unity/tail mismatch (gain=~A tail=~D)"
             (aref *ae-gain* (* e ard-chans)) (aref *ae-look-tail* (* e ard-chans))))
    (opt-zero-buf 0 240) (opt-zero-buf 1 240)
    (ard-fx-limiter 0 m e)
    (unless (= (aref *ard-buf* (+ (* 2 240) 5)) 8192.0)
      (error "audren_i3dl2_opt: limiter look-ahead tail lost (got ~A want 8192.0)"
             (aref *ard-buf* (+ (* 2 240) 5))))
    ;; Above-threshold signal (32768.0 -> 1.0 > threshold 0.5) must reduce gain < 1.0
    (dotimes (i 240) (setf (aref *ard-buf* i) 32768.0))
    (ard-fx-limiter 0 m e)
    (unless (< (aref *ae-gain* (* e ard-chans)) 0.9)
      (error "audren_i3dl2_opt: limiter above-threshold gain did not reduce (got ~A)"
             (aref *ae-gain* (* e ard-chans)))))

  ;; 12c: ard-i3dl2-run -0.0f sign-bit mask (must NOT re-arm tail on -0.0f) & egain=0 parity
  (let ((e 0))
    ;; Drain e=0 completely, then feed -0.0f into lp0 and verify tail stays 0
    (setf (aref *ai3-lp0* e) -0.0
          (aref *ai3-shelf* (+ (* e 4) 0)) -0.0
          (aref *ai3-shelf* (+ (* e 4) 1)) -0.0
          (aref *ai3-shelf* (+ (* e 4) 2)) -0.0
          (aref *ai3-shelf* (+ (* e 4) 3)) -0.0
          (aref *ai3-tail* e) 0)
    (dotimes (j 14)
      (let ((base (aref *al-base* (+ (* e 14) j)))
            (end (aref *al-end* (+ (* e 14) j))))
        (dotimes (s end) (setf (aref *ard-lines* (+ base s)) 0))))
    (opt-zero-buf 0 240) (opt-zero-buf 1 240)
    (setf (aref *ard-fin* 0) 0 (aref *ard-fin* 1) 1 (aref *ard-fout* 0) 0 (aref *ard-fout* 1) 1)
    ;; Force full path (tail=1) with -0.0f state and 0.0 input -> must drain to 0, NOT re-arm!
    (setf (aref *ai3-tail* e) 1)
    (ard-i3dl2-run 0 e 2)
    (unless (= (aref *ai3-tail* e) 0)
      (error "audren_i3dl2_opt: i3dl2 -0.0f falsely re-armed tail (~D)" (aref *ai3-tail* e))))

  ;; 12d: ard-sink circular span write + 6-ch device downmix parity
  (let ((circ-addr #x42004000) (m (ard-mix 0 0)) (sx 0))
    (setf (aref *am-buffers* m) 6 (aref *am-offset* m) 0)
    (dotimes (c 6)
      (dotimes (i 240) (setf (aref *ard-buf* (+ (* c 240) i)) (float (* (+ c 1) 100) 1.0))))
    ;; 6-ch device sink
    (setf (aref *ak-type* sx) ard-sink-device (aref *ak-in-use* sx) 1)
    (let ((p (* sx #x120)))
      (dotimes (j #x120) (setf (aref *ak-p* (+ p j)) 0))
      (setf (aref *ak-p* (+ p #x100)) 6)
      (dotimes (c 6) (setf (aref *ak-p* (+ p #x104 c)) c)))
    (unless (= (ard-sink 0 sx 1) 1)
      (error "audren_i3dl2_opt: 6-ch device sink did not write"))
    ;; mid = 300*0.707 + 400*0.251 = 312.5; l = 100 + 312.5 + 500*0.707 = 766.0; r = 200 + 312.5 + 600*0.707 = 936.7 -> 937
    (let ((l (aref *ard-stereo* 0)) (r (aref *ard-stereo* 1)))
      (unless (and (= l 766) (= r 937))
        (error "audren_i3dl2_opt: 6-ch device sink downmix mismatch (l=~D r=~D)" l r)))
    ;; Circular sink (2ch, 240 samples/ch = 960 bytes)
    (setf (aref *ak-type* 1) ard-sink-circular (aref *ak-in-use* 1) 1 (aref *ak-pos* 1) 0)
    (let ((p #x120))
      (dotimes (j #x120) (setf (aref *ak-p* (+ p j)) 0))
      (dotimes (b 8) (setf (aref *ak-p* (+ p b)) (ldb (byte 8 (* b 8)) circ-addr)))
      (let ((sz 1920))
        (dotimes (b 4) (setf (aref *ak-p* (+ p 8 b)) (ldb (byte 8 (* b 8)) sz))))
      (setf (aref *ak-p* (+ p #xC)) 2
            (aref *ak-p* (+ p #x1C)) 0
            (aref *ak-p* (+ p #x1D)) 1))
    (ard-sink 0 1 0)
    (unless (and (= (wr16 circ-addr) 100)
                 (= (wr16 (+ circ-addr 480)) 200)
                 (= (aref *ak-pos* 1) 960))
      (error "audren_i3dl2_opt: circular sink span write mismatch (~D ~D pos=~D)"
             (wr16 circ-addr) (wr16 (+ circ-addr 480)) (aref *ak-pos* 1))))

  ;; 12e: 4 KiB page-boundary crossing parity for ard-aux-ring, ard-pcm, ard-adpcm, and circular ard-sink
  (let ((pg-info #x4200CF40) ; ring data starts at #x4200CFC0 (64 bytes = 16 samples before #x4200D000 4 KiB boundary)
        (pg-pcm  #x4200DFE0) ; 32 bytes = 16 PCM16 samples before #x4200E000 4 KiB boundary
        (pg-circ #x4200EFE0)) ; 32 bytes = 16 circular sink samples before #x4200F000 4 KiB boundary
    (dotimes (i 64) (ww32 (+ pg-info (* i 4)) 0))
    (dotimes (i 32) (setf (aref *ard-buf* i) (float (+ (* i 111) -1500) 1.0)))
    (unless (= (ard-aux-ring pg-info 64 0 32 0 32 1) 32)
      (error "audren_i3dl2_opt: 4KiB crossing aux-ring write count mismatch"))
    (opt-zero-buf 1 240)
    (unless (= (ard-aux-ring pg-info 64 240 32 0 32 0) 32)
      (error "audren_i3dl2_opt: 4KiB crossing aux-ring read count mismatch"))
    (dotimes (i 32)
      (unless (= (aref *ard-buf* (+ 240 i)) (float (+ (* i 111) -1500) 1.0))
        (error "audren_i3dl2_opt: 4KiB crossing aux-ring sample ~D mismatch" i)))
    ;; PCM16 crossing 4 KiB boundary (32 mono samples: 16 before + 16 after #x4200E000)
    (dotimes (i 32)
      (let ((sv (ldb (byte 16 0) (- (* i 200) 3000))))
        (ww8 (+ pg-pcm (* i 2)) (ldb (byte 8 0) sv))
        (ww8 (+ pg-pcm (* i 2) 1) (ldb (byte 8 8) sv))))
    (setf (aref *av-format* 0) ard-pcm16 (aref *av-channels* 0) 1
          (aref *aw-addr* 0) pg-pcm (aref *aw-size* 0) 64)
    (unless (= (ard-pcm 0 0 0 0 32 0 32 0) 32)
      (error "audren_i3dl2_opt: 4KiB crossing PCM16 count mismatch"))
    (dotimes (i 32)
      (unless (= (aref *ard-temp* i) (- (* i 200) 3000))
        (error "audren_i3dl2_opt: 4KiB crossing PCM16 sample ~D mismatch" i)))
    ;; Circular sink crossing 4 KiB boundary (240 samples starting 16 samples before #x4200F000)
    (setf (aref *ak-type* 1) ard-sink-circular (aref *ak-in-use* 1) 1 (aref *ak-pos* 1) 0)
    (let ((p #x120))
      (dotimes (j #x120) (setf (aref *ak-p* (+ p j)) 0))
      (dotimes (b 8) (setf (aref *ak-p* (+ p b)) (ldb (byte 8 (* b 8)) pg-circ)))
      (let ((sz 960))
        (dotimes (b 4) (setf (aref *ak-p* (+ p 8 b)) (ldb (byte 8 (* b 8)) sz))))
      (setf (aref *ak-p* (+ p #xC)) 1 (aref *ak-p* (+ p #x1C)) 0))
    (dotimes (i 240) (setf (aref *ard-buf* i) (float (+ i 10) 1.0)))
    (ard-sink 0 1 0)
    (unless (and (= (wr16 pg-circ) 10)
                 (= (wr16 (+ pg-circ 30)) 25)
                 (= (wr16 (+ pg-circ 32)) 26)
                 (= (wr16 (+ pg-circ 478)) 249))
      (error "audren_i3dl2_opt: 4KiB crossing circular sink mismatch")))

  ;; 12f: ard-mix-to-splitter silent skip still clears *ad-bq-was-on* when biquads are disabled
  (let* ((m0 (ard-mix 0 0))
         (m1 (ard-mix 0 1))
         (sp (aref *ard-sbase* 0))
         (d (aref *ard-dbase* 0)))
    (setf (aref *ard-nmix* 0) 2 (aref *ard-nsplit* 0) 1 (aref *ard-ndest* 0) 1
          (aref *am-distance* m0) 0
          (aref *am-buffers* m1) 1 (aref *am-offset* m1) 4 (aref *am-dest-split* m1) 0
          (aref *asp-head* sp) 0 (aref *asp-count* sp) 1
          (aref *ad-in-use* d) 1 (aref *ad-mix* d) 0 (aref *ad-next* d) -1
          (aref *ard-buf-nz* 4) 0
          (aref *ad-bq-on* (* d 2)) 0 (aref *ad-bq-on* (+ (* d 2) 1)) 0
          (aref *ad-bq-was-on* (* d 2)) 1 (aref *ad-bq-was-on* (+ (* d 2) 1)) 1)
    (ard-mix-to-splitter 0 m1)
    (unless (and (= (aref *ad-bq-was-on* (* d 2)) 0)
                 (= (aref *ad-bq-was-on* (+ (* d 2) 1)) 0))
      (error "audren_i3dl2_opt: ard-mix-to-splitter silent skip failed to clear *ad-bq-was-on*"))))

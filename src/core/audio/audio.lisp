;;;; audio.lisp - the abstract audio state: one model of sound for every machine and every audio host.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The audio counterpart of src/core/gfx.lisp. A machine's sound hardware or its
;;;; system's audio library (the PS1's SPU, the Game Boy's APU, Horizon's
;;;; audren, the PS3's cellAudio) is described by what it puts into one audio
;;;; state, and each audio host lowers that state: the reference host on the
;;;; CPU (the Lisp below and src/lib/audout.lisp, the per-sample loops as
;;;; described loops), an OS mixer (SDL 3's streams, tools/ctil/resolute/
;;;; unix), a DMA ring (the Sound Blaster 16 of the DOS resolute, docs/audio.md).
;;;; It is in the core because machines and hosts share it, as the graphics
;;;; state is: docs/audio.md is the model in prose.
;;;;
;;;; What the state describes:
;;;;
;;;; - Voices: a sample source (a format of AUD-FORMAT, decoded by core where
;;;;   it is a core format: PCM widths, f32, SPU-ADPCM and XA-ADPCM), a loop
;;;;   (start, end, a flag to repeat), a pitch as a step of the voice clock
;;;;   with a named interpolation (AUD-INTERP), an envelope (AUD-ENV: linear
;;;;   and exponential segments, the PS SPU's ADSR law, the Game Boy's step
;;;;   envelope), a volume per side with its pan law (AUD-PAN), a bus.
;;;;   DEFAUDBANK makes a chip's bank of them, the core fields first.
;;;; - Buses: sums of voices with a level and a clamp rule (AUD-CLAMP), and
;;;;   effects as described operations (AUD-FX): a one-pole and a biquad
;;;;   filter, a delay and an echo, reverb as a chip's network (the PS1's SPU: a voice
;;;;   of DEFVOICE, sys/ps1; I3DL2's parameters, not rendered yet).
;;;; - Streams: frames at a rate, the simplest producer: lib's AUDIO-PUT is
;;;;   one, a 48 kHz stereo f32 stream.
;;;; - The output: its rate, channels, period and ring are the host's choice
;;;;   (src/lib/audout.lisp), not a constant of the machine. The resampling
;;;;   from the state's own clock to the host's rate is the last stage,
;;;;   described here exactly (AUD-RS-FEED), so two hosts that run it give the
;;;;   same frames; a host that lowers it to its own resampler (SDL 3's) is
;;;;   checked against it within a stated tolerance (tests/audio).
;;;;
;;;; Time. The state has one clock, the voice clock: the machine's mix rate
;;;; (the PS1's 44100 Hz, a sample every 768 CPU cycles). Sample index S of
;;;; that clock is the machine's time T (in its cycles at HZ) as
;;;; S = floor(T * rate / HZ) (AUD-CLOCK-SAMPLE). An event (a key on or off, a
;;;; parameter's change) is stamped with the sample it takes effect at: it
;;;; applies before that sample is made (AUD-EV-POST, AUD-EV-DUE). A machine
;;;; whose sound reads back what it played (the SPU's ENVX, ENDX, the capture
;;;; buffers and the reverb's writes to its RAM) renders in step with its
;;;; clock, on its own thread: such a state lowers only on the reference host,
;;;; and only its output stage and the streams after it lower elsewhere.
;;;;
;;;; Exactness. Every rule here is integer arithmetic with its rounding named
;;;; (AUD-Q15 floors: an arithmetic shift), or single-float arithmetic in a
;;;; stated order with no contraction (AUD-F32-S16). So two hosts that run
;;;; the rules give bit-identical frames; tables (the Gaussian, the sinc, the
;;;; pan law) are constants baked at transpile time.
;;;;
;;;; Enumerations are canonical: DEFAUDENUM numbers its names from 0,
;;;; (aud-code kind name) is a name's code at transpile time.

(in-package :core)

;;; ---- enumerations ---------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *aud-enums* nil "((kind name ...) ...): the audio state's enumerations, codes by position")
  (defun aud-enum-code (kind name)
    (let ((names (cdr (assoc (symbol-name kind) *aud-enums* :key #'symbol-name :test #'string=))))
      (unless names (error "unknown audio enumeration ~S" kind))
      (or (position (symbol-name name) names :key #'symbol-name :test #'string=)
          (error "~S is not an audio ~S" name kind)))))

(defmacro defaudenum (kind &rest names)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setq *aud-enums* (append (remove ',kind *aud-enums* :key #'car) (list '(,kind ,@names))))
     ',kind))

(defmacro aud-code (kind name)
  "the canonical code of NAME of the audio enumeration KIND"
  (aud-enum-code kind name))

;; a voice's or a stream's samples: PCM of each width and order, f32, the ADPCM kinds core decodes, a held level
;; (a source whose value changes at events, as the PSG's channels: the output samples it, AUD-RS-HOLD-TICKS)
(defaudenum aud-format s16le s16be s8 u8 s32le f32le f32be spu-adpcm xa-adpcm level)
;; how a value between two samples is made (AUD-RS-FEED): HOLD the last sample by the accumulator rule, NEAREST
;; the nearer, LINEAR, GAUSS-SPU the PS SPU's 4-point Gaussian, SINC the 8-tap windowed sinc
(defaudenum aud-interp hold nearest linear gauss-spu sinc)
;; an envelope's segment law: LINEAR (AUD-ENV-LINEAR), EXPONENTIAL (AUD-ENV-EXP), SPU-ADSR the PS SPU's rate law
;; (dev/audio/spu ENV-STEP), PSG-STEP the Game Boy's 4-bit step (dev/audio/psg)
(defaudenum aud-env none linear exponential spu-adsr psg-step)
;; a volume's law: Q15-PAIR a Q15 gain a side (AUD-Q15), EQUAL-POWER a pan position through AUD-PAN-GAIN
(defaudenum aud-pan q15-pair equal-power)
;; what a bus does past its range: saturate to 16 or 32 bits, wrap to 16, nothing (f32)
(defaudenum aud-clamp sat16 sat32 wrap16 none)
;; effects
(defaudenum aud-fx none one-pole biquad delay echo reverb-spu reverb-i3dl2)
;; events, stamped with the sample they take effect at
(defaudenum aud-ev key-on key-off pitch volume-l volume-r envelope gain)

;;; ---- the arithmetic -------------------------------------------------------------------------------

(defmacro aud-sat16 (x)
  "X saturated to a signed 16-bit sample"
  (let ((s (gensym "X")))
    `(let ((,s ,x)) (cond ((< ,s -32768) -32768) ((> ,s 32767) 32767) (t ,s)))))

(defmacro aud-q15 (x g)
  "X times the Q15 gain G, floored (an arithmetic shift): the chips' multiply"
  `(ash (* ,x ,g) -15))

(defun aud-f32-s16 (x)
  "an f32 sample of -1 to 1 to s16, the rule of an f32 source: x * 32767 in single precision, truncated toward
   zero, saturated (the platform's rule before the audio state, kept so AUDIO-PUT's machines give the same frames)"
  (declare (type single-float x))
  (let ((y (* x 32767.0)))
    (declare (type single-float y))
    (cond ((> y 32767.0) 32767)
          ((< y -32768.0) -32768)
          (t (truncate y)))))

;; an s16 sample to the 8-bit formats a host's ring may have (an 8-bit Sound Blaster's u8): its high byte, floored
;; (an arithmetic shift), and for u8 offset by 128 (unsigned, silence 128)
(defmacro aud-s16-s8 (x) "an s16 sample to s8: x >> 8, floored" `(ash ,x -8))
(defmacro aud-s16-u8 (x) "an s16 sample to u8: (x >> 8) + 128" `(+ (ash ,x -8) 128))

(defun aud-clock-sample (cycles hz rate)
  "the voice clock's sample at the machine's time CYCLES of a clock of HZ, for a state at RATE"
  (declare (type u64 cycles) (type u32 hz rate))
  (floor (* cycles rate) hz))

;;; ---- interpolation tables -------------------------------------------------------------------------

;; [PSXSPX] "4-Point Gaussian Interpolation": the 512 entries of the PS SPU's table
(declaim (type (simple-array (signed-byte 32) (512)) *aud-gauss-spu*))
(defparameter *aud-gauss-spu*
  (make-array 512 :element-type '(signed-byte 32) :initial-contents '(
    -1 -1 -1 -1 -1 -1 -1 -1 -1 -1 -1 -1 -1 -1 -1 -1
    0 0 0 0 0 0 0 1 1 1 1 2 2 2 3 3
    3 4 4 5 5 6 7 7 8 9 9 10 11 12 13 14
    15 16 17 18 19 21 22 24 25 27 28 30 32 33 35 37
    39 41 44 46 48 51 53 56 58 61 64 67 70 73 77 80
    84 87 91 95 99 103 107 111 116 120 125 130 135 140 145 150
    156 161 167 173 179 186 192 199 205 212 219 227 234 242 250 257
    266 274 283 291 300 309 319 328 338 348 358 369 379 390 401 412
    424 436 448 460 473 485 498 512 525 539 553 567 582 597 612 627
    643 659 675 692 708 726 743 761 779 797 816 835 854 874 894 914
    935 956 977 999 1020 1043 1066 1089 1112 1136 1160 1184 1209 1234 1260 1286
    1312 1339 1366 1394 1422 1450 1479 1508 1537 1567 1598 1628 1660 1691 1723 1756
    1789 1822 1856 1890 1924 1959 1995 2031 2067 2104 2141 2179 2217 2256 2295 2334
    2374 2415 2456 2497 2539 2582 2624 2668 2712 2756 2801 2846 2892 2938 2985 3032
    3079 3128 3176 3225 3275 3325 3376 3427 3479 3531 3584 3637 3691 3745 3799 3855
    3910 3967 4023 4081 4138 4197 4255 4315 4374 4435 4495 4557 4619 4681 4744 4807
    4871 4935 5000 5065 5131 5197 5264 5332 5399 5468 5536 5606 5676 5746 5817 5888
    5959 6032 6104 6177 6251 6325 6400 6475 6550 6626 6702 6779 6856 6934 7012 7091
    7170 7249 7329 7409 7490 7571 7653 7735 7817 7900 7983 8066 8150 8234 8319 8404
    8489 8575 8661 8748 8834 8922 9009 9097 9185 9273 9362 9451 9541 9630 9720 9811
    9901 9992 10083 10174 10266 10358 10450 10542 10635 10727 10820 10913 11007 11100 11194 11288
    11382 11476 11571 11665 11760 11855 11950 12045 12140 12236 12331 12427 12522 12618 12714 12809
    12905 13001 13097 13193 13289 13385 13481 13577 13673 13769 13865 13961 14056 14152 14248 14343
    14439 14534 14630 14725 14820 14915 15010 15104 15199 15293 15387 15481 15575 15669 15762 15855
    15948 16041 16133 16226 16317 16409 16500 16592 16682 16773 16863 16953 17042 17131 17220 17308
    17396 17484 17571 17658 17744 17830 17916 18001 18086 18170 18254 18337 18420 18502 18584 18665
    18746 18826 18905 18985 19063 19141 19219 19295 19372 19447 19522 19597 19671 19744 19816 19888
    19959 20030 20100 20169 20238 20306 20373 20439 20505 20570 20634 20698 20760 20822 20884 20944
    21004 21063 21121 21178 21235 21290 21345 21399 21452 21505 21556 21607 21657 21706 21754 21801
    21848 21893 21938 21982 22025 22066 22107 22148 22187 22225 22262 22299 22334 22369 22402 22435
    22467 22498 22527 22556 22584 22611 22637 22662 22686 22709 22731 22752 22772 22791 22809 22826
    22842 22857 22872 22885 22897 22908 22918 22927 22935 22942 22948 22953 22957 22960 22962 22963  )))

(defmacro aud-gauss4 (g s0 s1 s2 s3)
  "the PS SPU's 4-point Gaussian interpolation at the 8-bit phase G of four samples (S3 the newest): each product
   floored /32768, then summed ([PSXSPX] \"4-Point Gaussian Interpolation\"); not saturated"
  `(+ (ash (* (aref *aud-gauss-spu* (- 255 ,g)) ,s0) -15)
      (ash (* (aref *aud-gauss-spu* (- 511 ,g)) ,s1) -15)
      (ash (* (aref *aud-gauss-spu* (+ 256 ,g)) ,s2) -15)
      (ash (* (aref *aud-gauss-spu* ,g) ,s3) -15)))

;; The sinc rule: 8 taps, 256 phases, Q15. Tap K of phase P weighs the sample K - 3 frames from the point
;; between taps 3 and 4 at P/256: sinc(d) times a Blackman window over -4..4 [SMITH-DSP, "Windowed-Sinc Filters"],
;; each phase scaled so its taps sum to 32768 exactly (the rounding's rest on its largest tap), so a constant
;; passes unchanged. The cut-off is the input's Nyquist: for upsampling (a host rate above the state's); a host
;; that downsamples with it aliases. Computed at transpile time, a constant of every host.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun aud-sinc-phase (p)
    (let* ((pi1 3.141592653589793d0)
           (raw (loop for k below 8
                      collect (let* ((d (- (- k 3) (/ p 256d0)))
                                     (s (if (< (abs d) 1d-12) 1d0 (/ (sin (* pi1 d)) (* pi1 d))))
                                     (w (if (>= (abs d) 4d0) 0d0
                                            (+ 0.42d0 (* 0.5d0 (cos (/ (* pi1 d) 4d0))) (* 0.08d0 (cos (/ (* pi1 d) 2d0)))))))
                                (* s w))))
           (sum (reduce #'+ raw))
           (q (mapcar (lambda (x) (round (* 32768d0 (/ x sum)))) raw))
           (rest (- 32768 (reduce #'+ q)))
           (big (position (reduce #'max q) q)))
      (setf (nth big q) (+ (nth big q) rest))
      q))
  (defun aud-sinc-table () (loop for p below 256 append (aud-sinc-phase p))))

(defmacro aud-sinc-literal ()
  `(make-array 2048 :element-type '(signed-byte 32) :initial-contents ',(aud-sinc-table)))
(declaim (type (simple-array (signed-byte 32) (2048)) *aud-sinc*))
(defparameter *aud-sinc* (aud-sinc-literal))

;; Phases 1..255 of *AUD-SINC* all fit in signed 16-bit (phase 0 is exact identity: tap 3 = 32768).
;; Using s16 taps lets 8-tap accumulation stay in native 64-bit integer arithmetic without 128-bit fallback.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun aud-sinc16-table ()
    (loop for p below 256 append (if (= p 0) (list 0 0 0 0 0 0 0 0) (aud-sinc-phase p)))))
(defmacro aud-sinc16-literal ()
  `(make-array 2048 :element-type '(signed-byte 16) :initial-contents ',(aud-sinc16-table)))
(declaim (type (simple-array (signed-byte 16) (2048)) *aud-sinc16*))
(defparameter *aud-sinc16* (aud-sinc16-literal))

;;; ---- envelopes and volumes ------------------------------------------------------------------------

(defun aud-env-linear (level rate target)
  "a linear segment's step: LEVEL moved by RATE (signed, a Q15 level a sample), not past TARGET"
  (declare (type s32 level rate target))
  (let ((l (+ level rate)))
    (declare (type s32 l))
    (cond ((and (>= rate 0) (> l target)) target)
          ((and (< rate 0) (< l target)) target)
          (t l))))

(defun aud-env-exp (level target k)
  "an exponential segment's step: LEVEL moved toward TARGET by K/32768 of the distance, floored; it ends where
   the step is 0 (the caller then takes TARGET)"
  (declare (type s32 level target k))
  (+ level (aud-q15 (- target level) k)))

;; the equal-power pan law: entry P (0 left .. 128 right) is round(32767 cos(P pi / 256)); the right side's gain
;; is entry 128 - P
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun aud-pan-table ()
    (loop for p from 0 to 128 collect (round (* 32767 (cos (/ (* 3.141592653589793d0 p) 256d0)))))))
(defmacro aud-pan-literal ()
  `(make-array 129 :element-type '(signed-byte 32) :initial-contents ',(aud-pan-table)))
(declaim (type (simple-array (signed-byte 32) (129)) *aud-pan*))
(defparameter *aud-pan* (aud-pan-literal))

(defun aud-pan-gain (p side)
  "the equal-power law's Q15 gain of SIDE (0 left, 1 right) at pan position P (0 left .. 128 right)"
  (declare (type u32 p side))
  (let ((q (min p 128)))
    (aref *aud-pan* (if (= side 0) q (- 128 q)))))

;;; ---- effects --------------------------------------------------------------------------------------

(defun aud-one-pole (y x a)
  "a one-pole low-pass: the last output Y moved toward the input X by the Q15 coefficient A, floored"
  (declare (type s32 y x a))
  (+ y (aud-q15 (- x y) a)))

;; a biquad (direct form I): Q14 coefficients, the products summed in 64 bits, floored /16384 [RBJ-EQ]
(defstruct (aud-biquad (:conc-name aud-bq-))
  (b0 16384 :type s32) (b1 0 :type s32) (b2 0 :type s32) (a1 0 :type s32) (a2 0 :type s32)
  (x1 0 :type s32) (x2 0 :type s32) (y1 0 :type s32) (y2 0 :type s32))

(defun aud-biquad-step (q x)
  "the biquad Q a sample: the input X -> the output, saturated to 32 bits"
  (declare (type aud-biquad q) (type s32 x))
  (let* ((acc (- (+ (* (aud-bq-b0 q) x) (* (aud-bq-b1 q) (aud-bq-x1 q)) (* (aud-bq-b2 q) (aud-bq-x2 q)))
                 (* (aud-bq-a1 q) (aud-bq-y1 q)) (* (aud-bq-a2 q) (aud-bq-y2 q))))
         (y (ash acc -14)))
    (declare (type s64 acc y))
    (setq y (cond ((< y -2147483648) -2147483648) ((> y 2147483647) 2147483647) (t y)))
    (setf (aud-bq-x2 q) (aud-bq-x1 q) (aud-bq-x1 q) x (aud-bq-y2 q) (aud-bq-y1 q) (aud-bq-y1 q) y)
    y))

;; a delay line of up to 65536 samples, and the echo over it: out = in + delayed * mix, the line takes
;; in + delayed * feedback (each Q15, floored, saturated to 16 bits)
(defstruct (aud-delay (:conc-name aud-dl-))
  (buf (make-array 65536 :element-type '(signed-byte 16) :initial-element 0) :type (simple-array (signed-byte 16) (65536)))
  (len 1 :type u32) (at 0 :type u32))

(defun aud-delay-step (d x)
  "the delay line D a sample: X in -> the sample LEN samples before"
  (declare (type aud-delay d) (type s32 x))
  (let ((y (aref (aud-dl-buf d) (aud-dl-at d))))
    (setf (aref (aud-dl-buf d) (aud-dl-at d)) (aud-sat16 x))
    (setf (aud-dl-at d) (if (>= (+ (aud-dl-at d) 1) (aud-dl-len d)) 0 (+ (aud-dl-at d) 1)))
    y))

(defun aud-echo-step (d x feedback mix)
  "an echo over the delay line D: X in -> X plus the delayed sample times MIX; the line takes X plus it times
   FEEDBACK"
  (declare (type aud-delay d) (type s32 x feedback mix))
  (let* ((at (aud-dl-at d)) (dl (aref (aud-dl-buf d) at)))
    (declare (type s32 dl))
    (aud-delay-step d (+ x (aud-q15 dl feedback)))
    (aud-sat16 (+ x (aud-q15 dl mix)))))

;; I3DL2 [I3DL2]: the listener's reverb as the Xbox's DirectSound and OpenAL's EFX give it. The parameters are
;; described (millibels, seconds, percent, Hz); no network renders them yet: a machine that asks for one is
;; refused with this name (AUD-I3DL2-REFUSED), not given a silent wrong reverb.
(defstruct (aud-i3dl2 (:conc-name aud-i3-))
  (room -1000 :type s32) (room-hf -100 :type s32) (room-rolloff 0.0 :type single-float)
  (decay-time 1.49 :type single-float) (decay-hf-ratio 0.83 :type single-float)
  (reflections -2602 :type s32) (reflections-delay 0.007 :type single-float)
  (reverb 200 :type s32) (reverb-delay 0.011 :type single-float)
  (diffusion 100.0 :type single-float) (density 100.0 :type single-float) (hf-reference 5000.0 :type single-float))
(defconstant aud-i3dl2-refused 1)

;;; ---- voices ----------------------------------------------------------------------------------------

;; (defaudbank NAME COUNT CONC (slot type) ...): a bank of COUNT voices, structure of arrays, with the core fields
;; every voice has, then the chip's own: ADDR (where it reads, the chip's units), REPEAT (its loop's start),
;; COUNTER (its position in the current block, 12 fraction bits), ENV and ENVCTR (the envelope's level and its
;; rate counter), PHASE (0 off, 1 attack, 2 decay, 3 sustain, 4 release), OUT (its last output). A field of each
;; voice is (aref (CONC field b) v).
(defmacro defaudbank (name count conc &rest extra)
  (flet ((arr (slot type)
           (let ((ty (case type
                       (u32 '(unsigned-byte 32))
                       (s32 '(signed-byte 32))
                       (u8 '(unsigned-byte 8))
                       (s16 '(signed-byte 16))
                       (t (error "defaudbank: no element type for ~S" type)))))
             `(,slot (make-array ,count :element-type ',ty :initial-element 0)
                     :type (simple-array ,ty (,count))))))
    `(defstruct (,name (:conc-name ,conc))
       ,(arr 'addr 'u32) ,(arr 'repeat 'u32) ,(arr 'counter 'u32) ,(arr 'envctr 'u32)
       ,(arr 'env 's32) ,(arr 'out 's32) ,(arr 'phase 'u8)
       ,@(mapcar (lambda (e) (if (and (consp e) (= (length e) 2)) (arr (first e) (second e)) e)) extra))))

;;; ---- events ----------------------------------------------------------------------------------------

;; a queue of 64 events in stamp order: (stamp, op of AUD-EV, the voice or bus, a value)
(defstruct (aud-evq (:conc-name aud-evq-))
  (at (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0) :type (simple-array (unsigned-byte 64) (64)))
  (op (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (64)))
  (arg (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0) :type (simple-array (unsigned-byte 32) (64)))
  (val (make-array 64 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (64)))
  (head 0 :type u32) (n 0 :type u32) (refused 0 :type u32))

(defun aud-ev-post (q at op arg val)
  "an event at sample AT -> 0, or 1 when the queue is full (counted in REFUSED) or AT is before the last one's"
  (declare (type aud-evq q) (type u64 at) (type u8 op) (type u32 arg) (type s32 val))
  (let ((n (aud-evq-n q)))
    (if (or (>= n 64)
            (and (> n 0) (< at (aref (aud-evq-at q) (logand (+ (aud-evq-head q) n -1) 63)))))
        (progn (setf (aud-evq-refused q) (+ (aud-evq-refused q) 1)) 1)
        (let ((i (logand (+ (aud-evq-head q) n) 63)))
          (setf (aref (aud-evq-at q) i) at (aref (aud-evq-op q) i) op (aref (aud-evq-arg q) i) arg
                (aref (aud-evq-val q) i) val (aud-evq-n q) (1+ n))
          0))))

(defmacro aud-ev-due ((q now op arg val) &body body)
  "BODY for each event of Q stamped at or before sample NOW, in order, with OP ARG VAL bound; each is then gone"
  (let ((i (gensym "I")) (qq (gensym "Q")) (nn (gensym "NOW")))
    `(let ((,qq ,q) (,nn ,now))
       (loop while (and (> (aud-evq-n ,qq) 0) (<= (aref (aud-evq-at ,qq) (aud-evq-head ,qq)) ,nn)) do
         (let* ((,i (aud-evq-head ,qq)) (,op (aref (aud-evq-op ,qq) ,i)) (,arg (aref (aud-evq-arg ,qq) ,i))
                (,val (aref (aud-evq-val ,qq) ,i)))
           (setf (aud-evq-head ,qq) (logand (+ ,i 1) 63) (aud-evq-n ,qq) (- (aud-evq-n ,qq) 1))
           ,@body)))))

;;; ---- the output stage: resampling to the host's rate ----------------------------------------------

;; A stream's frames at the rate IN become the host's at OUT. Output frame k sits at input position k * IN / OUT.
;; - HOLD: the accumulator rule: each input frame adds OUT; while the sum reaches IN, IN is taken off and the
;;   input frame goes out (the PS1's and the Game Boy's rule before the audio state). No look-ahead.
;; - the others: POS is the next output's place after input frame n-1, in 1/OUT of a frame; while POS < OUT an
;;   output is made from the history (H7 the newest frame, x_n), then POS += IN; after the frame, POS -= OUT.
;;   NEAREST: x_n when 2 POS >= OUT, else x_(n-1). LINEAR: x_(n-1) + floor((x_n - x_(n-1)) POS / OUT); one frame
;;   late. GAUSS-SPU: AUD-GAUSS4 of x_(n-3)..x_n at the phase floor(256 POS / OUT); two frames late. SINC: the
;;   taps of phase floor(256 POS / OUT) over x_(n-7)..x_n, summed in 64 bits, floored /32768; four frames late.
;;   All but HOLD and NEAREST saturate to 16 bits.
;; At equal rates every rule is the identity (HOLD's). Each side is its own channel with the same rule; the
;; state starts with silence before the first frame.
(defstruct (aud-rs (:conc-name aud-rs-))
  (in 48000 :type u32) (out 48000 :type u32) (interp 0 :type u8)
  (acc 0 :type u32) (pos 0 :type (unsigned-byte 40))
  (hl (make-array 8 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (8)))
  (hr (make-array 8 :element-type '(signed-byte 32) :initial-element 0) :type (simple-array (signed-byte 32) (8))))

(defun aud-rs-set (rs in out interp)
  "the resampler RS from IN to OUT frames a second by the rule INTERP (AUD-INTERP), from silence"
  (declare (type aud-rs rs) (type u32 in out) (type u8 interp))
  (setf (aud-rs-in rs) in (aud-rs-out rs) out (aud-rs-interp rs) interp (aud-rs-acc rs) 0 (aud-rs-pos rs) 0)
  (dotimes (k 8) (setf (aref (aud-rs-hl rs) k) 0 (aref (aud-rs-hr rs) k) 0))
  nil)

(defmacro aud-rs-hold-ticks ((rs n) &body body)
  "the HOLD rule for N input ticks at once: BODY once for each output frame they bring (a held level's source
   samples its value in BODY)"
  (let ((r (gensym "RS")) (a (gensym "ACC")) (in (gensym "IN")))
    `(let* ((,r ,rs) (,in (aud-rs-in ,r))
            (,a (+ (aud-rs-acc ,r) (* (aud-rs-out ,r) ,n))))
       (loop while (>= ,a ,in) do
         (setq ,a (- ,a ,in))
         ,@body)
       (setf (aud-rs-acc ,r) (ldb (byte 32 0) ,a)))))

(defmacro aud-rs-lin (x0 x1 p out)
  "exact linear interpolation X0 + floor((X1 - X0) * P / OUT); branchless unsigned path when |X1 - X0| <= 65536"
  (let ((a (gensym "X0")) (b (gensym "X1")) (d (gensym "D")) (pp (gensym "P")) (oo (gensym "OUT"))
        (num (gensym "NUM")) (q (gensym "Q")) (r (gensym "R")))
    `(let* ((,a ,x0) (,b ,x1) (,pp ,p) (,oo ,out) (,d (- ,b ,a)))
       (declare (type s32 ,a ,b) (type u32 ,pp ,oo) (type (signed-byte 33) ,d))
       (if (and (>= ,d -65536) (<= ,d 65535) (< ,pp ,oo))
           (let* ((,num (ldb (byte 52 0) (+ (* (sext 18 ,d) ,pp) (ash ,oo 18))))
                  (,q (ldb (byte 20 0) (floor ,num ,oo)))
                  (,r (- (+ ,a ,q) 262144)))
             (declare (type (unsigned-byte 52) ,num) (type (unsigned-byte 20) ,q) (type s32 ,r))
             ,r)
           (let ((,r (+ ,a (floor (* ,d ,pp) ,oo))))
             (declare (type s32 ,r))
             ,r)))))

(defun aud-rs-tap (rs h)
  "the interpolated value of the history H (the left or the right one) at RS's position"
  (declare (type aud-rs rs) (type (simple-array (signed-byte 32) (8)) h))
  (let ((pos (ldb (byte 32 0) (aud-rs-pos rs))) (out (aud-rs-out rs)) (x0 (aref h 6)) (x1 (aref h 7)))
    (declare (type u32 pos out) (type s32 x0 x1))
    (case (aud-rs-interp rs)
      (1 (if (>= (ash pos 1) out) x1 x0))
      (2 (aud-rs-lin x0 x1 pos out))
      (3 (let ((g (ldb (byte 8 0) (floor (ash pos 8) out))))
           (declare (type u8 g))
           (aud-sat16 (aud-gauss4 g (aref h 4) (aref h 5) x0 x1))))
      (4 (let ((g (ldb (byte 8 0) (floor (ash pos 8) out))))
           (declare (type u8 g))
           (if (= g 0)
               (aud-sat16 (aref h 3))
               (let* ((p (ash g 3))
                      (acc (+ (* (aref *aud-sinc16* p) (aref h 0))
                              (* (aref *aud-sinc16* (1+ p)) (aref h 1))
                              (* (aref *aud-sinc16* (+ p 2)) (aref h 2))
                              (* (aref *aud-sinc16* (+ p 3)) (aref h 3))
                              (* (aref *aud-sinc16* (+ p 4)) (aref h 4))
                              (* (aref *aud-sinc16* (+ p 5)) (aref h 5))
                              (* (aref *aud-sinc16* (+ p 6)) (aref h 6))
                              (* (aref *aud-sinc16* (+ p 7)) (aref h 7)))))
                 (declare (type (unsigned-byte 11) p) (type s64 acc))
                 (aud-sat16 (ash acc -15))))))
      (t x1))))

(defun aud-rs-tap-pair (rs pos)
  "stereo interpolated frame at 32-bit position POS (< OUT): left in low 32 bits, right in high 32 bits"
  (declare (type aud-rs rs) (type u32 pos))
  (let ((out (aud-rs-out rs)) (hl (aud-rs-hl rs)) (hr (aud-rs-hr rs)) (ol 0) (or 0))
    (declare (type u32 out) (type s32 ol or))
    (case (aud-rs-interp rs)
      (1 (if (>= (ash pos 1) out)
             (setq ol (aref hl 7) or (aref hr 7))
             (setq ol (aref hl 6) or (aref hr 6))))
      (2 (setq ol (aud-rs-lin (aref hl 6) (aref hl 7) pos out)
               or (aud-rs-lin (aref hr 6) (aref hr 7) pos out)))
      (3 (let ((g (ldb (byte 8 0) (floor (ash pos 8) out))))
           (declare (type u8 g))
           (setq ol (aud-sat16 (aud-gauss4 g (aref hl 4) (aref hl 5) (aref hl 6) (aref hl 7)))
                 or (aud-sat16 (aud-gauss4 g (aref hr 4) (aref hr 5) (aref hr 6) (aref hr 7))))))
      (4 (let ((g (ldb (byte 8 0) (floor (ash pos 8) out))))
           (declare (type u8 g))
           (if (= g 0)
               (setq ol (aud-sat16 (aref hl 3)) or (aud-sat16 (aref hr 3)))
               (let* ((p (ash g 3))
                      (c0 (aref *aud-sinc16* p)) (c1 (aref *aud-sinc16* (1+ p)))
                      (c2 (aref *aud-sinc16* (+ p 2))) (c3 (aref *aud-sinc16* (+ p 3)))
                      (c4 (aref *aud-sinc16* (+ p 4))) (c5 (aref *aud-sinc16* (+ p 5)))
                      (c6 (aref *aud-sinc16* (+ p 6))) (c7 (aref *aud-sinc16* (+ p 7)))
                      (al (+ (* c0 (aref hl 0)) (* c1 (aref hl 1)) (* c2 (aref hl 2)) (* c3 (aref hl 3))
                             (* c4 (aref hl 4)) (* c5 (aref hl 5)) (* c6 (aref hl 6)) (* c7 (aref hl 7))))
                      (ar (+ (* c0 (aref hr 0)) (* c1 (aref hr 1)) (* c2 (aref hr 2)) (* c3 (aref hr 3))
                             (* c4 (aref hr 4)) (* c5 (aref hr 5)) (* c6 (aref hr 6)) (* c7 (aref hr 7)))))
                 (declare (type (unsigned-byte 11) p) (type s16 c0 c1 c2 c3 c4 c5 c6 c7) (type s64 al ar))
                 (setq ol (aud-sat16 (ash al -15)) or (aud-sat16 (ash ar -15)))))))
      (t (setq ol (aref hl 7) or (aref hr 7))))
    (logior (ldb (byte 32 0) ol) (ash (ldb (byte 32 0) or) 32))))

(defun aud-rs-push-hist (rs l r)
  "push input stereo frame L R into RS's history, shifting only the taps used by its interpolation rule"
  (declare (type aud-rs rs) (type s32 l r))
  (let ((hl (aud-rs-hl rs)) (hr (aud-rs-hr rs)))
    (case (aud-rs-interp rs)
      ((1 2)
       (setf (aref hl 6) (aref hl 7) (aref hl 7) l
             (aref hr 6) (aref hr 7) (aref hr 7) r))
      (3
       (setf (aref hl 4) (aref hl 5) (aref hl 5) (aref hl 6) (aref hl 6) (aref hl 7) (aref hl 7) l
             (aref hr 4) (aref hr 5) (aref hr 5) (aref hr 6) (aref hr 6) (aref hr 7) (aref hr 7) r))
      (4
       (setf (aref hl 0) (aref hl 1) (aref hl 1) (aref hl 2) (aref hl 2) (aref hl 3) (aref hl 3) (aref hl 4)
             (aref hl 4) (aref hl 5) (aref hl 5) (aref hl 6) (aref hl 6) (aref hl 7) (aref hl 7) l
             (aref hr 0) (aref hr 1) (aref hr 1) (aref hr 2) (aref hr 2) (aref hr 3) (aref hr 3) (aref hr 4)
             (aref hr 4) (aref hr 5) (aref hr 5) (aref hr 6) (aref hr 6) (aref hr 7) (aref hr 7) r))
      (t (setf (aref hl 7) l (aref hr 7) r))))
  nil)

(defmacro aud-rs-feed ((rs l r ol or) &body body)
  "input frame L R into the resampler RS: BODY once for each output frame it brings, OL OR bound to it"
  (let ((s (gensym "RS")) (li (gensym "L")) (ri (gensym "R"))
        (in (gensym "IN")) (out (gensym "OUT")) (acc (gensym "ACC"))
        (cnt (gensym "CNT")) (k (gensym "K")) (pos (gensym "POS")) (pair (gensym "PAIR")))
    `(let* ((,s ,rs) (,li ,l) (,ri ,r) (,in (aud-rs-in ,s)) (,out (aud-rs-out ,s)))
       (declare (type u32 ,in ,out))
       (if (or (= ,in ,out) (= (aud-rs-interp ,s) 0))
           (let ((,cnt 1))
             (declare (type u32 ,cnt))
             (when (/= ,in ,out)
               (let ((,acc (+ (aud-rs-acc ,s) ,out)))
                 (declare (type (unsigned-byte 40) ,acc))
                 (setq ,cnt 0)
                 (loop while (>= ,acc ,in) do
                   (setq ,acc (- ,acc ,in) ,cnt (+ ,cnt 1)))
                 (setf (aud-rs-acc ,s) (ldb (byte 32 0) ,acc))))
             (dotimes (,k ,cnt)
               (let ((,ol ,li) (,or ,ri)) ,@body)))
           (progn
             (aud-rs-push-hist ,s ,li ,ri)
             (let ((,pos (aud-rs-pos ,s)))
                (declare (type (unsigned-byte 40) ,pos))
                (loop while (< ,pos ,out) do
                  (let* ((,pair (aud-rs-tap-pair ,s (ldb (byte 32 0) ,pos)))
                         (,ol (sext 32 ,pair))
                         (,or (sext 32 (ash ,pair -32))))
                    (declare (type u64 ,pair) (type s32 ,ol ,or))
                    ,@body)
                  (setq ,pos (+ ,pos ,in)))
                (setf (aud-rs-pos ,s) (ldb (byte 40 0) (- ,pos ,out)))))))))

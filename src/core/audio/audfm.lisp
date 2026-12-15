;;;; audfm.lisp - the audio state's FM voices: the OPL family's operators, envelopes, connections, rhythm and LFOs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Part of the abstract audio state (audio.lisp, docs/audio.md, "FM
;;;; voices"): the operator synthesis of Yamaha's OPL family, the YM3812
;;;; (OPL2) and the YMF262 (OPL3), as one description that a chip's
;;;; register file writes (src/dev/audio/opl) and a host lowers: the reference on
;;;; the CPU, or a real OPL driven with the same writes (the DOS resolute).
;;;;
;;;; The state: 36 operators (an OPL2 uses the first 18) and 18 channels,
;;;; structure of arrays, each field what the chip's registers set:
;;;;
;;;;   an operator   MULT (the frequency multiple), KSR (key scale rate),
;;;;                 EGT (sustain while keyed), VIB, AM (the LFOs on it),
;;;;                 KSL (key scale level), TL (total level), AR DR SL RR
;;;;                 (the envelope's rates and sustain level), WF (the
;;;;                 waveform: 4 on an OPL2, 8 on an OPL3)
;;;;   a channel     FNUM (10 bits), BLOCK (the octave), FB (feedback), CON
;;;;                 (the connection), its outputs A-D (OPL3), its type
;;;;                 (2-op, the first or second half of a 4-op, a rhythm one)
;;;;   the chip      NEWM (OPL3 mode), NTS (the note select of KSR), RHY
;;;;                 (rhythm mode and the drums' keys), the LFOs' depths
;;;;
;;;; The rules, integer and exact, from [NUKED-OPL3] (the YMF262 as its
;;;; die shows it) with [YMF262] and [YM3812] for the registers' meaning:
;;;;
;;;;   - The output of an operator is 2^-(L/256) x 2^12 in sign-magnitude,
;;;;     L the sum of the log-sin of its phase and its attenuation x 8: the
;;;;     two 256-entry ROMs of the chip, which are exactly
;;;;     logsin[i] = round(-log2(sin((2i + 1) pi / 1024)) x 256) and
;;;;     exp[i] = round(2^((255 - i) / 256) x 1024), made here at transpile
;;;;     time (AUD-FM-LOGSIN, AUD-FM-EXP) and checked against the ROM's
;;;;     values in tests/core/audfm.lisp. A level past 1FFFh is 0.
;;;;   - The waveforms 0-7 read the quarter wave by the phase's bits 9:8 (and
;;;;     7 for 4 and 5); 6 is a square, 7 the log-sawtooth (AUD-FM-WAVE).
;;;;   - The phase generator: FNUM (moved by the vibrato) << BLOCK >> 1, x MULT
;;;;     x 2 (the table 1, 2, 4 ... 30), >> 1, added each sample to a 32-bit
;;;;     phase whose bits 18:9 are the operator's phase.
;;;;   - The envelope generator: a 9-bit attenuation, a rate of 4 x the
;;;;     register + the key scale, its steps from a 36-bit counter that
;;;;     advances every second sample (EG-STATE), the attack's exponential
;;;;     step (~level >> (4 - shift)), and the release of a key off.
;;;;   - The LFOs: tremolo a triangle of 210 steps, one every 64 samples,
;;;;     >> 4 (1 dB) or >> 2 (4.8 dB); vibrato 8 steps, one every 1024 samples,
;;;;     FNUM's bits 9:7 >> 1 or not (7 or 14 cents).
;;;;   - The rhythm: the hi-hat, cymbal and snare's phases from the hi-hat's
;;;;     and the cymbal's phase bits and a 23-bit noise LFSR.
;;;;   - The order: the chip computes its operators one after the other, and
;;;;     a channel's sum reads whichever outputs are made by then. So the
;;;;     left output is summed after operators 0-14 and the right one after
;;;;     18-32 of the same sample, and the right output a host sees is the
;;;;     sample before's ([NUKED-OPL3] "channel sample delay"). AUD-FM-SAMPLE
;;;;     keeps that order: it is what the chip gives, bit for bit.
;;;;
;;;; One sample is 288 cycles of the chip's clock: 49716 Hz from the PC's
;;;; 14.31818 MHz. The timers (80 and 320 microseconds: 4 and 16 samples)
;;;; are the chip's registers, src/dev/audio/opl.

(in-package :core)

;;; ---- the ROMs ------------------------------------------------------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun aud-fm-logsin-table ()
    (loop for i below 256
          collect (let ((x (sin (/ (* (+ (* 2 i) 1) 3.141592653589793d0) 1024d0))))
                    (round (* -256d0 (/ (log x) (log 2d0)))))))
  (defun aud-fm-exp-table ()
    (loop for i below 256 collect (round (* 1024d0 (expt 2d0 (/ (- 255 i) 256d0)))))))

(defmacro aud-fm-logsin-literal ()
  `(make-array 256 :element-type '(unsigned-byte 16) :initial-contents ',(aud-fm-logsin-table)))
(defmacro aud-fm-exp-literal ()
  `(make-array 256 :element-type '(unsigned-byte 16) :initial-contents ',(aud-fm-exp-table)))
(declaim (type (simple-array (unsigned-byte 16) (256)) *aud-fm-logsin* *aud-fm-exp*))
(defparameter *aud-fm-logsin* (aud-fm-logsin-literal))
(defparameter *aud-fm-exp* (aud-fm-exp-literal))

;; the frequency multiple x 2: 1/2, 1, 2 ... 10, 10, 12, 12, 15, 15
(defun aud-fm-mult2 (m)
  (declare (type u32 m))
  (case m (0 1) (1 2) (2 4) (3 6) (4 8) (5 10) (6 12) (7 14) (8 16) (9 18) (10 20) (11 20) (12 24) (13 24) (t 30)))

;; the key scale level's table by FNUM's top 4 bits (x 4 in attenuation units of 0.1875 dB)
(defun aud-fm-ksl-rom (f)
  (declare (type u32 f))
  (case f (0 0) (1 32) (2 40) (3 45) (4 48) (5 51) (6 53) (7 55) (8 56) (9 58) (10 59) (11 60) (12 61) (13 62) (14 63) (t 64)))

;; KSL's register value 0-3 -> the shift of the scaled level: off, 1.5, 3, 6 dB an octave
(defun aud-fm-ksl-shift (k) (declare (type u32 k)) (case k (0 8) (1 1) (2 2) (t 0)))

;; the envelope's extra steps at rates 12-15: [rate's low 2 bits][the counter's low 2 bits]
(defun aud-fm-incstep (lo t2)
  (declare (type u32 lo t2))
  (case lo (0 0) (1 (if (= t2 0) 1 0)) (2 (if (or (= t2 0) (= t2 2)) 1 0)) (t (if (< t2 3) 1 0))))

;;; ---- the state -------------------------------------------------------------------------------------------

;; channel types
(defconstant +fm-2op+ 0)
(defconstant +fm-4op+ 1)   ; the first channel of a 4-op pair: its outputs are the pair's
(defconstant +fm-4op2+ 2)  ; the second: silent, its operators driven by the first's FNUM
(defconstant +fm-drum+ 3)
;; envelope phases
(defconstant +fm-attack+ 0)
(defconstant +fm-decay+ 1)
(defconstant +fm-sustain+ 2)
(defconstant +fm-release+ 3)
;; a modulation source: an operator's output (0-35), its feedback (+FM-FB+ + operator), or none
(defconstant +fm-none+ 255)
(defconstant +fm-fb+ 64)

(defmacro fm-arr (type n init) `(make-array ,n :element-type ',type :initial-element ,init))

(defstruct (aud-fm (:conc-name aud-fm-))
  ;; operators
  (mult (fm-arr u8 36 0) :type (simple-array u8 (36)))
  (ksr (fm-arr u8 36 0) :type (simple-array u8 (36)))
  (egt (fm-arr u8 36 0) :type (simple-array u8 (36)))
  (vib (fm-arr u8 36 0) :type (simple-array u8 (36)))
  (am (fm-arr u8 36 0) :type (simple-array u8 (36)))
  (ksl (fm-arr u8 36 0) :type (simple-array u8 (36)))
  (tl (fm-arr u8 36 0) :type (simple-array u8 (36)))
  (ar (fm-arr u8 36 0) :type (simple-array u8 (36)))
  (dr (fm-arr u8 36 0) :type (simple-array u8 (36)))
  (sl (fm-arr u8 36 0) :type (simple-array u8 (36)))
  (rr (fm-arr u8 36 0) :type (simple-array u8 (36)))
  (wf (fm-arr u8 36 0) :type (simple-array u8 (36)))
  (key (fm-arr u8 36 0) :type (simple-array u8 (36)))       ; bit 0 the channel's key, bit 1 the rhythm's
  (eg-rout (fm-arr u32 36 #x1FF) :type (simple-array u32 (36)))
  (eg-out (fm-arr u32 36 #x1FF) :type (simple-array u32 (36)))
  (eg-gen (fm-arr u8 36 3) :type (simple-array u8 (36)))
  (eg-ksl (fm-arr u32 36 0) :type (simple-array u32 (36)))
  (pg-reset (fm-arr u8 36 0) :type (simple-array u8 (36)))
  (pg-phase (fm-arr u32 36 0) :type (simple-array u32 (36)))
  (pg-out (fm-arr u32 36 0) :type (simple-array u32 (36)))
  (out (fm-arr s32 36 0) :type (simple-array s32 (36)))
  (prout (fm-arr s32 36 0) :type (simple-array s32 (36)))
  (fbmod (fm-arr s32 36 0) :type (simple-array s32 (36)))
  (mod (fm-arr u8 36 255) :type (simple-array u8 (36)))     ; its modulation source
  ;; channels
  (fnum (fm-arr u32 18 0) :type (simple-array u32 (18)))
  (block (fm-arr u32 18 0) :type (simple-array u32 (18)))
  (fnum-reg (fm-arr u32 18 0) :type (simple-array u32 (18)))
  (block-reg (fm-arr u32 18 0) :type (simple-array u32 (18)))
  (ksv (fm-arr u32 18 0) :type (simple-array u32 (18)))
  (fb (fm-arr u8 18 0) :type (simple-array u8 (18)))
  (con (fm-arr u8 18 0) :type (simple-array u8 (18)))
  (alg (fm-arr u8 18 0) :type (simple-array u8 (18)))
  (chtype (fm-arr u8 18 0) :type (simple-array u8 (18)))
  (cho (fm-arr u8 72 255) :type (simple-array u8 (72)))     ; a channel's 4 summed outputs: operators, or none
  (chan-out (fm-arr u8 18 3) :type (simple-array u8 (18)))  ; outputs A-D on, a bit each (OPL2 mode: A and B)
  ;; the chip
  (newm 0 :type u8) (nts 0 :type u8) (rhy 0 :type u8)
  (vibpos 0 :type u32) (vibshift 1 :type u32)
  (tremolo 0 :type u32) (tremolopos 0 :type u32) (tremoloshift 4 :type u32)
  (noise 1 :type u32) (timer 0 :type u32)
  (eg-timer 0 :type u64) (eg-timerrem 0 :type u8) (eg-state 0 :type u8) (eg-add 0 :type u32) (eg-timer-lo 0 :type u32)
  (hh-bits 0 :type u32) (tc-bits 0 :type u32)               ; the rhythm's phase bits: hh 2 3 7 8, tc 3 5
  (mix (fm-arr s32 4 0) :type (simple-array s32 (4)))       ; the sums A C (left side) and B D (right)
  (outs (fm-arr s32 4 0) :type (simple-array s32 (4))))     ; the last sample: A B C D, clipped

;; operator S's channel, and channel C's first operator (the second is 3 on)
(defun aud-fm-slot-chan (s)
  (declare (type u32 s))
  (let ((bank (if (>= s 18) 9 0)) (r (mod s 18)))
    (declare (type u32 bank r))
    (+ bank (* 3 (floor r 6)) (mod (mod r 6) 3))))
(defun aud-fm-chan-slot (c)
  (declare (type u32 c))
  (let ((bank (if (>= c 9) 18 0)) (r (mod c 9)))
    (declare (type u32 bank r))
    (+ bank (* 6 (floor r 3)) (mod r 3))))
(defun aud-fm-pair (c)
  "the other channel of a 4-op pair of channel C (0-2 and 3-5 of each bank), or 255"
  (declare (type u32 c))
  (let ((r (mod c 9)))
    (declare (type u32 r))
    (cond ((< r 3) (+ c 3)) ((< r 6) (- c 3)) (t 255))))

(defun aud-fm-ksl-update (fm s)
  "operator S's key scale level from its channel's FNUM and BLOCK"
  (declare (type aud-fm fm) (type u32 s))
  (let* ((c (aud-fm-slot-chan s))
         (k (- (* 4 (aud-fm-ksl-rom (ash (aref (aud-fm-fnum fm) c) -6))) (* 32 (- 8 (aref (aud-fm-block fm) c))))))
    (declare (type u32 c) (type s32 k))
    (setf (aref (aud-fm-eg-ksl fm) s) (if (< k 0) 0 k)))
  nil)

(defun aud-fm-freq-update (fm c)
  "channel C's key scale value and its operators' KSL after its frequency changed"
  (declare (type aud-fm fm) (type u32 c))
  (setf (aref (aud-fm-ksv fm) c)
        (logior (ash (aref (aud-fm-block fm) c) 1)
                (logand (ash (aref (aud-fm-fnum fm) c) (- (aud-fm-nts fm) 9)) 1)))
  (let ((s (aud-fm-chan-slot c)))
    (declare (type u32 s))
    (aud-fm-ksl-update fm s)
    (aud-fm-ksl-update fm (+ s 3)))
  nil)

(defun aud-fm-freq-restore (fm c)
  "channel C plays its own FNUM and BLOCK registers"
  (declare (type aud-fm fm) (type u32 c))
  (setf (aref (aud-fm-fnum fm) c) (aref (aud-fm-fnum-reg fm) c) (aref (aud-fm-block fm) c) (aref (aud-fm-block-reg fm) c))
  (aud-fm-freq-update fm c))

(defun aud-fm-sync-4op (fm c)
  "the second channel of 4-op channel C plays C's frequency"
  (declare (type aud-fm fm) (type u32 c))
  (let ((p (aud-fm-pair c)))
    (declare (type u32 p))
    (setf (aref (aud-fm-fnum fm) p) (aref (aud-fm-fnum fm) c) (aref (aud-fm-block fm) p) (aref (aud-fm-block fm) c))
    (aud-fm-freq-update fm p)))

;;; ---- the connections -------------------------------------------------------------------------------------

(defmacro fm-cho (fm c k) `(aref (aud-fm-cho ,fm) (+ (* 4 ,c) ,k)))

(defun aud-fm-route (fm c a b d e)
  "channel C sums the operators A B D E (each +FM-NONE+ or an operator)"
  (declare (type aud-fm fm) (type u32 c a b d e))
  (setf (fm-cho fm c 0) a (fm-cho fm c 1) b (fm-cho fm c 2) d (fm-cho fm c 3) e)
  nil)

(defun aud-fm-setup-alg (fm c)
  "channel C's connection: each operator's modulation source and the channel's summed outputs"
  (declare (type aud-fm fm) (type u32 c))
  (let* ((s0 (aud-fm-chan-slot c)) (s1 (+ s0 3)) (alg (aref (aud-fm-alg fm) c)) (none +fm-none+))
    (declare (type u32 s0 s1 alg none))
    (cond
      ((= (aref (aud-fm-chtype fm) c) +fm-drum+)
       (cond ((or (= (mod c 9) 7) (= (mod c 9) 8))
              (setf (aref (aud-fm-mod fm) s0) none (aref (aud-fm-mod fm) s1) none))
             ((= (logand alg 1) 0)
              (setf (aref (aud-fm-mod fm) s0) (+ +fm-fb+ s0) (aref (aud-fm-mod fm) s1) s0))
             (t (setf (aref (aud-fm-mod fm) s0) (+ +fm-fb+ s0) (aref (aud-fm-mod fm) s1) none))))
      ((logbitp 3 alg) nil)
      ((logbitp 2 alg)
       ;; C is the second channel of a 4-op pair: the pair's first channel P is silent, C sums the four
       (let* ((p (aud-fm-pair c)) (p0 (aud-fm-chan-slot p)) (p1 (+ p0 3)))
         (declare (type u32 p p0 p1))
         (aud-fm-route fm p none none none none)
         (setf (aref (aud-fm-mod fm) p0) (+ +fm-fb+ p0))
         (case (logand alg 3)
           (0 (setf (aref (aud-fm-mod fm) p1) p0 (aref (aud-fm-mod fm) s0) p1 (aref (aud-fm-mod fm) s1) s0)
              (aud-fm-route fm c s1 none none none))
           (1 (setf (aref (aud-fm-mod fm) p1) p0 (aref (aud-fm-mod fm) s0) none (aref (aud-fm-mod fm) s1) s0)
              (aud-fm-route fm c p1 s1 none none))
           (2 (setf (aref (aud-fm-mod fm) p1) none (aref (aud-fm-mod fm) s0) p1 (aref (aud-fm-mod fm) s1) s0)
              (aud-fm-route fm c p0 s1 none none))
           (t (setf (aref (aud-fm-mod fm) p1) none (aref (aud-fm-mod fm) s0) p1 (aref (aud-fm-mod fm) s1) none)
              (aud-fm-route fm c p0 s0 s1 none)))))
      ((= (logand alg 1) 0)
       (setf (aref (aud-fm-mod fm) s0) (+ +fm-fb+ s0) (aref (aud-fm-mod fm) s1) s0)
       (aud-fm-route fm c s1 none none none))
      (t
       (setf (aref (aud-fm-mod fm) s0) (+ +fm-fb+ s0) (aref (aud-fm-mod fm) s1) none)
       (aud-fm-route fm c s0 s1 none none))))
  nil)

(defun aud-fm-update-alg (fm c)
  "channel C's CON (and its pair's, in 4-op) made its connection"
  (declare (type aud-fm fm) (type u32 c))
  (let ((ty (aref (aud-fm-chtype fm) c)) (con (aref (aud-fm-con fm) c)))
    (declare (type u32 ty con))
    (setf (aref (aud-fm-alg fm) c) con)
    (cond ((= ty +fm-4op+)
           (let ((p (aud-fm-pair c)))
             (declare (type u32 p))
             (setf (aref (aud-fm-alg fm) p) (logior 4 (ash con 1) (aref (aud-fm-con fm) p)) (aref (aud-fm-alg fm) c) 8)
             (aud-fm-setup-alg fm p)))
          ((= ty +fm-4op2+)
           (let ((p (aud-fm-pair c)))
             (declare (type u32 p))
             (setf (aref (aud-fm-alg fm) c) (logior 4 (ash (aref (aud-fm-con fm) p) 1) con) (aref (aud-fm-alg fm) p) 8)
             (aud-fm-setup-alg fm c)))
          (t (aud-fm-setup-alg fm c))))
  nil)

(defun aud-fm-reset (fm)
  "the chip at power-on: every operator released at full attenuation, every channel 2-op on outputs A and B"
  (declare (type aud-fm fm))
  (dotimes (s 36)
    (setf (aref (aud-fm-mult fm) s) 0 (aref (aud-fm-ksr fm) s) 0 (aref (aud-fm-egt fm) s) 0 (aref (aud-fm-vib fm) s) 0
          (aref (aud-fm-am fm) s) 0 (aref (aud-fm-ksl fm) s) 0 (aref (aud-fm-tl fm) s) 0 (aref (aud-fm-ar fm) s) 0
          (aref (aud-fm-dr fm) s) 0 (aref (aud-fm-sl fm) s) 0 (aref (aud-fm-rr fm) s) 0 (aref (aud-fm-wf fm) s) 0
          (aref (aud-fm-key fm) s) 0 (aref (aud-fm-eg-rout fm) s) #x1FF (aref (aud-fm-eg-out fm) s) #x1FF
          (aref (aud-fm-eg-gen fm) s) +fm-release+ (aref (aud-fm-eg-ksl fm) s) 0 (aref (aud-fm-pg-reset fm) s) 0
          (aref (aud-fm-pg-phase fm) s) 0 (aref (aud-fm-pg-out fm) s) 0 (aref (aud-fm-out fm) s) 0
          (aref (aud-fm-prout fm) s) 0 (aref (aud-fm-fbmod fm) s) 0 (aref (aud-fm-mod fm) s) +fm-none+))
  (dotimes (c 18)
    (setf (aref (aud-fm-fnum fm) c) 0 (aref (aud-fm-block fm) c) 0 (aref (aud-fm-fnum-reg fm) c) 0
          (aref (aud-fm-block-reg fm) c) 0 (aref (aud-fm-ksv fm) c) 0 (aref (aud-fm-fb fm) c) 0
          (aref (aud-fm-con fm) c) 0 (aref (aud-fm-alg fm) c) 0 (aref (aud-fm-chtype fm) c) +fm-2op+
          (aref (aud-fm-chan-out fm) c) 3)
    (dotimes (k 4) (setf (fm-cho fm c k) +fm-none+)))
  (setf (aud-fm-newm fm) 0 (aud-fm-nts fm) 0 (aud-fm-rhy fm) 0 (aud-fm-vibpos fm) 0 (aud-fm-vibshift fm) 1
        (aud-fm-tremolo fm) 0 (aud-fm-tremolopos fm) 0 (aud-fm-tremoloshift fm) 4 (aud-fm-noise fm) 1
        (aud-fm-timer fm) 0 (aud-fm-eg-timer fm) 0 (aud-fm-eg-timerrem fm) 0 (aud-fm-eg-state fm) 0
        (aud-fm-eg-add fm) 0 (aud-fm-eg-timer-lo fm) 0 (aud-fm-hh-bits fm) 0 (aud-fm-tc-bits fm) 0)
  (dotimes (k 4) (setf (aref (aud-fm-mix fm) k) 0 (aref (aud-fm-outs fm) k) 0))
  (dotimes (c 18) (aud-fm-setup-alg fm c))
  nil)

;;; ---- keys, rhythm, 4-op ------------------------------------------------------------------------------------

(defun aud-fm-key-on (fm s bit) (declare (type aud-fm fm) (type u32 s bit))
  (setf (aref (aud-fm-key fm) s) (logior (aref (aud-fm-key fm) s) bit)) nil)
(defun aud-fm-key-off (fm s bit) (declare (type aud-fm fm) (type u32 s bit))
  (setf (aref (aud-fm-key fm) s) (logand (aref (aud-fm-key fm) s) (logxor bit 3))) nil)

(defun aud-fm-key-chan (fm c on)
  "channel C's key ON (1) or off (0): its two operators, or a 4-op pair's four; the second of a pair has none"
  (declare (type aud-fm fm) (type u32 c on))
  (let ((ty (aref (aud-fm-chtype fm) c)) (s (aud-fm-chan-slot c)))
    (declare (type u32 ty s))
    (unless (= ty +fm-4op2+)
      (if (= on 1)
          (progn (aud-fm-key-on fm s 1) (aud-fm-key-on fm (+ s 3) 1))
          (progn (aud-fm-key-off fm s 1) (aud-fm-key-off fm (+ s 3) 1)))
      (when (= ty +fm-4op+)
        (let ((p (aud-fm-chan-slot (aud-fm-pair c))))
          (declare (type u32 p))
          (if (= on 1)
              (progn (aud-fm-key-on fm p 1) (aud-fm-key-on fm (+ p 3) 1))
              (progn (aud-fm-key-off fm p 1) (aud-fm-key-off fm (+ p 3) 1)))))))
  nil)

(defun aud-fm-drum-key (fm s on)
  (declare (type aud-fm fm) (type u32 s on))
  (if (= on 1) (aud-fm-key-on fm s 2) (aud-fm-key-off fm s 2)))

(defun aud-fm-set-rhythm (fm v)
  "BDh's bits 5:0: rhythm mode (bit 5) and the bass drum, snare, tom, cymbal and hi-hat keys (4:0); channels 6-8 of
   the first bank become the drums"
  (declare (type aud-fm fm) (type u32 v))
  (setf (aud-fm-rhy fm) (logand v #x3F))
  (if (logbitp 5 v)
      (progn
        (aud-fm-route fm 6 15 15 +fm-none+ +fm-none+)
        (aud-fm-route fm 7 13 13 16 16)
        (aud-fm-route fm 8 14 14 17 17)
        (loop for c from 6 to 8 do (setf (aref (aud-fm-chtype fm) c) +fm-drum+) (aud-fm-setup-alg fm c))
        (aud-fm-drum-key fm 13 (ldb (byte 1 0) v))       ; hi-hat
        (aud-fm-drum-key fm 17 (ldb (byte 1 1) v))       ; cymbal
        (aud-fm-drum-key fm 14 (ldb (byte 1 2) v))       ; tom
        (aud-fm-drum-key fm 16 (ldb (byte 1 3) v))       ; snare
        (aud-fm-drum-key fm 12 (ldb (byte 1 4) v))       ; bass drum: both its operators
        (aud-fm-drum-key fm 15 (ldb (byte 1 4) v)))
      (loop for c from 6 to 8 do
        (setf (aref (aud-fm-chtype fm) c) +fm-2op+)
        (aud-fm-setup-alg fm c)
        (aud-fm-key-off fm (aud-fm-chan-slot c) 2)
        (aud-fm-key-off fm (+ (aud-fm-chan-slot c) 3) 2)))
  nil)

(defun aud-fm-set-4op (fm v)
  "the OPL3's 104h: bits 5:0 pair channels 0+3, 1+4, 2+5 of each bank as 4-op channels"
  (declare (type aud-fm fm) (type u32 v))
  (dotimes (bit 6)
    (let ((c (if (>= bit 3) (+ bit 6) bit)))
      (declare (type u32 c))
      (if (logbitp bit v)
          (progn (setf (aref (aud-fm-chtype fm) c) +fm-4op+ (aref (aud-fm-chtype fm) (+ c 3)) +fm-4op2+)
                 (aud-fm-sync-4op fm c)
                 (aud-fm-update-alg fm c))
          (progn (setf (aref (aud-fm-chtype fm) c) +fm-2op+ (aref (aud-fm-chtype fm) (+ c 3)) +fm-2op+)
                 (aud-fm-freq-restore fm (+ c 3))
                 (aud-fm-update-alg fm c)
                 (aud-fm-update-alg fm (+ c 3))))))
  nil)

(defun aud-fm-set-fnum (fm c fnum block)
  "channel C's FNUM and BLOCK registers; a 4-op pair's first channel drives the second's"
  (declare (type aud-fm fm) (type u32 c fnum block))
  (setf (aref (aud-fm-fnum-reg fm) c) fnum (aref (aud-fm-block-reg fm) c) block)
  (unless (= (aref (aud-fm-chtype fm) c) +fm-4op2+)
    (aud-fm-freq-restore fm c)
    (when (= (aref (aud-fm-chtype fm) c) +fm-4op+) (aud-fm-sync-4op fm c)))
  nil)

(defun aud-fm-set-fbcon (fm c fb con outs)
  "channel C's feedback FB, connection CON and outputs OUTS (A-D, a bit each; only an OPL3 in its mode chooses)"
  (declare (type aud-fm fm) (type u32 c fb con outs))
  (setf (aref (aud-fm-fb fm) c) fb (aref (aud-fm-con fm) c) con)
  (aud-fm-update-alg fm c)
  (setf (aref (aud-fm-chan-out fm) c) (if (= (aud-fm-newm fm) 1) outs 3))
  nil)

;;; ---- the operators -------------------------------------------------------------------------------------

(defun aud-fm-exp (level)
  "the exp ROM's value of attenuation LEVEL (1FFFh at most): 2^-(LEVEL/256) x 4096, floored"
  (declare (type u32 level))
  (let ((l (min level #x1FFF)))
    (declare (type u32 l))
    (ash (ash (aref *aud-fm-exp* (logand l #xFF)) 1) (- (ash l -8)))))

(defun aud-fm-wave (wf phase env)
  "waveform WF's output at the 10-bit PHASE attenuated by the envelope ENV (9 bits and more)"
  (declare (type u32 wf phase env))
  (let* ((p (logand phase #x3FF)) (e (* 8 env)) (neg 0) (l 0))
    (declare (type u32 p e neg l))
    (case wf
      (0 (setq neg (ldb (byte 1 9) p)
               l (aref *aud-fm-logsin* (if (logbitp 8 p) (logxor (logand p #xFF) #xFF) (logand p #xFF)))))
      (1 (setq l (cond ((logbitp 9 p) #x1000)
                       ((logbitp 8 p) (aref *aud-fm-logsin* (logxor (logand p #xFF) #xFF)))
                       (t (aref *aud-fm-logsin* (logand p #xFF))))))
      (2 (setq l (aref *aud-fm-logsin* (if (logbitp 8 p) (logxor (logand p #xFF) #xFF) (logand p #xFF)))))
      (3 (setq l (if (logbitp 8 p) #x1000 (aref *aud-fm-logsin* (logand p #xFF)))))
      (4 (setq neg (if (= (logand p #x300) #x100) 1 0)
               l (cond ((logbitp 9 p) #x1000)
                       ((logbitp 7 p) (aref *aud-fm-logsin* (logand (ash (logxor p #xFF) 1) #xFF)))
                       (t (aref *aud-fm-logsin* (logand (ash p 1) #xFF))))))
      (5 (setq l (cond ((logbitp 9 p) #x1000)
                       ((logbitp 7 p) (aref *aud-fm-logsin* (logand (ash (logxor p #xFF) 1) #xFF)))
                       (t (aref *aud-fm-logsin* (logand (ash p 1) #xFF))))))
      (6 (setq neg (ldb (byte 1 9) p) l 0))
      (t (setq neg (ldb (byte 1 9) p)
               l (* 8 (if (logbitp 9 p) (logxor (logand p #x1FF) #x1FF) p)))))
    (let ((v (aud-fm-exp (+ l e))))
      (declare (type s32 v))
      (if (= neg 1) (- -1 v) v))))

(defun aud-fm-envelope (fm s)
  "operator S's envelope a sample: its attenuation for this sample, then its level and phase stepped"
  (declare (type aud-fm fm) (type u32 s))
  (let* ((c (aud-fm-slot-chan s))
         (rout (aref (aud-fm-eg-rout fm) s)) (gen (aref (aud-fm-eg-gen fm) s)) (key (aref (aud-fm-key fm) s))
         (reset 0) (reg-rate 0))
    (declare (type u32 c rout gen key reset reg-rate))
    (setf (aref (aud-fm-eg-out fm) s)
          (+ rout (* 4 (aref (aud-fm-tl fm) s)) (ash (aref (aud-fm-eg-ksl fm) s) (- (aud-fm-ksl-shift (aref (aud-fm-ksl fm) s))))
             (if (= (aref (aud-fm-am fm) s) 1) (aud-fm-tremolo fm) 0)))
    (if (and (/= key 0) (= gen +fm-release+))
        (setq reset 1 reg-rate (aref (aud-fm-ar fm) s))
        (setq reg-rate (case gen
                         (0 (aref (aud-fm-ar fm) s))
                         (1 (aref (aud-fm-dr fm) s))
                         (2 (if (= (aref (aud-fm-egt fm) s) 0) (aref (aud-fm-rr fm) s) 0))
                         (t (aref (aud-fm-rr fm) s)))))
    (setf (aref (aud-fm-pg-reset fm) s) reset)
    (let* ((ks (ash (aref (aud-fm-ksv fm) c) (- (* 2 (logxor (aref (aud-fm-ksr fm) s) 1)))))
           (rate (+ ks (* 4 reg-rate))) (rate-hi (ash rate -2)) (rate-lo (logand rate 3))
           (shift 0) (inc 0) (off 0) (r rout))
      (declare (type u32 ks rate rate-hi rate-lo shift off r) (type s32 inc))
      (when (logbitp 4 rate-hi) (setq rate-hi 15))
      (when (/= reg-rate 0)
        (if (< rate-hi 12)
            (when (= (aud-fm-eg-state fm) 1)
              (case (+ rate-hi (aud-fm-eg-add fm))
                (12 (setq shift 1))
                (13 (setq shift (logand (ash rate-lo -1) 1)))
                (14 (setq shift (logand rate-lo 1)))
                (t nil)))
            (progn
              (setq shift (+ (logand rate-hi 3) (aud-fm-incstep rate-lo (aud-fm-eg-timer-lo fm))))
              (when (logbitp 2 shift) (setq shift 3))
              (when (= shift 0) (setq shift (aud-fm-eg-state fm))))))
      ;; an attack at rate 15 is instant
      (when (and (= reset 1) (= rate-hi 15)) (setq r 0))
      (when (= (logand rout #x1F8) #x1F8) (setq off 1))
      (when (and (/= gen +fm-attack+) (= reset 0) (= off 1)) (setq r #x1FF))
      (case gen
        (0 (cond ((= rout 0) (setf (aref (aud-fm-eg-gen fm) s) +fm-decay+))
                 ((and (/= key 0) (> shift 0) (/= rate-hi 15)) (setq inc (ash (- -1 rout) (- shift 4))))
                 (t nil)))
        (1 (cond ((= (ash rout -4) (aref (aud-fm-sl fm) s)) (setf (aref (aud-fm-eg-gen fm) s) +fm-sustain+))
                 ((and (= off 0) (= reset 0) (> shift 0)) (setq inc (ash 1 (- shift 1))))
                 (t nil)))
        (t (when (and (= off 0) (= reset 0) (> shift 0)) (setq inc (ash 1 (- shift 1))))))
      (setf (aref (aud-fm-eg-rout fm) s) (logand (+ r inc) #x1FF))
      (when (= reset 1) (setf (aref (aud-fm-eg-gen fm) s) +fm-attack+))
      (when (= key 0) (setf (aref (aud-fm-eg-gen fm) s) +fm-release+))))
  nil)

(defun aud-fm-phase (fm s)
  "operator S's phase a sample, with the rhythm's phases of the hi-hat (13), snare (16) and cymbal (17)"
  (declare (type aud-fm fm) (type u32 s))
  (let* ((c (aud-fm-slot-chan s)) (f (aref (aud-fm-fnum fm) c)))
    (declare (type u32 c f))
    (when (= (aref (aud-fm-vib fm) s) 1)
      (let ((range (logand (ash f -7) 7)) (pos (aud-fm-vibpos fm)))
        (declare (type u32 range pos))
        (cond ((= (logand pos 3) 0) (setq range 0))
              ((logbitp 0 pos) (setq range (ash range -1))))
        (setq range (ash range (- (aud-fm-vibshift fm))))
        (setq f (if (logbitp 2 pos) (- f range) (+ f range)))))
    (let* ((base (ash (ash f (aref (aud-fm-block fm) c)) -1))
           (phase (logand (ash (aref (aud-fm-pg-phase fm) s) -9) #xFFFF))
           (noise (aud-fm-noise fm)))
      (declare (type u32 base phase noise))
      (when (= (aref (aud-fm-pg-reset fm) s) 1) (setf (aref (aud-fm-pg-phase fm) s) 0))
      (setf (aref (aud-fm-pg-phase fm) s)
            (wrap 32 (+ (aref (aud-fm-pg-phase fm) s) (ash (* base (aud-fm-mult2 (aref (aud-fm-mult fm) s))) -1))))
      (setf (aref (aud-fm-pg-out fm) s) phase)
      (when (= s 13)
        (setf (aud-fm-hh-bits fm) (logior (ldb (byte 1 2) phase) (ash (ldb (byte 1 3) phase) 1)
                                          (ash (ldb (byte 1 7) phase) 2) (ash (ldb (byte 1 8) phase) 3))))
      (when (and (= s 17) (logbitp 5 (aud-fm-rhy fm)))
        (setf (aud-fm-tc-bits fm) (logior (ldb (byte 1 3) phase) (ash (ldb (byte 1 5) phase) 1))))
      (when (logbitp 5 (aud-fm-rhy fm))
        (let* ((hh (aud-fm-hh-bits fm)) (tc (aud-fm-tc-bits fm))
               (h2 (ldb (byte 1 0) hh)) (h3 (ldb (byte 1 1) hh)) (h7 (ldb (byte 1 2) hh)) (h8 (ldb (byte 1 3) hh))
               (t3 (ldb (byte 1 0) tc)) (t5 (ldb (byte 1 1) tc))
               (x (logior (logxor h2 h7) (logxor h3 t5) (logxor t3 t5))))
          (declare (type u32 hh tc h2 h3 h7 h8 t3 t5 x))
          (case s
            (13 (setf (aref (aud-fm-pg-out fm) s)
                      (logior (ash x 9) (if (= (logxor x (logand noise 1)) 1) #xD0 #x34))))
            (16 (setf (aref (aud-fm-pg-out fm) s) (logior (ash h8 9) (ash (logxor h8 (logand noise 1)) 8))))
            (17 (setf (aref (aud-fm-pg-out fm) s) (logior (ash x 9) #x80)))
            (t nil))))
      (setf (aud-fm-noise fm) (logior (ash noise -1) (ash (logand (logxor (ash noise -14) noise) 1) 22)))))
  nil)

(defun aud-fm-mod-value (fm src)
  "a modulation source's value now: an operator's output, its feedback, or 0"
  (declare (type aud-fm fm) (type u32 src))
  (cond ((< src 36) (aref (aud-fm-out fm) src))
        ((and (>= src +fm-fb+) (< src (+ +fm-fb+ 36))) (aref (aud-fm-fbmod fm) (- src +fm-fb+)))
        (t 0)))

(defun aud-fm-slot (fm s)
  "operator S's sample, in the chip's order: its feedback from its last two outputs, its envelope, its phase, its
   output"
  (declare (type aud-fm fm) (type u32 s))
  (let ((fb (aref (aud-fm-fb fm) (aud-fm-slot-chan s))))
    (declare (type u32 fb))
    (setf (aref (aud-fm-fbmod fm) s)
          (if (= fb 0) 0 (ash (+ (aref (aud-fm-prout fm) s) (aref (aud-fm-out fm) s)) (- fb 9))))
    (setf (aref (aud-fm-prout fm) s) (aref (aud-fm-out fm) s)))
  (aud-fm-envelope fm s)
  (aud-fm-phase fm s)
  (setf (aref (aud-fm-out fm) s)
        (aud-fm-wave (aref (aud-fm-wf fm) s)
                     (wrap 16 (+ (aref (aud-fm-pg-out fm) s) (aud-fm-mod-value fm (aref (aud-fm-mod fm) s))))
                     (aref (aud-fm-eg-out fm) s)))
  nil)

(defun aud-fm-chan-sum (fm c)
  "channel C's four summed outputs now"
  (declare (type aud-fm fm) (type u32 c))
  (+ (aud-fm-mod-value fm (fm-cho fm c 0)) (aud-fm-mod-value fm (fm-cho fm c 1))
     (aud-fm-mod-value fm (fm-cho fm c 2)) (aud-fm-mod-value fm (fm-cho fm c 3))))

(defun aud-fm-mix-side (fm side)
  "the sums of the left (SIDE 0: outputs A and C) or right (1: B and D) side over the 18 channels, now"
  (declare (type aud-fm fm) (type u32 side))
  (let ((m0 0) (m1 0))
    (declare (type s32 m0 m1))
    (dotimes (c 18)
      (let ((a (aud-fm-chan-sum fm c)) (o (aref (aud-fm-chan-out fm) c)))
        (declare (type s32 a) (type u32 o))
        (when (logbitp side o) (setq m0 (+ m0 a)))
        (when (logbitp (+ side 2) o) (setq m1 (+ m1 a)))))
    (setf (aref (aud-fm-mix fm) side) m0 (aref (aud-fm-mix fm) (+ side 2)) m1))
  nil)

(defun aud-fm-sample (fm nslots)
  "one sample of the chip (NSLOTS 36 an OPL3, 18 an OPL2): AUD-FM-OUTS takes A B C D, each saturated to 16 bits,
   the right side's the sample before's (the chip's order: see the file's head)"
  (declare (type aud-fm fm) (type u32 nslots))
  (setf (aref (aud-fm-outs fm) 1) (aud-sat16 (aref (aud-fm-mix fm) 1))
        (aref (aud-fm-outs fm) 3) (aud-sat16 (aref (aud-fm-mix fm) 3)))
  (dotimes (s 15) (aud-fm-slot fm s))
  (aud-fm-mix-side fm 0)
  (loop for s from 15 below 18 do (aud-fm-slot fm s))
  (setf (aref (aud-fm-outs fm) 0) (aud-sat16 (aref (aud-fm-mix fm) 0))
        (aref (aud-fm-outs fm) 2) (aud-sat16 (aref (aud-fm-mix fm) 2)))
  (when (= nslots 36) (loop for s from 18 below 33 do (aud-fm-slot fm s)))
  (aud-fm-mix-side fm 1)
  (when (= nslots 36) (loop for s from 33 below 36 do (aud-fm-slot fm s)))
  ;; the LFOs
  (when (= (logand (aud-fm-timer fm) #x3F) #x3F)
    (setf (aud-fm-tremolopos fm) (mod (+ (aud-fm-tremolopos fm) 1) 210)))
  (setf (aud-fm-tremolo fm)
        (ash (if (< (aud-fm-tremolopos fm) 105) (aud-fm-tremolopos fm) (- 210 (aud-fm-tremolopos fm)))
             (- (aud-fm-tremoloshift fm))))
  (when (= (logand (aud-fm-timer fm) #x3FF) #x3FF)
    (setf (aud-fm-vibpos fm) (logand (+ (aud-fm-vibpos fm) 1) 7)))
  (setf (aud-fm-timer fm) (logand (+ (aud-fm-timer fm) 1) #xFFFF))
  ;; the envelope's clock: every second sample, the counter's lowest set bit chooses the rates that step
  (when (= (aud-fm-eg-state fm) 1)
    (let ((shift 0) (tm (aud-fm-eg-timer fm)))
      (declare (type u32 shift) (type u64 tm))
      (loop while (and (< shift 13) (= (logand (ash tm (- shift)) 1) 0)) do (setq shift (+ shift 1)))
      (setf (aud-fm-eg-add fm) (if (> shift 12) 0 (+ shift 1))
            (aud-fm-eg-timer-lo fm) (logand tm 3))))
  (when (or (= (aud-fm-eg-timerrem fm) 1) (= (aud-fm-eg-state fm) 1))
    (if (= (aud-fm-eg-timer fm) #xFFFFFFFFF)
        (setf (aud-fm-eg-timer fm) 0 (aud-fm-eg-timerrem fm) 1)
        (setf (aud-fm-eg-timer fm) (+ (aud-fm-eg-timer fm) 1) (aud-fm-eg-timerrem fm) 0)))
  (setf (aud-fm-eg-state fm) (logxor (aud-fm-eg-state fm) 1))
  nil)

;;; ---- the registers of the OPL family --------------------------------------------------------------------
;;; The register file is the chip's (src/dev/audio/opl decodes the ports); its fields are written here, so a host that
;;; drives a real OPL takes the same register writes.

;; register 20h-35h's operator by the low 5 bits (-1: no operator there)
(defun aud-fm-reg-slot (r)
  (declare (type u32 r))
  (let ((lo (logand r 7)) (row (ash (logand r #x1F) -3)))
    (declare (type u32 lo row))
    (if (or (>= lo 6) (= row 3)) 255 (+ (* 6 row) lo))))

(defun aud-fm-write (fm reg v)
  "the OPL register REG (bit 8: the OPL3's second bank) written V"
  (declare (type aud-fm fm) (type u32 reg v))
  (let* ((hi (ldb (byte 1 8) reg)) (r (logand reg #xFF)) (sl (aud-fm-reg-slot r)) (s (+ (* 18 hi) sl))
         (ch (+ (* 9 hi) (logand r #xF))))
    (declare (type u32 hi r sl s ch))
    (case (ash r -4)
      (0 (cond ((and (= hi 1) (= r 4)) (aud-fm-set-4op fm v))
               ((and (= hi 1) (= r 5)) (setf (aud-fm-newm fm) (logand v 1)))
               ((and (= hi 0) (= r 8)) (setf (aud-fm-nts fm) (ldb (byte 1 6) v)))
               (t nil)))
      ((2 3) (when (/= sl 255)
               (setf (aref (aud-fm-am fm) s) (ldb (byte 1 7) v) (aref (aud-fm-vib fm) s) (ldb (byte 1 6) v)
                     (aref (aud-fm-egt fm) s) (ldb (byte 1 5) v) (aref (aud-fm-ksr fm) s) (ldb (byte 1 4) v)
                     (aref (aud-fm-mult fm) s) (logand v #xF))))
      ((4 5) (when (/= sl 255)
               (setf (aref (aud-fm-ksl fm) s) (ldb (byte 2 6) v) (aref (aud-fm-tl fm) s) (logand v #x3F))
               (aud-fm-ksl-update fm s)))
      ((6 7) (when (/= sl 255)
               (setf (aref (aud-fm-ar fm) s) (ldb (byte 4 4) v) (aref (aud-fm-dr fm) s) (logand v #xF))))
      ((8 9) (when (/= sl 255)
               (let ((l (ldb (byte 4 4) v)))
                 (declare (type u32 l))
                 (setf (aref (aud-fm-sl fm) s) (if (= l 15) #x1F l) (aref (aud-fm-rr fm) s) (logand v #xF)))))
      ((14 15) (when (/= sl 255)
                 (setf (aref (aud-fm-wf fm) s) (logand v (if (= (aud-fm-newm fm) 1) 7 3)))))
      (10 (when (< (logand r #xF) 9)
            (aud-fm-set-fnum fm ch (logior (logand (aref (aud-fm-fnum-reg fm) ch) #x300) v) (aref (aud-fm-block-reg fm) ch))))
      (11 (cond ((and (= r #xBD) (= hi 0))
                 (setf (aud-fm-tremoloshift fm) (+ (* 2 (logxor (ldb (byte 1 7) v) 1)) 2)
                       (aud-fm-vibshift fm) (logxor (ldb (byte 1 6) v) 1))
                 (aud-fm-set-rhythm fm v))
                ((< (logand r #xF) 9)
                 (aud-fm-set-fnum fm ch (logior (logand (aref (aud-fm-fnum-reg fm) ch) #xFF) (ash (logand v 3) 8))
                                  (ldb (byte 3 2) v))
                 (aud-fm-key-chan fm ch (ldb (byte 1 5) v)))
                (t nil)))
      (12 (when (< (logand r #xF) 9)
            (aud-fm-set-fbcon fm ch (ldb (byte 3 1) v) (logand v 1) (ldb (byte 4 4) v))))
      (t nil)))
  nil)

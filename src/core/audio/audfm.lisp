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
    (loop for i below 256 collect (round (* 1024d0 (expt 2d0 (/ (- 255 i) 256d0))))))
  (defun aud-fm-slot-chan-table ()
    (loop for s below 36
          collect (+ (* 9 (floor s 18)) (* 3 (floor (mod s 18) 6)) (mod s 3)))))

(defmacro define-fm-rom (var n elem-type table-fn)
  "Define compile-time baked ROM array VAR of N elements of ELEM-TYPE populated by TABLE-FN."
  `(progn
     (declaim (type (simple-array ,elem-type (,n)) ,var))
     (defparameter ,var (make-array ,n :element-type ',elem-type :initial-contents ',(funcall table-fn)))))

(define-fm-rom *aud-fm-logsin* 256 (unsigned-byte 16) aud-fm-logsin-table)
(define-fm-rom *aud-fm-exp* 256 (unsigned-byte 16) aud-fm-exp-table)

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
  (case lo (0 0) (1 (if (= t2 0) 1 0)) (2 (case t2
                                            ((0 2) 1)
                                            (t 0))) (t (if (< t2 3) 1 0))))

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
;; the chip's order: a side's sum is taken after this many of its bank's 18 operators
(defconstant +fm-left-after+ 15)

(defmacro fm-arr (type n init) `(make-array ,n :element-type ',type :initial-element ,init))

;; Single source of truth for AUD-FM slots and AUD-FM-RESET defaults:
;; operator arrays (36), channel arrays (18, cho 72), chip scalars, and output arrays (4).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *aud-fm-op-slots*
    '((mult u8 0) (ksr u8 0) (egt u8 0) (vib u8 0) (am u8 0) (ksl u8 0) (tl u8 0)
      (ar u8 0) (dr u8 0) (sl u8 0) (rr u8 0) (wf u8 0)
      (key u8 0)                                     ; bit 0 the channel's key, bit 1 the rhythm's
      (eg-rout u32 #x1FF) (eg-out u32 #x1FF) (eg-gen u8 +fm-release+) (eg-ksl u32 0)
      (pg-reset u8 0) (pg-phase u32 0) (pg-out u32 0)
      (out s32 0) (prout s32 0) (fbmod s32 0)
      (mod u8 +fm-none+)))                           ; its modulation source
  (defparameter *aud-fm-chan-slots*
    '((fnum u32 0) (block u32 0) (fnum-reg u32 0) (block-reg u32 0) (ksv u32 0)
      (fb u8 0) (con u8 0) (alg u8 0) (chtype u8 +fm-2op+)
      (cho u8 +fm-none+ 72)                          ; a channel's 4 summed outputs: operators, or none
      (chan-out u8 3)))                              ; outputs A-D on, a bit each (OPL2 mode: A and B)
  (defparameter *aud-fm-chip-slots*
    '((newm u8 0) (nts u8 0) (rhy u8 0)
      (vibpos u32 0) (vibshift u32 1)
      (tremolo u32 0) (tremolopos u32 0) (tremoloshift u32 4)
      (noise u32 1) (timer u32 0)
      (eg-timer u64 0) (eg-timerrem u8 0) (eg-state u8 0) (eg-add u32 0) (eg-timer-lo u32 0)
      (hh-bits u32 0) (tc-bits u32 0)))              ; the rhythm's phase bits: hh 2 3 7 8, tc 3 5
  (defparameter *aud-fm-out-slots*
    '((mix s32 0)                                    ; the sums A C (left side) and B D (right)
      (outs s32 0)))                                 ; the last sample: A B C D, clipped
  (defun aud-fm-acc (slot)
    (intern (concatenate 'string "AUD-FM-" (symbol-name slot)) :core)))

(defmacro define-aud-fm-struct ()
  "Define AUD-FM from the declarative *AUD-FM-*-SLOTS* tables."
  (flet ((arr-slot (spec default-n)
           (let ((name (first spec)) (ty (second spec)) (init (third spec))
                 (n (or (fourth spec) default-n)))
             `(,name (fm-arr ,ty ,n ,init) :type (simple-array ,ty (,n))))))
    `(defstruct (aud-fm (:conc-name aud-fm-))
       ,@(mapcar (lambda (s) (arr-slot s 36)) *aud-fm-op-slots*)
       ,@(mapcar (lambda (s) (arr-slot s 18)) *aud-fm-chan-slots*)
       ,@(mapcar (lambda (s) `(,(first s) ,(third s) :type ,(second s))) *aud-fm-chip-slots*)
       ,@(mapcar (lambda (s) (arr-slot s 4)) *aud-fm-out-slots*))))

(define-aud-fm-struct)

;; operator S's channel: a bank is 18 slots and 9 channels, 6 slots are 3 channels, a channel's second operator 3 on
(define-fm-rom *aud-fm-slot-chan* 36 (unsigned-byte 8) aud-fm-slot-chan-table)
(defun aud-fm-slot-chan (s)
  (declare (type u32 s))
  (aref *aud-fm-slot-chan* s))
;; and channel C's first operator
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

(defmacro define-aud-fm-reset ()
  "Define AUD-FM-RESET directly from the *AUD-FM-*-SLOTS* defaults so struct and reset never drift."
  `(defun aud-fm-reset (fm)
     "the chip at power-on: every operator released at full attenuation, every channel 2-op on outputs A and B"
     (declare (type aud-fm fm))
     (dotimes (s 36)
       (setf ,@(loop for spec in *aud-fm-op-slots*
                     append `((aref (,(aud-fm-acc (first spec)) fm) s) ,(third spec)))))
     (dotimes (c 18)
       (setf ,@(loop for spec in *aud-fm-chan-slots*
                     unless (fourth spec)
                       append `((aref (,(aud-fm-acc (first spec)) fm) c) ,(third spec))))
       (dotimes (k 4) (setf (fm-cho fm c k) +fm-none+)))
     (setf ,@(loop for spec in *aud-fm-chip-slots*
                   append `((,(aud-fm-acc (first spec)) fm) ,(third spec))))
     (dotimes (k 4)
       (setf ,@(loop for spec in *aud-fm-out-slots*
                     append `((aref (,(aud-fm-acc (first spec)) fm) k) ,(third spec)))))
     (dotimes (c 18) (aud-fm-setup-alg fm c))
     nil))

(define-aud-fm-reset)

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
    (declare (type (unsigned-byte 13) l))
    (ldb (byte 16 (ldb (byte 5 0) (ash l -8))) (ash (aref *aud-fm-exp* (logand l #xFF)) 1))))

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

(defun aud-fm-mod-value (fm src)
  "a modulation source's value now: an operator's output, its feedback, or 0"
  (declare (type aud-fm fm) (type u32 src))
  (cond ((< src 36) (aref (aud-fm-out fm) src))
        ((and (>= src +fm-fb+) (< src (+ +fm-fb+ 36))) (aref (aud-fm-fbmod fm) (- src +fm-fb+)))
        (t 0)))

(defun aud-fm-chan-sum (fm c)
  "channel C's four summed outputs now"
  (declare (type aud-fm fm) (type u32 c))
  (+ (aud-fm-mod-value fm (fm-cho fm c 0)) (aud-fm-mod-value fm (fm-cho fm c 1))
     (aud-fm-mod-value fm (fm-cho fm c 2)) (aud-fm-mod-value fm (fm-cho fm c 3))))

(defun aud-fm-rhythm-x (fm)
  "the bit that the hi-hat's and the cymbal's phases share, of the hi-hat's and the cymbal's kept phase bits"
  (declare (type aud-fm fm))
  (let* ((hh (aud-fm-hh-bits fm)) (tc (aud-fm-tc-bits fm))
         (h2 (ldb (byte 1 0) hh)) (h3 (ldb (byte 1 1) hh)) (h7 (ldb (byte 1 2) hh))
         (t3 (ldb (byte 1 0) tc)) (t5 (ldb (byte 1 1) tc)))
    (declare (type u32 hh tc h2 h3 h7 t3 t5))
    (logior (logxor h2 h7) (logxor h3 t5) (logxor t3 t5))))

;;; One operator, a sample: its feedback from its last two outputs, its envelope (the attenuation for this sample is
;;; taken before the level moves), its phase, its output. S is the operator's slot, 0..35.
(defvoice aud-fm-op (s 36)
  (:let (c u32 (aud-fm-slot-chan s)))
  (:let (fb u32 (aref (aud-fm-fb fm) c)) (rout u32 (aref (aud-fm-eg-rout fm) s)) (gen u32 (aref (aud-fm-eg-gen fm) s))
        (key u32 (aref (aud-fm-key fm) s)))
  (:set (aref (aud-fm-fbmod fm) s)
        (if (= fb 0) 0
            (sext 32 (ldb (byte 32 (ldb (byte 4 0) (- 9 fb))) (+ (aref (aud-fm-prout fm) s) (aref (aud-fm-out fm) s))))))
  (:set (aref (aud-fm-prout fm) s) (aref (aud-fm-out fm) s))
  ;; the envelope: the attenuation heard now (the level, TL, the key scale level and the tremolo) ...
  (:set (aref (aud-fm-eg-out fm) s)
        (+ rout (* 4 (aref (aud-fm-tl fm) s))
           (ldb (byte 32 (ldb (byte 4 0) (aud-fm-ksl-shift (aref (aud-fm-ksl fm) s)))) (aref (aud-fm-eg-ksl fm) s))
           (if (= (aref (aud-fm-am fm) s) 1) (aud-fm-tremolo fm) 0)))
  ;; ... then the rate of its stage (a key while released starts the attack again), 4 x the register + the key scale,
  (:let (reset u32 (if (and (/= key 0) (= gen +fm-release+)) 1 0)))
  (:let (reg-rate u32 (if (= reset 1)
                          (aref (aud-fm-ar fm) s)
                          (case gen
                            (0 (aref (aud-fm-ar fm) s))
                            (1 (aref (aud-fm-dr fm) s))
                            (2 (if (= (aref (aud-fm-egt fm) s) 0) (aref (aud-fm-rr fm) s) 0))
                            (t (aref (aud-fm-rr fm) s))))))
  (:set (aref (aud-fm-pg-reset fm) s) reset)
  (:let (rate u32 (+ (if (= (aref (aud-fm-ksr fm) s) 0) (ash (aref (aud-fm-ksv fm) c) -2) (aref (aud-fm-ksv fm) c))
                     (* 4 reg-rate))))
  (:let (rate-hi u32 (if (logbitp 4 (ash rate -2)) 15 (ash rate -2))) (rate-lo u32 (logand rate 3)))
  ;; the step of this sample: below rate 48 by the 36-bit counter, above it at every sample
  (:let (shift u32 (cond ((= reg-rate 0) 0)
                         ((< rate-hi 12)
                          (if (= (aud-fm-eg-state fm) 1)
                              (case (+ rate-hi (aud-fm-eg-add fm))
                                (12 1)
                                (13 (logand (ash rate-lo -1) 1))
                                (14 (logand rate-lo 1))
                                (t 0))
                              0))
                         (t (let ((x (+ (logand rate-hi 3) (aud-fm-incstep rate-lo (aud-fm-eg-timer-lo fm)))))
                              (declare (type u32 x))
                              (cond ((logbitp 2 x) 3) ((= x 0) (aud-fm-eg-state fm)) (t x)))))))
  ;; an attack at rate 15 is instant; a level that is all but silent is silent, outside the attack
  (:let (off u32 (if (= (logand rout #x1F8) #x1F8) 1 0)))
  (:let (r u32 (cond ((and (= reset 1) (= rate-hi 15)) 0)
                     ((and (/= gen +fm-attack+) (= reset 0) (= off 1)) #x1FF)
                     (t rout)))
        (inc s32 0))
  ;; the four stages
  (:branch (:while (= gen +fm-attack+))
           (:branch (:while (= rout 0)) (:set (aref (aud-fm-eg-gen fm) s) +fm-decay+))
           (:branch (:while (and (/= rout 0) (/= key 0) (> shift 0) (/= rate-hi 15)))
                    (:set inc (sext 32 (ldb (byte 32 (ldb (byte 3 0) (- 4 shift))) (- -1 rout))))))
  (:branch (:while (= gen +fm-decay+))
           (:branch (:while (= (ash rout -4) (aref (aud-fm-sl fm) s)))
                    (:set (aref (aud-fm-eg-gen fm) s) +fm-sustain+))
           (:branch (:while (and (/= (ash rout -4) (aref (aud-fm-sl fm) s)) (= off 0) (= reset 0) (> shift 0)))
                    (:set inc (ash 1 (ldb (byte 2 0) (1- shift))))))
  (:branch (:while (and (>= gen +fm-sustain+) (= off 0) (= reset 0) (> shift 0)))   ; sustain and release
           (:set inc (ash 1 (ldb (byte 2 0) (1- shift)))))
  (:set (aref (aud-fm-eg-rout fm) s) (logand (+ r inc) #x1FF))
  (:branch (:while (= reset 1)) (:set (aref (aud-fm-eg-gen fm) s) +fm-attack+))
  (:branch (:while (= key 0)) (:set (aref (aud-fm-eg-gen fm) s) +fm-release+))
  ;; the phase: the F-number, moved by the vibrato, << the block >> 1, x the multiple, added to 32 bits
  (:let (fnum u32 (aref (aud-fm-fnum fm) c)) (pos u32 (aud-fm-vibpos fm)))
  (:let (depth u32 (cond ((= (logand pos 3) 0) 0)
                         ((logbitp 0 pos) (ash (logand (ash fnum -7) 7) -1))
                         (t (logand (ash fnum -7) 7)))))
  (:let (vib u32 (ldb (byte 32 (ldb (byte 5 0) (aud-fm-vibshift fm))) depth)))
  (:let (f u32 (if (= (aref (aud-fm-vib fm) s) 1) (if (logbitp 2 pos) (- fnum vib) (+ fnum vib)) fnum)))
  (:let (base u32 (ash (ash (ldb (byte 16 0) f) (ldb (byte 3 0) (aref (aud-fm-block fm) c))) -1))
        (phase u32 (logand (ash (aref (aud-fm-pg-phase fm) s) -9) #xFFFF))
        (noise u32 (aud-fm-noise fm)))
  (:branch (:while (= (aref (aud-fm-pg-reset fm) s) 1)) (:set (aref (aud-fm-pg-phase fm) s) 0))
  (:set (aref (aud-fm-pg-phase fm) s)
        (wrap 32 (+ (aref (aud-fm-pg-phase fm) s) (ash (* base (aud-fm-mult2 (aref (aud-fm-mult fm) s))) -1))))
  (:set (aref (aud-fm-pg-out fm) s) phase)
  ;; the rhythm: the hi-hat (slot 13), snare (16) and cymbal (17) take their phases from phase bits and the noise
  (:branch (:while (= s 13))
           (:set (aud-fm-hh-bits fm) (logior (ldb (byte 1 2) phase) (ash (ldb (byte 1 3) phase) 1)
                                             (ash (ldb (byte 1 7) phase) 2) (ash (ldb (byte 1 8) phase) 3))))
  (:branch (:while (and (logbitp 5 (aud-fm-rhy fm)) (= s 13)))
           (:let (x u32 (aud-fm-rhythm-x fm)))
           (:set (aref (aud-fm-pg-out fm) s) (logior (ash x 9) (if (= (logxor x (logand noise 1)) 1) #xD0 #x34))))
  (:branch (:while (and (logbitp 5 (aud-fm-rhy fm)) (= s 16)))
           (:let (h8 u32 (ldb (byte 1 3) (aud-fm-hh-bits fm))))
           (:set (aref (aud-fm-pg-out fm) s) (logior (ash h8 9) (ash (logxor h8 (logand noise 1)) 8))))
  (:branch (:while (and (logbitp 5 (aud-fm-rhy fm)) (= s 17)))
           (:set (aud-fm-tc-bits fm) (logior (ldb (byte 1 3) phase) (ash (ldb (byte 1 5) phase) 1)))
           (:set (aref (aud-fm-pg-out fm) s) (logior (ash (aud-fm-rhythm-x fm) 9) #x80)))
  (:set (aud-fm-noise fm) (logior (ash noise -1) (ash (logand (logxor (ash noise -14) noise) 1) 22)))
  ;; the output: the waveform at the phase, moved by its modulator
  (:set (aref (aud-fm-out fm) s)
        (aud-fm-wave (aref (aud-fm-wf fm) s)
                     (wrap 16 (+ (aref (aud-fm-pg-out fm) s) (aud-fm-mod-value fm (aref (aud-fm-mod fm) s))))
                     (aref (aud-fm-eg-out fm) s))))

;;; The sums. MIX keeps them: the right side's (1, 3) are read by the next sample, its outputs; the left's (0, 2) are
;;; kept so that the state is the same.
(defvoice aud-fm-right-before ()
  (:set (aref (aud-fm-outs fm) 1) (aud-sat16 (aref (aud-fm-mix fm) 1)))
  (:set (aref (aud-fm-outs fm) 3) (aud-sat16 (aref (aud-fm-mix fm) 3))))

(defvoice aud-fm-left (c 18)
  (:let (a s32 (aud-fm-chan-sum fm c)) (o u32 (aref (aud-fm-chan-out fm) c)))
  (:branch (:while (logbitp 0 o)) (:send left-a a))
  (:branch (:while (logbitp 2 o)) (:send left-c a)))

(defvoice aud-fm-left-out ()
  (:set (aref (aud-fm-mix fm) 0) left-a)
  (:set (aref (aud-fm-mix fm) 2) left-c)
  (:set (aref (aud-fm-outs fm) 0) (aud-sat16 left-a))
  (:set (aref (aud-fm-outs fm) 2) (aud-sat16 left-c)))

(defvoice aud-fm-right (c 18)
  (:let (a s32 (aud-fm-chan-sum fm c)) (o u32 (aref (aud-fm-chan-out fm) c)))
  (:branch (:while (logbitp 1 o)) (:send right-b a))
  (:branch (:while (logbitp 3 o)) (:send right-d a)))

(defvoice aud-fm-right-keep ()
  (:set (aref (aud-fm-mix fm) 1) right-b)
  (:set (aref (aud-fm-mix fm) 3) right-d))

;;; The LFOs, by the chip's sample counter: the tremolo a triangle of 210 steps, one every 64 samples; the vibrato 8
;;; steps, one every 1024.
(defvoice aud-fm-tremolo-lfo ()
  (:branch (:while (= (logand (aud-fm-timer fm) #x3F) #x3F))
           (:set (aud-fm-tremolopos fm) (mod (+ (aud-fm-tremolopos fm) 1) 210)))
  (:set (aud-fm-tremolo fm)
        (ldb (byte 32 (ldb (byte 5 0) (aud-fm-tremoloshift fm)))
             (if (< (aud-fm-tremolopos fm) 105) (aud-fm-tremolopos fm) (- 210 (aud-fm-tremolopos fm))))))

(defvoice aud-fm-vibrato-lfo ()
  (:while (= (logand (aud-fm-timer fm) #x3FF) #x3FF))
  (:set (aud-fm-vibpos fm) (logand (+ (aud-fm-vibpos fm) 1) 7)))

;;; The envelope's clock: every second sample, the 36-bit counter's lowest set bit chooses the rates that step.
(defvoice aud-fm-eg-clock ()
  (:set (aud-fm-timer fm) (logand (+ (aud-fm-timer fm) 1) #xFFFF))
  (:branch (:while (= (aud-fm-eg-state fm) 1))
           (:let (tm (unsigned-byte 36) (ldb (byte 36 0) (aud-fm-eg-timer fm))))
           (:let (low u32 (ctz 13 tm)))
           (:set (aud-fm-eg-add fm) (if (> low 12) 0 (1+ low)))
           (:set (aud-fm-eg-timer-lo fm) (logand tm 3)))
  (:branch (:while (or (= (aud-fm-eg-timerrem fm) 1) (= (aud-fm-eg-state fm) 1)))
           (:let (tm (unsigned-byte 36) (ldb (byte 36 0) (aud-fm-eg-timer fm))))
           (:branch (:while (= tm #xFFFFFFFFF)) (:set (aud-fm-eg-timer fm) 0) (:set (aud-fm-eg-timerrem fm) 1))
           (:branch (:while (/= tm #xFFFFFFFFF)) (:set (aud-fm-eg-timer fm) (1+ tm)) (:set (aud-fm-eg-timerrem fm) 0)))
  (:set (aud-fm-eg-state fm) (logxor (aud-fm-eg-state fm) 1)))

;;; One sample of the chip (NSLOTS 36 an OPL3, 18 an OPL2), in the chip's order: AUD-FM-OUTS takes A B C D, each
;;; saturated to 16 bits, the right side's the sample before's (see the file's head).
(defvoices aud-fm-sample (aud-fm-right-before
                          (aud-fm-op 0 +fm-left-after+) aud-fm-left (aud-fm-op +fm-left-after+ 18) aud-fm-left-out
                          (aud-fm-op 18 (min (+ 18 +fm-left-after+) nslots)) aud-fm-right aud-fm-right-keep
                          (aud-fm-op (+ 18 +fm-left-after+) nslots)
                          aud-fm-tremolo-lfo aud-fm-vibrato-lfo aud-fm-eg-clock)
  :args ((fm aud-fm) (nslots u32)))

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

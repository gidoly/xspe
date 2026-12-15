;;;; audwt.lisp - the audio state's wavetable voices: samples in a memory, loops, ramps, pitch from notes, pan, LFOs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A bank of up to 64 voices (docs/audio.md, "Wavetable voices"), each
;;;; playing a sample from the bank's memory (1 MiB: a card's DRAM, or samples
;;;; a console's player decoded into it):
;;;; the chip-level part a GUS's GF1 programs register by register, and the
;;;; note-level part (key-on and key-off of an instrument at a note) a
;;;; sequence player or a MIDI synthesizer drives. Integers only, each
;;;; rounding named:
;;;;
;;;;   position  a sample index with +WT-FRAC+ (16) bits of fraction, a u64;
;;;;             the step a frame is a u32 of the same scale. The GF1's 20.9
;;;;             addresses are its scale times 2^7, exactly
;;;;   fetch     8-bit samples (signed, or unsigned with the bank's flag) as
;;;;             s16 by a shift of 8; 16-bit samples little-endian. The GF1's
;;;;             16-bit addressing (its 256 KiB banks) is the bank's mode
;;;;   between   linear, by the fraction's top 9 bits (the GF1's): s0 x (512 -
;;;;             f) + s1 x f, shifted right by 9 (floored); or none (hold); or
;;;;             linear only while the step is below one sample (the GF1's)
;;;;   loop      at the end (forward) or the start (backward): the overshoot
;;;;             taken from the other end (loop), or reflected (bidi), or the
;;;;             voice stops there; an IRQ flag at the end if asked
;;;;   volume    a ramp of a level, in one of two scales: the GF1's 12-bit log
;;;;             (4-bit exponent e, 8-bit mantissa m: the Q15 gain (256 + m) x
;;;;             2^e / 2^9, floored: the law of [GUS-SDK]'s VOL1.C table, full
;;;;             scale 511/512) or a linear Q15 level. A ramp
;;;;             adds its increment every PERIOD frames (the GF1's 1, 8, 64,
;;;;             512) toward its end, loops or bounces as the wave does, sets
;;;;             its IRQ flag at the end if asked
;;;;   pan       a Q15 gain a side (the card's table or AUD-PAN-GAIN's law)
;;;;   mix       sample x volume gain (AUD-Q15), x the side's gain (AUD-Q15),
;;;;             summed over the voices in s32, saturated once (AUD-SAT16)
;;;;
;;;; Notes: an instrument (AUD-WTI) is a sample (start, loop start and end,
;;;; its mode), its root note and fine tune in cents, its rate, and an ADSR
;;;; of linear Q15 levels and per-frame increments. AUD-WT-KEY-ON sets a voice
;;;; from it: the step is the sample's rate over the bank's, times 2 to the
;;;; (note - root) x 100 + fine + bend cents / 1200, from *AUD-WT-CENTS* (2 to
;;;; the c/1200 for c in 0..1199 in Q16, rounded at transpile time), the
;;;; products floored. AUD-WT-KEY-OFF starts the release. A voice's LFO (a
;;;; triangle, its 16-bit phase moved by its rate each frame) adds its depth
;;;; in cents to the pitch and in level to the volume each frame.
;;;;
;;;; How the N64's sequence player maps (its libultra synthesizer, not yet
;;;; described in xspe): a sound bank's ALWaveTable is a sample here (its
;;;; ADPCM decoded into the bank's memory as 16-bit first, its loop as the
;;;; loop), an ALInstrument's ALSound is an instrument (keymap's keybase and
;;;; detune the root and fine tune, its ALEnvelope the ADSR in linear Q15,
;;;; its pan the pan), the sequence player's note on and off are AUD-WT-KEY-ON
;;;; and -KEY-OFF, its pitch bend the bend, its vibrato and tremolo the LFO.
;;;; The audio microcode's own resampler and envelope (ABI's RESAMPLE and
;;;; ENVMIXER) are the HLE's to match: with the hold rule they are not this
;;;; file's; a high-level path renders the notes here instead of running the
;;;; microcode.

(in-package :core)

(defconstant +wt-voices+ 64)
(defconstant +wt-mem+ #x100000)   ; the bank's memory: 1 MiB (a GUS's most DRAM)
(defconstant +wt-frac+ 16)
;; a voice's mode bits
(defconstant +wt-on+ 1)          ; it plays
(defconstant +wt-16bit+ 2)
(defconstant +wt-loop+ 4)
(defconstant +wt-bidi+ 8)
(defconstant +wt-back+ 16)       ; it moves backward
(defconstant +wt-irq+ 32)        ; the IRQ flag at the end
(defconstant +wt-unsigned+ 64)   ; 8-bit samples unsigned
;; a ramp's mode bits (the same meanings for its level)
(defconstant +wtr-on+ 1)
(defconstant +wtr-loop+ 4)
(defconstant +wtr-bidi+ 8)
(defconstant +wtr-back+ 16)
(defconstant +wtr-irq+ 32)
;; the volume's scale
(defconstant +wt-log12+ 0)
(defconstant +wt-linear+ 1)
;; the ADSR's stages
(defconstant +wt-env-off+ 0)
(defconstant +wt-env-attack+ 1)
(defconstant +wt-env-decay+ 2)
(defconstant +wt-env-sustain+ 3)
(defconstant +wt-env-release+ 4)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun aud-wt-cents-table ()
    (loop for c below 1200 collect (round (* 65536 (expt 2d0 (/ c 1200d0)))))))
(defmacro aud-wt-cents-literal () `(make-array 1200 :element-type '(unsigned-byte 32) :initial-contents ',(aud-wt-cents-table)))
(declaim (type (simple-array (unsigned-byte 32) (1200)) *aud-wt-cents*))
(defparameter *aud-wt-cents* (aud-wt-cents-literal))

(defmacro wt-arr (type init) `(make-array +wt-voices+ :element-type ',type :initial-element ,init))

(defstruct (aud-wt (:conc-name aud-wt-))
  (mem (make-array +wt-mem+ :element-type '(unsigned-byte 8) :initial-element 0)
   :type (simple-array (unsigned-byte 8) (1048576)))
  (mask #xFFFFF :type u32)         ; the memory's address mask (its size - 1)
  (gf1-16 0 :type u8)              ; 1: 16-bit samples by the GF1's address translation
  (interp 1 :type u8)              ; 1 linear, 0 hold, 2 linear when the step is below 1 sample (the GF1's)
  (scale 0 :type u8)               ; +wt-log12+ or +wt-linear+
  (rate 44100 :type u32)           ; the bank's frames a second
  (voices 32 :type u32)            ; the voices it runs
  (mode (wt-arr u8 0) :type (simple-array u8 (64)))
  (pos (wt-arr u64 0) :type (simple-array u64 (64)))
  (step (wt-arr u32 0) :type (simple-array u32 (64)))
  (start (wt-arr u64 0) :type (simple-array u64 (64)))
  (end (wt-arr u64 0) :type (simple-array u64 (64)))
  ;; the volume ramp: level, its start and end, increment, period, the frames to its next step
  (vmode (wt-arr u8 0) :type (simple-array u8 (64)))
  (vol (wt-arr s32 0) :type (simple-array s32 (64)))
  (vstart (wt-arr s32 0) :type (simple-array s32 (64)))
  (vend (wt-arr s32 0) :type (simple-array s32 (64)))
  (vinc (wt-arr s32 0) :type (simple-array s32 (64)))
  (vperiod (wt-arr u32 1) :type (simple-array u32 (64)))
  (vcount (wt-arr u32 0) :type (simple-array u32 (64)))
  (gl (wt-arr s32 23170) :type (simple-array s32 (64)))
  (gr (wt-arr s32 23170) :type (simple-array s32 (64)))
  ;; the LFO: phase, rate, depth in cents and in level
  (lphase (wt-arr u32 0) :type (simple-array u32 (64)))
  (lrate (wt-arr u32 0) :type (simple-array u32 (64)))
  (lpitch (wt-arr s32 0) :type (simple-array s32 (64)))
  (lvol (wt-arr s32 0) :type (simple-array s32 (64)))
  ;; the notes: the step before the LFO, the ADSR's stage and its instrument
  (base-step (wt-arr u32 0) :type (simple-array u32 (64)))
  (env (wt-arr u8 0) :type (simple-array u8 (64)))
  (inst (wt-arr u32 0) :type (simple-array u32 (64)))
  (irq-wave 0 :type u64)
  (irq-vol 0 :type u64)
  (last (wt-arr s32 0) :type (simple-array s32 (64))))   ; each voice's last sample (a test's view)

;;; ---- instruments ---------------------------------------------------------------------------------------

(defmacro wti-arr (type init) `(make-array 128 :element-type ',type :initial-element ,init))

(defstruct (aud-wti (:conc-name aud-wti-))
  (start (wti-arr u32 0) :type (simple-array u32 (128)))      ; sample indices
  (lstart (wti-arr u32 0) :type (simple-array u32 (128)))
  (lend (wti-arr u32 0) :type (simple-array u32 (128)))
  (mode (wti-arr u8 0) :type (simple-array u8 (128)))         ; +wt-16bit+ +wt-loop+ +wt-bidi+ +wt-unsigned+
  (root (wti-arr u8 60) :type (simple-array u8 (128)))
  (fine (wti-arr s32 0) :type (simple-array s32 (128)))       ; cents
  (rate (wti-arr u32 44100) :type (simple-array u32 (128)))   ; the sample's frames a second at its root
  (attack (wti-arr s32 32767) :type (simple-array s32 (128))) ; Q15 a frame to full
  (decay (wti-arr s32 0) :type (simple-array s32 (128)))      ; Q15 a frame down to sustain
  (sustain (wti-arr s32 32767) :type (simple-array s32 (128)))
  (release (wti-arr s32 32767) :type (simple-array s32 (128))))

;;; ---- the chip-level part ---------------------------------------------------------------------------------

(defun aud-wt-log-gain (v)
  "the Q15 gain of the GF1's 12-bit log volume V: (256 + mantissa) x 2^exponent / 2^9, floored ([GUS-SDK]
   VOL1.C's table: the linear value (256 + m) x 2^e / 2^15, here times 64)"
  (declare (type s32 v))
  (let ((x (max 0 (min 4095 v))))
    (declare (type s32 x))
    (ash (ash (+ 256 (logand x 255)) (ash x -8)) -9)))

(defun aud-wt-gain (w v)
  "the Q15 gain of voice V's volume level"
  (declare (type aud-wt w) (type u32 v))
  (let ((l (+ (aref (aud-wt-vol w) v) (aud-wt-lfo-value w v (aref (aud-wt-lvol w) v)))))
    (declare (type s32 l))
    (if (= (aud-wt-scale w) +wt-log12+) (aud-wt-log-gain l) (max 0 (min 32767 l)))))

(defun aud-wt-lfo-value (w v depth)
  "voice V's LFO, a triangle of its 16-bit phase, times DEPTH (floored)"
  (declare (type aud-wt w) (type u32 v) (type s32 depth))
  (if (= depth 0) 0
      (let* ((p (logand (aref (aud-wt-lphase w) v) #xFFFF))
             (tri (cond ((< p #x4000) (* p 2)) ((< p #xC000) (- #x10000 (* p 2))) (t (- (* p 2) #x20000)))))
        (declare (type u32 p) (type s32 tri))
        ;; TRI runs -32768 .. 32768
        (ash (* tri depth) -15))))

(defun aud-wt-fetch (w v idx)
  "the s16 sample at index IDX of voice V's sample"
  (declare (type aud-wt w) (type u32 v) (type u64 idx))
  (let ((mem (aud-wt-mem w)) (m (aref (aud-wt-mode w) v)) (mask (aud-wt-mask w)))
    (declare (type u32 m mask))
    (if (= (logand m +wt-16bit+) 0)
        (let ((b (aref mem (logand idx mask))))
          (declare (type u32 b))
          (ash (if (= (logand m +wt-unsigned+) 0) (sext 8 b) (- b 128)) 8))
        (let ((a (if (= (aud-wt-gf1-16 w) 1)
                     (logior (logand idx #xC0000) (logand (ash idx 1) #x3FFFE))
                     (logand (* idx 2) mask))))
          (declare (type u32 a))
          (sext 16 (logior (aref mem (logand a mask)) (ash (aref mem (logand (+ a 1) mask)) 8)))))))

(defun aud-wt-voice-sample (w v)
  "voice V's sample at its position, between two by the rule"
  (declare (type aud-wt w) (type u32 v))
  (let* ((p (aref (aud-wt-pos w) v)) (i (ash p (- +wt-frac+))) (s0 (aud-wt-fetch w v i)))
    (declare (type u64 p i) (type s32 s0))
    (if (or (= (aud-wt-interp w) 0) (and (= (aud-wt-interp w) 2) (>= (aref (aud-wt-step w) v) (ash 1 +wt-frac+))))
        s0
        (let ((f (logand (ash p (- 9 +wt-frac+)) 511)))
          (declare (type u32 f))
          (if (= f 0) s0
              (ash (+ (* s0 (- 512 f)) (* (aud-wt-fetch w v (+ i 1)) f)) -9))))))

(declaim (type u32 *wt-mode* *wt-hit*))
(defparameter *wt-mode* 0)   ; WT-BOUNDS's new mode bits
(defparameter *wt-hit* 0)    ; 1: it met an end

(defun wt-bounds (pos start end mode)
  "a move past START or END by the loop rule: -> the new position; *WT-MODE* the new mode bits"
  (declare (type s64 pos start end) (type u32 mode))
  (let ((m mode))
    (declare (type u32 m))
    (cond ((/= (logand m +wt-back+) 0)
           (if (> pos start)
               (progn (setq *wt-hit* 0) pos)
               (let ((diff (- start pos)))
                 (declare (type s64 diff))
                 (setq *wt-hit* 1)
                 (cond ((/= (logand m +wt-loop+) 0)
                        (when (/= (logand m +wt-bidi+) 0) (setq m (logxor m +wt-back+)))
                        (setq *wt-mode* m)
                        (if (/= (logand m +wt-back+) 0) (- end diff) (+ start diff)))
                       (t (setq *wt-mode* (logand m (lognot +wt-on+))) start)))))
          ((< pos end) (setq *wt-hit* 0) pos)
          (t (let ((diff (- pos end)))
               (declare (type s64 diff))
               (setq *wt-hit* 1)
               (cond ((/= (logand m +wt-loop+) 0)
                      (when (/= (logand m +wt-bidi+) 0) (setq m (logxor m +wt-back+)))
                      (setq *wt-mode* m)
                      (if (/= (logand m +wt-back+) 0) (- end diff) (+ start diff)))
                     (t (setq *wt-mode* (logand m (lognot +wt-on+))) end)))))))

(defun aud-wt-advance (w v)
  "voice V's position moved by its step (and its LFO), its loop rule at the ends"
  (declare (type aud-wt w) (type u32 v))
  (let* ((m (aref (aud-wt-mode w) v))
         (dp (aud-wt-lfo-value w v (aref (aud-wt-lpitch w) v)))
         (st (if (= dp 0) (aref (aud-wt-step w) v) (aud-wt-bend (aref (aud-wt-step w) v) dp)))
         (p (aref (aud-wt-pos w) v))
         (np (if (/= (logand m +wt-back+) 0) (- p st) (+ p st))))
    (declare (type u32 m st) (type s32 dp) (type s64 p np))
    (setq *wt-mode* m)
    (let ((q (wt-bounds np (aref (aud-wt-start w) v) (aref (aud-wt-end w) v) m)))
      (declare (type s64 q))
      (setf (aref (aud-wt-pos w) v) (max 0 q) (aref (aud-wt-mode w) v) *wt-mode*)
      (when (and (= *wt-hit* 1) (/= (logand m +wt-irq+) 0))
        (setf (aud-wt-irq-wave w) (logior (aud-wt-irq-wave w) (ash 1 v))))))
  nil)

(defun aud-wt-ramp (w v)
  "voice V's volume ramp: its increment every PERIOD frames, toward its end, the loop rule there"
  (declare (type aud-wt w) (type u32 v))
  (let ((m (aref (aud-wt-vmode w) v)))
    (declare (type u32 m))
    (when (/= (logand m +wtr-on+) 0)
      (if (> (aref (aud-wt-vcount w) v) 1)
          (setf (aref (aud-wt-vcount w) v) (- (aref (aud-wt-vcount w) v) 1))
          (let* ((inc (aref (aud-wt-vinc w) v)) (l (aref (aud-wt-vol w) v))
                 (nl (if (/= (logand m +wtr-back+) 0) (- l inc) (+ l inc))))
            (declare (type s32 inc l nl))
            (setf (aref (aud-wt-vcount w) v) (aref (aud-wt-vperiod w) v))
            (setq *wt-mode* m)
            (let ((q (wt-bounds nl (aref (aud-wt-vstart w) v) (aref (aud-wt-vend w) v) m)))
              (declare (type s64 q))
              (setf (aref (aud-wt-vol w) v) q (aref (aud-wt-vmode w) v) *wt-mode*)
              (when (= *wt-hit* 1)
                (when (/= (logand m +wtr-irq+) 0)
                  (setf (aud-wt-irq-vol w) (logior (aud-wt-irq-vol w) (ash 1 v))))
                (aud-wt-env-next w v)))))))
  nil)

(defun aud-wt-frame (w)
  "one frame of the bank at its rate: every running voice mixed (-> left in the low 16 bits, right in the high),
   then moved"
  (declare (type aud-wt w))
  (let ((l 0) (r 0))
    (declare (type s32 l r))
    (dotimes (v (aud-wt-voices w))
      (let ((m (aref (aud-wt-mode w) v)))
        (declare (type u32 m))
        (when (/= (logand m +wt-on+) 0)
          (let* ((s (aud-wt-voice-sample w v)) (g (aud-q15 s (aud-wt-gain w v))))
            (declare (type s32 s g))
            (setf (aref (aud-wt-last w) v) s)
            (setq l (+ l (aud-q15 g (aref (aud-wt-gl w) v))) r (+ r (aud-q15 g (aref (aud-wt-gr w) v))))
            (aud-wt-advance w v)))
        (aud-wt-ramp w v)
        (unless (= (aref (aud-wt-lrate w) v) 0)
          (setf (aref (aud-wt-lphase w) v) (logand (+ (aref (aud-wt-lphase w) v) (aref (aud-wt-lrate w) v)) #xFFFF)))))
    (logior (logand (aud-sat16 l) #xFFFF) (ash (logand (aud-sat16 r) #xFFFF) 16))))

;;; ---- the note-level part -----------------------------------------------------------------------------------

(defun aud-wt-bend (step cents)
  "STEP x 2^(CENTS/1200): the octaves by shifts, the rest by *AUD-WT-CENTS*, the product floored"
  (declare (type u32 step) (type s32 cents))
  (let* ((oct (floor cents 1200)) (c (- cents (* oct 1200)))
         (x (ash (* step (aref *aud-wt-cents* c)) -16)))
    (declare (type s32 oct c) (type u64 x))
    (min #xFFFFFFFF (if (>= oct 0) (ash x (min oct 16)) (ash x (max oct -32))))))

(defun aud-wt-note-step (w rate cents)
  "the step of a sample of RATE frames a second played CENTS above its root, at the bank's rate"
  (declare (type aud-wt w) (type u32 rate) (type s32 cents))
  (aud-wt-bend (floor (ash rate +wt-frac+) (aud-wt-rate w)) cents))

(defun aud-wt-env-next (w v)
  "voice V's ADSR after its ramp reached its end: attack -> decay -> sustain; the release's end stops the voice"
  (declare (type aud-wt w) (type u32 v))
  (case (aref (aud-wt-env w) v)
    (1 (setf (aref (aud-wt-env w) v) +wt-env-decay+
             (aref (aud-wt-vmode w) v) (logior +wtr-on+ +wtr-back+)))
    (2 (setf (aref (aud-wt-env w) v) +wt-env-sustain+ (aref (aud-wt-vmode w) v) 0))
    (4 (setf (aref (aud-wt-env w) v) +wt-env-off+ (aref (aud-wt-vmode w) v) 0
             (aref (aud-wt-mode w) v) (logand (aref (aud-wt-mode w) v) (lognot +wt-on+))))
    (t nil))
  nil)

(defun aud-wt-key-on (w v wti i note velocity bend)
  "voice V plays instrument I of WTI at NOTE (MIDI numbering), VELOCITY (0-127, scales the ADSR's levels
   linearly, floored), BEND cents"
  (declare (type aud-wt w) (type aud-wti wti) (type u32 v i note velocity) (type s32 bend))
  (let* ((m (aref (aud-wti-mode wti) i))
         (cents (+ (* 100 (- note (aref (aud-wti-root wti) i))) (aref (aud-wti-fine wti) i) bend))
         (st (aud-wt-note-step w (aref (aud-wti-rate wti) i) cents))
         (top (floor (* 32767 velocity) 127))
         (sus (floor (* (aref (aud-wti-sustain wti) i) velocity) 127))
         (loopp (/= (logand m +wt-loop+) 0)))
    (declare (type u32 m st) (type s32 cents top sus))
    (setf (aud-wt-scale w) +wt-linear+
          (aref (aud-wt-inst w) v) i
          (aref (aud-wt-base-step w) v) st (aref (aud-wt-step w) v) st
          (aref (aud-wt-pos w) v) (ash (aref (aud-wti-start wti) i) +wt-frac+)
          (aref (aud-wt-start w) v) (ash (if loopp (aref (aud-wti-lstart wti) i) (aref (aud-wti-start wti) i)) +wt-frac+)
          (aref (aud-wt-end w) v) (ash (aref (aud-wti-lend wti) i) +wt-frac+)
          (aref (aud-wt-mode w) v) (logior +wt-on+ (logand m (logior +wt-16bit+ +wt-loop+ +wt-bidi+ +wt-unsigned+)))
          ;; the attack: from 0 to the top; the decay then from the top down to the sustain (its start)
          (aref (aud-wt-vol w) v) 0 (aref (aud-wt-vstart w) v) sus (aref (aud-wt-vend w) v) top
          (aref (aud-wt-vinc w) v) (max 1 (aref (aud-wti-attack wti) i)) (aref (aud-wt-vperiod w) v) 1
          (aref (aud-wt-vcount w) v) 0 (aref (aud-wt-vmode w) v) +wtr-on+ (aref (aud-wt-env w) v) +wt-env-attack+
          (aref (aud-wt-lphase w) v) 0))
  nil)

(defun aud-wt-decay-inc (w wti v)
  "the decay's increment of voice V's instrument (the ramp takes it when the attack ends)"
  (declare (type aud-wt w) (type aud-wti wti) (type u32 v))
  (max 1 (aref (aud-wti-decay wti) (aref (aud-wt-inst w) v))))

(defun aud-wt-key-off (w wti v)
  "voice V's release: down to 0 by its instrument's increment, the voice stopped there"
  (declare (type aud-wt w) (type aud-wti wti) (type u32 v))
  (when (/= (aref (aud-wt-env w) v) +wt-env-off+)
    (setf (aref (aud-wt-env w) v) +wt-env-release+ (aref (aud-wt-vstart w) v) 0
          (aref (aud-wt-vinc w) v) (max 1 (aref (aud-wti-release wti) (aref (aud-wt-inst w) v)))
          (aref (aud-wt-vcount w) v) 0 (aref (aud-wt-vmode w) v) (logior +wtr-on+ +wtr-back+)))
  nil)

(defun aud-wt-notes-frame (w wti)
  "a frame of a bank driven by notes: the decay's increment set as an attack ends, then AUD-WT-FRAME"
  (declare (type aud-wt w) (type aud-wti wti))
  (dotimes (v (aud-wt-voices w))
    (when (and (= (aref (aud-wt-env w) v) +wt-env-decay+) (/= (aref (aud-wt-vinc w) v) (aud-wt-decay-inc w wti v)))
      (setf (aref (aud-wt-vinc w) v) (aud-wt-decay-inc w wti v)
            (aref (aud-wt-vend w) v) (aref (aud-wt-vol w) v))))
  (aud-wt-frame w))

;;;; synth.lisp - the synth host's solver: the audio state as partials, played on the build's chip (synchip.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; In a build whose audio host is a chip (XSPE_AUDIO_HOST=opl2, opl3 or speaker: the switch audio-synth),
;;;; the output plays no samples (docs/audio.md, "Synth hosts"). The target, each solve, is a set of partials,
;;;; chip-independent: a pitch (1/16 semitone, MIDI numbering), an attenuation (quarter dB below full scale), a
;;;; source and an instrument class. Two producers:
;;;;
;;;;   notes     a machine's keynote voices (core/audio/audwt.lisp): AOUT-SYNTH-NOTES reads the bank, one partial a
;;;;             keyed voice (its step and its instrument's root as a pitch, its gain as the attenuation, its
;;;;             instrument as a class), a key-on seen as the voice's ADSR entering its attack
;;;;   analysis  the mixed PCM (AOUT-FRAME): mono, 16 frames summed (2756.25 Hz at 44100), Goertzel
;;;;             resonators on the semitones from A3 (the chip's :bins, 32 at most: to E6) over a block of 128
;;;;             (46 ms), in 32-bit arithmetic; a block's local maxima within 12 dB of the strongest and above
;;;;             40 dB below full scale, the 4 strongest, are partials of class 0 (a sine). Its cost: one add a
;;;;             frame, a multiply-add a bin every 16 frames, a power a bin a block (docs/audio.md has it
;;;;             measured on the 486)
;;;;
;;;; The solve (SYN-SOLVE), greedy and table-driven: the partials by loudness (a new key-on or a partial a voice
;;;; plays first: the last note wins, and keeps its voice), as many as the chip has voices; a voice that plays a
;;;; partial's
;;;; source keeps it (no new key-on), the others take the free voices, then those keyed longest; a voice
;;;; without a partial is keyed off. The pitch code and the level code come from the chip's tables, and a
;;;; register is written only when its value changes (SYN-W keeps the chip's registers), at most +SYN-BUDGET+
;;;; writes a solve: a new key-on past it waits for the next solve. Each write goes to HOST-SYNTH-WRITE with the
;;;; output's frame (AOUT-POS), which the host makes when its clock reaches that frame.
;;;;
;;;; A machine's own OPL on an OPL host is forwarded instead (src/dev/audio/opl OPL-USE-HOST): the chip is then the
;;;; guest's, and the solver writes nothing more (SYN-RELEASE).

(in-package :lib)

(defun aout-synth-chip ()
  "the build's synth chip: 0 none (the output is PCM), 1 the PC speaker, 2 an OPL2, 3 an OPL3"
  (build-case (:audio-opl2 2) (:audio-opl3 3) (:audio-speaker 1) (t 0)))

(build-case
 (:audio-synth

  (defconstant +syn-parts+ 72)          ; notes 0-63, the analysis's 64-71
  (defconstant +sya-note0+ 57)          ; A3: the first bin; the chip's +SYN-BINS+ of them (32 at most)
  (defconstant +sya-decim+ 16)          ; frames summed: 2756.25 Hz at 44100
  (defconstant +sya-block+ 128)         ; 46 ms

  (eval-when (:compile-toplevel :load-toplevel :execute)
    (defun syn-log-table () (loop for i below 256 collect (round (* 256d0 (/ (log (+ 1d0 (/ i 256d0))) (log 2d0))))))
    (defun sya-coef-table ()
      "2 cos(2 pi f / fs) in Q12 for each bin's semitone, fs 44100 / 16"
      (loop for b below 32 collect
        (round (* 4096d0 2d0 (cos (/ (* 2d0 3.141592653589793d0 440d0 (expt 2d0 (/ (- (+ 57 b) 69) 12d0))) 2756.25d0)))))))
  (defmacro syn-log-literal () `(make-array 256 :element-type '(unsigned-byte 16) :initial-contents ',(syn-log-table)))
  (defmacro sya-coef-literal () `(make-array 32 :element-type '(signed-byte 32) :initial-contents ',(sya-coef-table)))

  (declaim (type (simple-array (unsigned-byte 16) (256)) *syn-log*)
           (type (simple-array (signed-byte 32) (32)) *sya-coef*))
  (defparameter *syn-log* (syn-log-literal))
  (defparameter *sya-coef* (sya-coef-literal))

  (defmacro defsyn-arr (name type n init)
    `(progn (declaim (type (simple-array ,type (,n)) ,name))
            (defparameter ,name (make-array ,n :element-type ',type :initial-element ,init))))
  ;; the partials
  (defsyn-arr *syp-pitch* (unsigned-byte 16) 72 0)
  (defsyn-arr *syp-q* (unsigned-byte 8) 72 255)
  (defsyn-arr *syp-src* (unsigned-byte 16) 72 0)
  (defsyn-arr *syp-cls* (unsigned-byte 8) 72 0)
  (defsyn-arr *syp-new* (unsigned-byte 8) 72 0)
  (defsyn-arr *syp-used* (unsigned-byte 8) 72 0)
  (defsyn-arr *syp-order* (unsigned-byte 8) 72 0)
  ;; the chip's voices
  (defsyn-arr *syv-src* (unsigned-byte 16) 18 #xFFFF)
  (defsyn-arr *syv-take* (unsigned-byte 8) 18 255)
  (defsyn-arr *syv-key* (unsigned-byte 8) 18 0)
  (defsyn-arr *syv-cls* (unsigned-byte 8) 18 255)
  (defsyn-arr *syv-code* (unsigned-byte 16) 18 0)
  (defsyn-arr *syv-lvl* (unsigned-byte 8) 18 0)
  (defsyn-arr *syv-age* (unsigned-byte 32) 18 0)
  ;; the chip's registers as written, #xFFFFFFFF unknown
  (defsyn-arr *syn-shadow* (unsigned-byte 32) 512 0)
  ;; the keynote voices' ADSR stage at the last read
  (defsyn-arr *syn-genv* (unsigned-byte 8) 64 0)
  ;; the analysis: the resonators' last two values
  (defsyn-arr *sya-s1* (signed-byte 32) 32 0)
  (defsyn-arr *sya-s2* (signed-byte 32) 32 0)
  (defsyn-arr *sya-p* (signed-byte 64) 32 0)
  (declaim (type u32 *syn-nn* *syn-an* *syn-tick* *syn-writes* *syn-on* *sya-k* *sya-n*) (type s32 *sya-acc*))
  (defparameter *syn-nn* 0)             ; the notes' partials
  (defparameter *syn-an* 0)             ; the analysis's
  (defparameter *syn-tick* 0)           ; solves so far: a voice's age
  (defparameter *syn-writes* 0)         ; register writes so far
  (defparameter *syn-on* 0)             ; 1: the chip is the solver's
  (defparameter *sya-acc* 0)
  (defparameter *sya-k* 0)
  (defparameter *sya-n* 0)

  (defun syn-w (reg val)
    "VAL into the chip's register REG, when it holds another value: with the output's frame now"
    (declare (type u32 reg val))
    (when (/= (aref *syn-shadow* reg) val)
      (setf (aref *syn-shadow* reg) val)
      (setq *syn-writes* (+ *syn-writes* 1))
      (host-synth-write reg val (aout-pos)))
    nil)

  (defun syn-log2 (x)
    "log2 of X (above 0) in 1/256 octave, floored to the table's step"
    (declare (type u64 x))
    (let ((n (- (integer-length x) 1)))
      (declare (type s32 n))
      (+ (* 256 n) (aref *syn-log* (logand (ash x (- 8 n)) 255)))))

  (defun syn-gain-q (g)
    "a Q15 gain as quarter dB below full scale (0-255): 20 log10(2) x 4 = 24.08 a octave, (d x 385) >> 12"
    (declare (type s32 g))
    (if (<= g 0) 255 (min 255 (max 0 (ash (* (- (syn-log2 32767) (syn-log2 g)) 385) -12)))))

  (defun syn-start ()
    "the chip opened and set up (AOUT-START): -> 1, or 0 when the host has not the chip the build is for"
    (if (= (host-synth-open (aout-synth-chip)) 0)
        0
        (progn
          (dotimes (r 512) (setf (aref *syn-shadow* r) 0))            ; the host resets every register to 0
          (dotimes (c 18) (setf (aref *syv-src* c) #xFFFF (aref *syv-key* c) 0 (aref *syv-cls* c) 255
                                (aref *syv-age* c) 0))
          (dotimes (v 64) (setf (aref *syn-genv* v) 0))
          (dotimes (b +syn-bins+) (setf (aref *sya-s1* b) 0 (aref *sya-s2* b) 0))
          (setq *syn-nn* 0 *syn-an* 0 *syn-tick* 0 *syn-on* 1 *sya-acc* 0 *sya-k* 0 *sya-n* 0)
          (syn-chip-init)
          1)))

  (defun syn-rank (k)
    "partial K's place in the order: its attenuation plus 400 for a new key-on, +SYN-W-PLAY+ for one a voice
     plays, +SYN-W-REST+ for the rest (the chip's, chosen at build time: synchip.lisp SYN-PICK-WEIGHTS)"
    (declare (type u32 k))
    (let ((on 0))
      (declare (type u32 on))
      (dotimes (c +syn-voices+)
        (when (and (= (aref *syv-key* c) 1) (= (aref *syv-src* c) (aref *syp-src* k))) (setq on 1)))
      (+ (aref *syp-q* k) (if (= (aref *syp-new* k) 1) 400 (if (= on 1) +syn-w-play+ +syn-w-rest+)))))

  (defun syn-solve ()
    "the partials onto the chip's voices (see the header)"
    (when (= *syn-on* 1)
      (setq *syn-tick* (+ *syn-tick* 1))
      ;; the partials in SYN-RANK's order (the last note wins a voice, and keeps it: an insertion sort, a few
      ;; dozen at most); only as many as the chip has voices play
      (let ((n 0) (w0 *syn-writes*))
        (declare (type u32 n w0))
        (dotimes (k (+ 64 *syn-an*))
          (when (or (< k *syn-nn*) (>= k 64))
            (when (and (<= (aref *syp-q* k) +syn-floor-q+)
                       (/= (aref *syn-pitch* (min 2047 (aref *syp-pitch* k))) #xFFFF))
              (let ((j n))
                (declare (type u32 j))
                (loop while (and (> j 0) (> (syn-rank (aref *syp-order* (- j 1))) (syn-rank k))) do
                  (setf (aref *syp-order* j) (aref *syp-order* (- j 1)))
                  (setq j (- j 1)))
                (setf (aref *syp-order* j) k (aref *syp-used* k) 0)
                (setq n (+ n 1))))))
        (setq n (min n +syn-voices+))
        (dotimes (c +syn-voices+) (setf (aref *syv-take* c) 255))
        ;; a voice keeps its source
        (dotimes (i n)
          (let ((k (aref *syp-order* i)))
            (declare (type u32 k))
            (dotimes (c +syn-voices+)
              (when (and (= (aref *syp-used* k) 0) (= (aref *syv-take* c) 255) (= (aref *syv-key* c) 1)
                         (= (aref *syv-src* c) (aref *syp-src* k)))
                (setf (aref *syv-take* c) k (aref *syp-used* k) 1)))))
        ;; the rest: a free voice, else the one keyed longest
        (dotimes (i n)
          (let ((k (aref *syp-order* i)) (best 255))
            (declare (type u32 k best))
            (when (= (aref *syp-used* k) 0)
              (dotimes (c +syn-voices+)
                (when (and (= (aref *syv-take* c) 255)
                           (or (= best 255)
                               (< (aref *syv-key* c) (aref *syv-key* best))
                               (and (= (aref *syv-key* c) (aref *syv-key* best))
                                    (< (aref *syv-age* c) (aref *syv-age* best)))))
                  (setq best c)))
              (unless (= best 255)
                (setf (aref *syv-take* best) k (aref *syp-used* k) 1)))))
        ;; the writes
        (dotimes (c +syn-voices+)
          (let ((k (aref *syv-take* c)))
            (declare (type u32 k))
            (if (= k 255)
                (when (= (aref *syv-key* c) 1)
                  (syn-chip-voice c (aref *syv-code* c) 0 (aref *syv-lvl* c))
                  (setf (aref *syv-key* c) 0))
                (let ((code (aref *syn-pitch* (min 2047 (aref *syp-pitch* k))))
                      (lvl (aref *syn-level* (aref *syp-q* k))))
                  (declare (type u32 code lvl))
                  (if (and (= (aref *syv-key* c) 1) (= (aref *syv-src* c) (aref *syp-src* k)) (= (aref *syp-new* k) 0))
                      (syn-chip-voice c code 1 lvl)
                      (when (< (- *syn-writes* w0) +syn-budget+)
                        (when (= (aref *syv-key* c) 1) (syn-chip-voice c (aref *syv-code* c) 0 (aref *syv-lvl* c)))
                        (when (/= (aref *syv-cls* c) (aref *syp-cls* k))
                          (syn-chip-patch c (aref *syp-cls* k))
                          (setf (aref *syv-cls* c) (aref *syp-cls* k)))
                        (syn-chip-voice c code 1 lvl)
                        (setf (aref *syv-src* c) (aref *syp-src* k) (aref *syv-key* c) 1 (aref *syv-age* c) *syn-tick*)))
                  (setf (aref *syv-code* c) code (aref *syv-lvl* c) lvl)))))
        (dotimes (k 72) (setf (aref *syp-new* k) 0))))
    nil)

  ;; ---- the analysis ----

  (defun sya-block ()
    "a block's resonators: their powers, the peaks as the analysis's partials, a solve"
    (let ((qmin 255) (n 0))
      (declare (type u32 qmin n))
      (dotimes (b +syn-bins+)
        (let* ((s1 (aref *sya-s1* b)) (s2 (aref *sya-s2* b))
               (p (- (+ (* s1 s1) (* s2 s2)) (* (ash (* (aref *sya-coef* b) s1) -12) s2))))
          (declare (type s64 s1 s2 p))
          (setf (aref *sya-p* b) (max 0 p) (aref *sya-s1* b) 0 (aref *sya-s2* b) 0)))
      ;; each power's attenuation: the amplitude 2 sqrt(P) / 128 of a full scale of 2^11 (SYN-FEED), log2 P / 2 +
      ;; 1 - 7 - 11 octaves
      (dotimes (b +syn-bins+)
        (let ((p (aref *sya-p* b)))
          (declare (type s64 p))
          (when (and (> p 0)
                     (or (= b 0) (> p (aref *sya-p* (- b 1))))
                     (or (= b (- +syn-bins+ 1)) (>= p (aref *sya-p* (+ b 1)))))
            (let* ((la (- (* 17 256) (ash (syn-log2 p) -1)))
                   (q (min 255 (max 0 (ash (* la 385) -12)))))
              (declare (type s32 la q))
              (when (and (<= q 160) (< n 8))
                (setf (aref *syp-pitch* (+ 64 n)) (* 16 (+ +sya-note0+ b)) (aref *syp-q* (+ 64 n)) q
                      (aref *syp-src* (+ 64 n)) (+ #x200 b) (aref *syp-cls* (+ 64 n)) 0)
                (setq qmin (min qmin q) n (+ n 1)))))))
      ;; the 4 strongest within 12 dB of the strongest
      (let ((m 0))
        (declare (type u32 m))
        (dotimes (i n)
          (when (<= (aref *syp-q* (+ 64 i)) (+ qmin 48))
            (setf (aref *syp-pitch* (+ 64 m)) (aref *syp-pitch* (+ 64 i)) (aref *syp-q* (+ 64 m)) (aref *syp-q* (+ 64 i))
                  (aref *syp-src* (+ 64 m)) (aref *syp-src* (+ 64 i)) (aref *syp-cls* (+ 64 m)) 0)
            (setq m (+ m 1))))
        ;; (keep the 4 loudest: drop the quietest while more)
        (loop while (> m 4) do
          (let ((w 0))
            (declare (type u32 w))
            (dotimes (i m) (when (> (aref *syp-q* (+ 64 i)) (aref *syp-q* (+ 64 w))) (setq w i)))
            (setf (aref *syp-pitch* (+ 64 w)) (aref *syp-pitch* (+ 64 m -1)) (aref *syp-q* (+ 64 w)) (aref *syp-q* (+ 64 m -1))
                  (aref *syp-src* (+ 64 w)) (aref *syp-src* (+ 64 m -1)))
            (setq m (- m 1))))
        (setq *syn-an* m)))
    (syn-solve)
    nil)

  (defun syn-feed (l r)
    "a mixed frame into the analysis"
    (declare (type s32 l r))
    (setq *sya-acc* (+ *sya-acc* l r) *sya-k* (+ *sya-k* 1))
    (when (= *sya-k* +sya-decim+)
      ;; 16 frames of L + R: 32 samples, full scale 2^20; to 2^11, so that a resonator stays within 2^18 over a
      ;; block and its product with a Q12 coefficient within 32 bits (a 486 has no 64-bit multiply)
      (let ((x (ash *sya-acc* -9)))
        (declare (type s32 x))
        (setq *sya-acc* 0 *sya-k* 0)
        (dotimes (b +syn-bins+)
          (let* ((s1 (aref *sya-s1* b))
                 (s0 (- (+ x (ash (* (aref *sya-coef* b) s1) -12)) (aref *sya-s2* b))))
            (declare (type s32 s1 s0))
            (setf (aref *sya-s2* b) s1 (aref *sya-s1* b) s0))))
      (setq *sya-n* (+ *sya-n* 1))
      (when (= *sya-n* +sya-block+)
        (setq *sya-n* 0)
        (sya-block)))
    nil)))

(defun syn-release ()
  "the chip is no longer the solver's (a machine's OPL forwarded to it)"
  (build-case (:audio-synth (setq *syn-on* 0)))
  nil)

(defun aout-synth-notes (w wti)
  "a machine's keynote voices (bank W, instruments WTI) as the synth's partials, solved: -> 1 when they play on
   the chip (the machine then leaves them out of its PCM), 0 in a PCM build"
  (declare (type aud-wt w) (type aud-wti wti) (ignorable w wti))
  (build-case
   (:audio-synth
    (let ((n 0))
      (declare (type u32 n))
      (dotimes (v (min 64 (aud-wt-voices w)))
        (let ((env (aref (aud-wt-env w) v)))
          (declare (type u32 env))
          (when (and (>= env +wt-env-attack+) (<= env +wt-env-sustain+)
                     (/= (logand (aref (aud-wt-mode w) v) +wt-on+) 0))
            (let* ((i (aref (aud-wt-inst w) v))
                   (d (- (syn-log2 (* (aref (aud-wt-step w) v) (aud-wt-rate w)))
                         (syn-log2 (ash (aref (aud-wti-rate wti) i) 16))))
                   (p (+ (* 16 (aref (aud-wti-root wti) i)) (floor (* d 3) 4))))
              (declare (type u32 i) (type s32 d p))
              (setf (aref *syp-pitch* n) (max 0 (min 2047 p)) (aref *syp-q* n)
                    (syn-gain-q (if (= env +wt-env-attack+)        ; the attack: the chip's own, to its top
                                    (let ((top (aref (aud-wt-vend w) v)))
                                      (if (= (aud-wt-scale w) +wt-log12+) (aud-wt-log-gain top) (min 32767 top)))
                                    (aud-wt-gain w v)))
                    (aref *syp-src* n) (+ #x100 v) (aref *syp-cls* n) (+ 1 (mod i 7))
                    (aref *syp-new* n) (if (and (= env +wt-env-attack+) (/= (aref *syn-genv* v) +wt-env-attack+)) 1 0))
              (setq n (+ n 1))))
          (setf (aref *syn-genv* v) env)))
      (setq *syn-nn* n)
      (syn-solve)
      *syn-on*))
   (t 0)))

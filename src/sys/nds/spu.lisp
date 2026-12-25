;;;; spu.lisp - the sound hardware: sixteen channels (PCM8, PCM16, IMA-ADPCM, six square waves, two noise channels), the mixer, the output to the host.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2016-2026 melonDS team
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; A port of [SCARLETNX-NDS] src/nds/audio/spu.c, which follows melonDS's
;;;; SPU.cpp at 497aa6c (GPL-3.0-or-later); the register layout is GBATEK's
;;;; "DS Sound" *(unverified)*. The registers (04000400h-0400051Fh) are the
;;;; ARM7's: the ARM9 cannot reach them, the ARM7's side (the HLE sound
;;;; driver, arm7/sound.lisp) writes them through SPU-READ and SPU-WRITE.
;;;;
;;;; Per channel (04000400h + 10h n): SOUNDCNT (bits 0-6 the volume, 8-9 its
;;;; divider 1, 2, 4, 16, 16-22 the pan, 24-26 a square wave's duty, 27-28 the
;;;; repeat: 1 loop, 2 once; 29-30 the format: PCM8, PCM16, IMA-ADPCM, PSG or
;;;; noise; 31 on), the source (in main memory), the timer (the low half of
;;;; +8: the sample's period, 10000h - n in 16.756 MHz cycles) and the loop's
;;;; start (its high half, in words), the length after the loop (+0Ch, in
;;;; words). SOUNDCNT (04000500h): the master volume, 8-9 the left output's source
;;;; and 10-11 the right's (0 that side of the mixer, 1 channel 1, 2 channel 3,
;;;; 3 their sum, each panned to the side as in the mixer), bits 12 and 13
;;;; channels 1 and 3 kept out of the mixer, 15 on. SOUNDBIAS: kept.
;;;;
;;;; The two capture units (SNDCAPCNT 04000508h, a byte each: bit 2 once, else
;;;; again from the start, 3 PCM8, else PCM16, 7 on, cleared at the end of one
;;;; that runs once) write the mixer's left (unit 0) and right (unit 1) side,
;;;; before the master volume, to memory as the ARM7 sees it: the address at
;;;; 04000510h + 8k, the length in words at 04000514h + 8k (0 is 1), a sample
;;;; each time channel 1's or 3's timer runs out (their +8's low half). The
;;;; facts are melonDS's SPUCaptureUnit. A program that plays the buffer on
;;;; those channels while it is captured hears the samples of one buffer
;;;; before: melonDS's channels read their memory ahead. Here they read it as
;;;; they play, so a unit writes 16 bytes once 32 wait, behind the channel that
;;;; follows it. Bit 1, the source a channel instead of the mixer, and bit 0,
;;;; its sum, are not described, by melonDS either: said once, the mixer is
;;;; captured. SOUNDCNT's output source does not change what the units take.
;;;;
;;;; The mix is a sample every 1024 bus cycles (32728.5 Hz): each channel's
;;;; timer runs 512 of its cycles a sample, the channels' samples are panned,
;;;; summed, scaled by the master volume and clamped to 16 bits. The mix runs
;;;; up to the board's time before each register write (what played until
;;;; then is mixed as it was) and at each frame's end. It goes to the host as
;;;; the other machines' sound does (DEFINE-SOUND-OUT,
;;;; src/lib/sound.lisp): 48 kHz stereo f32 frames, 256 a block, each mix sample
;;;; repeated as the rates' ratio says (the nearest one; no filter).

(in-package :sys.nds)

(defconstant +spu-sample-cycles+ 1024)

(defmacro def16 (name init) `(defparameter ,name (make-array 16 :element-type 'u32 :initial-element ,init)))

(declaim (type (simple-array u32 (16)) *ch-cnt* *ch-src* *ch-loop* *ch-len* *ch-reload* *ch-timer* *ch-noise*
               *ch-byte* *ch-keyon* *ch-vol* *ch-shift* *ch-pan*)
         (type (simple-array s32 (16)) *ch-pos* *ch-cur* *ch-adv* *ch-adi* *ch-adlv* *ch-adli*)
         (type (simple-array u8 (2)) *cap-cnt*) (type (simple-array u32 (2)) *cap-to* *cap-len* *cap-timer* *cap-pos* *cap-out* *cap-word* *cap-n*)
         (type (simple-array u32 (16)) *cap-wait*)
         (type u16 *soundcnt* *soundbias*) (type u64 *spu-mixed-to* *spu-samples*)
         (type u8 *audio-on*))
(def16 *ch-cnt* 0)
(def16 *ch-src* 0)
(def16 *ch-loop* 0)                      ; the loop's start, bytes
(def16 *ch-len* 0)                       ; the length after it, bytes
(def16 *ch-reload* 0)
(def16 *ch-timer* 0)
(def16 *ch-noise* #x7FFF)
(def16 *ch-byte* 0)                      ; ADPCM: the byte being read
(def16 *ch-keyon* 0)
(def16 *ch-vol* 0)
(def16 *ch-shift* 0)
(def16 *ch-pan* 0)
(defmacro defs16 (name) `(defparameter ,name (make-array 16 :element-type 's32 :initial-element 0)))
(defs16 *ch-pos*)
(defs16 *ch-cur*)                        ; the current sample
(defs16 *ch-adv*)                        ; ADPCM: the value, its index, at the loop's start
(defs16 *ch-adi*)
(defs16 *ch-adlv*)
(defs16 *ch-adli*)
(defparameter *cap-cnt* (make-array 2 :element-type 'u8 :initial-element 0))
(defparameter *cap-to* (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *cap-len* (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *cap-timer* (make-array 2 :element-type 'u32 :initial-element 0))
(defparameter *cap-pos* (make-array 2 :element-type 'u32 :initial-element 0))    ; the next sample's byte
(defparameter *cap-out* (make-array 2 :element-type 'u32 :initial-element 0))    ; the next word written's byte
(defparameter *cap-word* (make-array 2 :element-type 'u32 :initial-element 0))   ; the word being filled
(defparameter *cap-n* (make-array 2 :element-type 'u32 :initial-element 0))      ; the words that wait
(defparameter *cap-wait* (make-array 16 :element-type 'u32 :initial-element 0))  ; they, 8 a unit, the oldest first
(defparameter *soundcnt* 0)
(defparameter *soundbias* #x200)
(defparameter *spu-mixed-to* 0)          ; the bus cycle the mix reached
(defparameter *spu-samples* 0)
(defparameter *audio-on* 1)

(defmacro snd8 (a) `(mem-read 8 (main-at ,a)))

(defun spu-start (i)
  (declare (type u32 i))
  (setf (aref *ch-timer* i) (aref *ch-reload* i)
        (aref *ch-pos* i) (if (= (ldb (byte 2 29) (aref *ch-cnt* i)) 3) -1 -3)
        (aref *ch-noise* i) #x7FFF
        (aref *ch-cur* i) 0)
  nil)

(defun spu-stop (i) (declare (type u32 i)) (setf (aref *ch-cur* i) 0 (aref *ch-cnt* i) (logand (aref *ch-cnt* i) #x7FFFFFFF)) nil)

;;; ---- a channel's voices: PCM, IMA-ADPCM, square and noise; its format says which one runs -----------------

(defun spu-pcm-at (i fmt)
  "channel I's sample at its position, PCM8 or PCM16 (FMT 1)"
  (declare (type u32 i fmt))
  (if (= fmt 1)
      (let ((a (+ (aref *ch-src* i) (ash (aref *ch-pos* i) 1))))
        (sext 16 (logior (snd8 a) (ash (snd8 (+ a 1)) 8))))
      (* 256 (sext 8 (snd8 (+ (aref *ch-src* i) (aref *ch-pos* i)))))))

(defun spu-adpcm-header (i)
  "the first word of channel I's ADPCM: the value and the step's index"
  (declare (type u32 i))
  (let ((src (aref *ch-src* i)))
    (declare (type u32 src))
    (setf (aref *ch-adv* i) (sext 16 (logior (snd8 src) (ash (snd8 (+ src 1)) 8)))
          (aref *ch-adi* i) (min (adpcm-last ima) (logand (snd8 (+ src 2)) #x7F)))
    (setf (aref *ch-adlv* i) (aref *ch-adv* i) (aref *ch-adli* i) (aref *ch-adi* i)))
  nil)

(defun spu-adpcm-nibble (i)
  "channel I's ADPCM nibble at its position, decoded; what it was at the loop's start is kept"
  (declare (type u32 i))
  (if (logbitp 0 (aref *ch-pos* i))
      (setf (aref *ch-byte* i) (ash (aref *ch-byte* i) -4))
      (setf (aref *ch-byte* i) (snd8 (+ (aref *ch-src* i) (ash (aref *ch-pos* i) -1)))))
  (adpcm-decode ima (aref *ch-byte* i) (aref *ch-adv* i) (aref *ch-adi* i))
  (when (= (aref *ch-pos* i) (ash (aref *ch-loop* i) 1))
    (setf (aref *ch-adlv* i) (aref *ch-adv* i) (aref *ch-adli* i) (aref *ch-adi* i)))
  (aref *ch-adv* i))

(defvoice spu-pcm (i 16)                ; PCM8 and PCM16
  (:while (and (logbitp 31 (aref *ch-cnt* i)) (< (ldb (byte 2 29) (aref *ch-cnt* i)) 2)
               (>= (+ (aref *ch-len* i) (aref *ch-loop* i)) 16))
          :silent)
  (:let (fmt u32 (ldb (byte 2 29) (aref *ch-cnt* i))))
  (:branch (:while (= (aref *ch-keyon* i) 1)) (:do (spu-start i)) (:set (aref *ch-keyon* i) 0))
  (:every #x10000 :by 512 (aref *ch-timer* i) (aref *ch-reload* i) :while (logbitp 31 (aref *ch-cnt* i)))
  (:let (rep u32 (ldb (byte 2 27) (aref *ch-cnt* i))) (end u32 (+ (aref *ch-loop* i) (aref *ch-len* i))))
  (:set (aref *ch-pos* i) (+ (aref *ch-pos* i) 1))
  (:while (>= (aref *ch-pos* i) 0))                             ; the three periods before the first sample
  (:branch (:while (>= (if (= fmt 1) (ash (aref *ch-pos* i) 1) (aref *ch-pos* i)) end))
           (:branch (:while (logbitp 0 rep))                    ; loops
                    (:set (aref *ch-pos* i) (if (= fmt 1) (ash (aref *ch-loop* i) -1) (aref *ch-loop* i))))
           (:branch (:while (not (logbitp 0 rep))) (:while (logbitp 1 rep)) (:do (spu-stop i))))
  (:while (logbitp 31 (aref *ch-cnt* i)))
  (:sample (aref *ch-cur* i) (setf (aref *ch-cur* i) (spu-pcm-at i fmt)))
  (:wave (aref *ch-cur* i) (* (ash 1 (aref *ch-shift* i)) (aref *ch-vol* i))))

(defvoice spu-adpcm (i 16)                  ; IMA-ADPCM: a word of header, then two samples a byte
  (:while (and (logbitp 31 (aref *ch-cnt* i)) (= (ldb (byte 2 29) (aref *ch-cnt* i)) 2)
               (>= (+ (aref *ch-len* i) (aref *ch-loop* i)) 16))
          :silent)
  (:branch (:while (= (aref *ch-keyon* i) 1)) (:do (spu-start i)) (:set (aref *ch-keyon* i) 0))
  (:every #x10000 :by 512 (aref *ch-timer* i) (aref *ch-reload* i) :while (logbitp 31 (aref *ch-cnt* i)))
  (:let (rep u32 (ldb (byte 2 27) (aref *ch-cnt* i))) (end u32 (+ (aref *ch-loop* i) (aref *ch-len* i))))
  (:set (aref *ch-pos* i) (+ (aref *ch-pos* i) 1))
  (:branch (:while (= (aref *ch-pos* i) 0)) (:do (spu-adpcm-header i)))
  (:while (>= (aref *ch-pos* i) 8))
  (:let (over u8 (if (>= (ash (aref *ch-pos* i) -1) end) 1 0)))
  (:branch (:while (= over 1))
           (:branch (:while (logbitp 0 rep))                    ; loops: the decoder as it was there
                    (:set (aref *ch-pos* i) (ash (aref *ch-loop* i) 1))
                    (:set (aref *ch-adv* i) (aref *ch-adlv* i))
                    (:set (aref *ch-adi* i) (aref *ch-adli* i))
                    (:set (aref *ch-byte* i) (snd8 (+ (aref *ch-src* i) (aref *ch-loop* i))))
                    (:set (aref *ch-cur* i) (aref *ch-adv* i)))
           (:branch (:while (not (logbitp 0 rep)))
                    (:branch (:while (logbitp 1 rep)) (:do (spu-stop i)))
                    (:branch (:while (not (logbitp 1 rep))) (:set (aref *ch-cur* i) (aref *ch-adv* i)))))
  (:while (= over 0))
  (:sample (aref *ch-cur* i) (setf (aref *ch-cur* i) (spu-adpcm-nibble i)))
  (:wave (aref *ch-cur* i) (* (ash 1 (aref *ch-shift* i)) (aref *ch-vol* i))))

(defvoice spu-psg (i 16)                    ; channels 8 to 13 give squares of eight steps, 14 and 15 noise, 0 to 7 nothing
  (:while (and (logbitp 31 (aref *ch-cnt* i)) (= (ldb (byte 2 29) (aref *ch-cnt* i)) 3)) :silent)
  (:branch (:while (= (aref *ch-keyon* i) 1)) (:do (spu-start i)) (:set (aref *ch-keyon* i) 0))
  (:every #x10000 :by 512 (aref *ch-timer* i) (aref *ch-reload* i) :while (logbitp 31 (aref *ch-cnt* i)))
  (:branch (:while (< i 14)) (:set (aref *ch-pos* i) (+ (aref *ch-pos* i) 1)))
  (:let (duty u32 (ldb (byte 3 24) (aref *ch-cnt* i))))
  (:choose (aref *ch-cur* i)
           ((>= i 14) :noise (if (logbitp 0 (aref *ch-noise* i)) -32767 32767))
           ((>= i 8) :duty (if (>= (logand (aref *ch-pos* i) 7) (if (= duty 7) 8 (- 7 duty))) 32767 -32767) 3)
           (t :bits 0))
  (:branch (:while (>= i 14))           ; 15 bits, taps 6000h
           (:set (aref *ch-noise* i)
                 (if (logbitp 0 (aref *ch-noise* i))
                     (logxor (ash (aref *ch-noise* i) -1) #x6000)
                     (ash (aref *ch-noise* i) -1))))
  (:wave (aref *ch-cur* i) (* (ash 1 (aref *ch-shift* i)) (aref *ch-vol* i))))

(defun spu-channel (i)
  "channel I's output for one mixed sample: 512 of its timer's cycles"
  (declare (type u32 i))
  (let ((v 0))
    (declare (type s32 v))
    (voices-sound ((spu-pcm i) (spu-adpcm i) (spu-psg i)) v)
    v))

;; a mixed sample (16 bits each side) every 1024 bus cycles to the host's 48 kHz blocks
(define-sound-out spu-out (:rate +bus-hz+ +spu-sample-cycles+) (:full 32768))

(defun nds-spu-item (left right)
  "stream unit body for NDS-SPU: forward signed stereo sample to SPU-OUT"
  (declare (type u64 left right))
  (spu-out (sext 32 left) (sext 32 right))
  nil)

;;; ---- the capture units ------------------------------------------------------------------------------------

(defun cap-bytes (k) (declare (type u32 k)) (* 4 (max 1 (aref *cap-len* k))))

(defun cap-flush (k count)
  "the COUNT oldest words of unit K to memory"
  (declare (type u32 k count))
  (let ((n (aref *cap-n* k)) (at (* 8 k)))
    (declare (type u32 n at))
    (dotimes (i count)
      (arm7-memory-write32 (wrap 32 (+ (aref *cap-to* k) (aref *cap-out* k))) (aref *cap-wait* (+ at i)))
      (setf (aref *cap-out* k) (+ (aref *cap-out* k) 4))
      (when (>= (aref *cap-out* k) (cap-bytes k)) (setf (aref *cap-out* k) 0)))
    (loop for i from count below n do (setf (aref *cap-wait* (- (+ at i) count)) (aref *cap-wait* (+ at i))))
    (setf (aref *cap-n* k) (- n count)))
  nil)

(defun cap-sample (k v)
  "the 16-bit sample V into unit K's buffer"
  (declare (type u32 k) (type s32 v))
  (let* ((pcm8 (logbitp 3 (aref *cap-cnt* k))) (pos (aref *cap-pos* k)) (sh (* 8 (logand pos 3)))
         (bits (if pcm8 (logand (ash v -8) #xFF) (logand v #xFFFF))))
    (declare (type u32 pos sh bits))
    (setf (aref *cap-word* k) (logior (aref *cap-word* k) (wrap 32 (ash bits sh))))
    (setq pos (+ pos (if pcm8 1 2)))
    (when (= (logand pos 3) 0)
      (setf (aref *cap-wait* (+ (* 8 k) (aref *cap-n* k))) (aref *cap-word* k) (aref *cap-word* k) 0)
      (setf (aref *cap-n* k) (+ (aref *cap-n* k) 1))
      (when (= (aref *cap-n* k) 8) (cap-flush k 4)))
    (when (>= pos (cap-bytes k))
      (setq pos 0)
      (when (logbitp 2 (aref *cap-cnt* k))
        (cap-flush k (aref *cap-n* k))
        (setf (aref *cap-cnt* k) (logand (aref *cap-cnt* k) #x7F))))
    (setf (aref *cap-pos* k) pos))
  nil)

(defun cap-run (k v)
  "unit K over one mixed sample, V its side of the mixer: 512 of its timer's cycles"
  (declare (type u32 k) (type s32 v))
  (setf (aref *cap-timer* k) (+ (aref *cap-timer* k) 512))
  (loop while (and (/= (ash (aref *cap-timer* k) -16) 0) (logbitp 7 (aref *cap-cnt* k)))
        do (setf (aref *cap-timer* k) (+ (aref *ch-reload* (+ 1 (* 2 k))) (- (aref *cap-timer* k) #x10000)))
           (cap-sample k v))
  nil)

(defun cap-cnt-set (k v)
  "unit K's control: one turned on starts"
  (declare (type u32 k v))
  (when (and (logbitp 7 v) (not (logbitp 7 (aref *cap-cnt* k))))
    (setf (aref *cap-timer* k) (aref *ch-reload* (+ 1 (* 2 k)))
          (aref *cap-pos* k) 0 (aref *cap-out* k) 0 (aref *cap-word* k) 0 (aref *cap-n* k) 0)
    (when (and (/= (logand v 3) 0) (once 53))
      (say 0 "spu: a capture unit asks for a channel's samples (bits 0-1), not described: it takes the mixer's")))
  (setf (aref *cap-cnt* k) (logand v (if (logbitp 7 v) #x8F #x8E)))
  nil)

;;; ---- the mixer: channels 1 and 3 past it or into it, each side's source, the capture's tap, the master volume ----
;; A channel's output is within 2^26 and a product with a pan or the master volume passes 32 bits, so those are s64;
;; what a bus gets from a channel is within 2^23 (a sample of 2^15, times 16 at the least shift and a volume of 128,
;; then a pan of 128 over 2^10), so the sixteen stay within 2^27 of an s32.

(defvoice spu-route (i 16)              ; channel I into the mixer; 1 and 3 also each on a bus of its own
  (:while (logbitp 15 *soundcnt*))
  (:let (v s32 (spu-channel i)))
  (:branch (:while (= i 1)) (:send one v))
  (:branch (:while (= i 3)) (:send three v))
  (:while (not (or (and (= i 1) (logbitp 12 *soundcnt*)) (and (= i 3) (logbitp 13 *soundcnt*)))))
  (:send mix-l (ash (* (the s64 v) (- 128 (aref *ch-pan* i))) -10))
  (:send mix-r (ash (* (the s64 v) (aref *ch-pan* i)) -10)))

(defvoice spu-tap ()                    ; the capture units take the mixer's sides, before the outputs' sources
  (:while (logbitp 15 *soundcnt*))
  (:branch (:while (logbitp 7 (aref *cap-cnt* 0))) (:do (cap-run 0 (max -32768 (min 32767 (ash mix-l -8))))))
  (:branch (:while (logbitp 7 (aref *cap-cnt* 1))) (:do (cap-run 1 (max -32768 (min 32767 (ash mix-r -8)))))))

;; the master voice reads each side's source (0 the mixer, 1, 3, or 1 + 3), then the master volume, and the frame goes out
(defvoice spu-master ()
  (:let (from-l u32 (ldb (byte 2 8) *soundcnt*))
        (from-r u32 (ldb (byte 2 10) *soundcnt*))
        (pan1 u32 (aref *ch-pan* 1))
        (pan3 u32 (aref *ch-pan* 3))
        (master u32 (if (= (logand *soundcnt* #x7F) 127) 128 (logand *soundcnt* #x7F))))
  (:let (l1 s32 (ash (* (the s64 one) (- 128 pan1)) -10))
        (l3 s32 (ash (* (the s64 three) (- 128 pan3)) -10))
        (r1 s32 (ash (* (the s64 one) pan1) -10))
        (r3 s32 (ash (* (the s64 three) pan3) -10)))
  (:let (to-l s32 (case from-l (0 mix-l) (1 l1) (2 l3) (t (+ l1 l3))))
        (to-r s32 (case from-r (0 mix-r) (1 r1) (2 r3) (t (+ r1 r3)))))
  (:branch (:while (= *audio-on* 1))
           (:do (nds-spu-push (logand (max -32768 (min 32767 (ash (ash (* (the s64 to-l) master) -7) -8))) #xFFFFFFFF)
                              (logand (max -32768 (min 32767 (ash (ash (* (the s64 to-r) master) -7) -8))) #xFFFFFFFF)))))

(defun spu-run ()
  "the samples up to the board's time now, mixed and sent"
  (loop while (>= (- *cycles* *spu-mixed-to*) +spu-sample-cycles+)
        do (setq *spu-mixed-to* (+ *spu-mixed-to* +spu-sample-cycles+) *spu-samples* (+ *spu-samples* 1))
           (voices-sound (spu-route spu-tap spu-master)))
  nil)

(defun ch-cnt-set (i v)
  (declare (type u32 i v))
  (let ((old (aref *ch-cnt* i)) (c (logand v #xFF7F837F)))
    (declare (type u32 old c))
    (setf (aref *ch-cnt* i) c
          (aref *ch-vol* i) (if (= (logand c #x7F) 127) 128 (logand c #x7F))
          (aref *ch-shift* i) (case (ldb (byte 2 8) c) (0 4) (1 3) (2 2) (t 0))
          (aref *ch-pan* i) (if (= (ldb (byte 7 16) c) 127) 128 (ldb (byte 7 16) c)))
    (when (and (logbitp 31 v) (not (logbitp 31 old))) (setf (aref *ch-keyon* i) 1)))
  nil)

;;; ---- the registers ----------------------------------------------------------------------------------------

;; the two capture units' controls, a byte each
(defdevice nds-capture :size 4 :width 8)
(defdevreg nds-capture control (0 :count 2) :access :ro :place (aref *cap-cnt* i) :write ((cap-cnt-set i v)))
(define-device-access nds-capture :parts (capture-read capture-write))

;; the channels' and the mixer's, and where the capture units write. A source, a timer and a length cannot be read
(defdevice nds-sound :size #x1000 :width 32 :order :le :lanes t)
(defdevreg nds-sound ch-control (#x400 :count 16 :stride 16) :access :ro :place (aref *ch-cnt* i)
  :write ((ch-cnt-set i v)))
(defdevreg nds-sound ch-source (#x404 :count 16 :stride 16) :access :wo :place (aref *ch-src* i) :keep #x07FFFFFC)
(defdevreg nds-sound ch-timer (#x408 :count 16 :stride 16) :access :ro    ; bits 16-31: the loop's start, words
  :place (logior (ash (ash (aref *ch-loop* i) -2) 16) (aref *ch-reload* i)) :read 0
  :write ((setf (aref *ch-reload* i) (ldb (byte 16 0) v) (aref *ch-loop* i) (ash (ash v -16) 2))))
(defdevreg nds-sound ch-length (#x40C :count 16 :stride 16) :access :ro :place (ash (aref *ch-len* i) -2) :read 0
  :write ((setf (aref *ch-len* i) (ash (logand v #x003FFFFF) 2))))
(defdevreg nds-sound control #x500 :place *soundcnt* :keep #xBF7F)
(defdevreg nds-sound bias    #x504 :place *soundbias* :keep #x3FF)
(defdevreg nds-sound capture-to (#x510 :count 2 :stride 8) :place (aref *cap-to* i) :keep #x07FFFFFC)
(defdevreg nds-sound capture-length (#x514 :count 2 :stride 8) :access :wo :place (aref *cap-len* i) :keep #xFFFF)
(define-device-access nds-sound :parts (sound-part-read sound-part-write))

(defbusmap nds-snd (:bits 12 :order :le :sizes (8 16 32) :aligned t :open 0)
  (capture #x508 4      :width 8 :read capture-read :write capture-write)
  (sound   #x000 #x1000 :read sound-part-read :write sound-part-write))

(defun spu-read (width a)
  "WIDTH bits of the sound register at A"
  (declare (type u8 width) (type u32 a))
  ;; a program waits for a capture unit's end here: the mix up to now
  (when (= (logand a #xFFC) #x508) (spu-run))
  (case width (8 (nds-snd-read8 a)) (16 (nds-snd-read16 a)) (t (nds-snd-read32 a))))

(defun spu-write (width a value)
  "WIDTH bits of VALUE to the sound register at A"
  (declare (type u8 width) (type u32 a value))
  (spu-run)
  (case width
    (8 (nds-snd-write8 a (wrap 8 value)))
    (16 (nds-snd-write16 a (wrap 16 value)))
    (t (nds-snd-write32 a value)))
  nil)

(defun spu-playing-p (i)
  "is channel I on?"
  (declare (type u32 i))
  (logbitp 31 (aref *ch-cnt* i)))

(defun spu-reset ()
  (dotimes (i 16)
    (setf (aref *ch-cnt* i) 0 (aref *ch-src* i) 0 (aref *ch-loop* i) 0 (aref *ch-len* i) 0 (aref *ch-reload* i) 0
          (aref *ch-timer* i) 0 (aref *ch-noise* i) #x7FFF (aref *ch-byte* i) 0 (aref *ch-keyon* i) 0
          (aref *ch-vol* i) 0 (aref *ch-shift* i) 4 (aref *ch-pan* i) 0 (aref *ch-pos* i) 0 (aref *ch-cur* i) 0
          (aref *ch-adv* i) 0 (aref *ch-adi* i) 0 (aref *ch-adlv* i) 0 (aref *ch-adli* i) 0))
  (dotimes (k 2) (setf (aref *cap-cnt* k) 0 (aref *cap-to* k) 0 (aref *cap-len* k) 0 (aref *cap-timer* k) 0
                        (aref *cap-pos* k) 0 (aref *cap-out* k) 0 (aref *cap-word* k) 0 (aref *cap-n* k) 0))
  (dotimes (i 16) (setf (aref *cap-wait* i) 0))
  (nds-spu-sync)
  (nds-spu-stream-reset)
  (setq *soundcnt* 0 *soundbias* #x200 *spu-mixed-to* *cycles* *spu-samples* 0)
  (spu-out-reset)
  nil)

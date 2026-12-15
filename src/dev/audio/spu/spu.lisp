;;;; spu.lisp - the voices of the PlayStation sound chips: ADPCM blocks, Gaussian interpolation, ADSR, pitch, noise; a bank of 24.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [PSXSPX] "Sound Processing Unit (SPU)". The PS1's SPU has one bank of 24
;;;; voices; each core of the PS2's SPU2 has one, with the same voice. What a
;;;; voice does is here, once; the chip (src/sys/ps1/spu.lisp, src/dev/audio/spu2)
;;;; keeps its registers, its sound RAM, its interrupt address and its mix,
;;;; and gives the voice what it reads there:
;;;;
;;;; - A voice plays SPU-ADPCM: 16-byte blocks of 28 samples, a shift and
;;;;   filter byte, a flag byte, then 4-bit samples ("SPU ADPCM Samples").
;;;;   The chip copies the block at the voice's address into SPUV-BLOCK and
;;;;   calls SPUV-DECODE: the 28 samples through the filter, the last 3 of
;;;;   the block before kept in front of them; the flag "Loop Start" makes
;;;;   the block's address the voice's repeat address.
;;;; - Leaving a block (SPUV-NEXT-ADDRESS, "Flag Bits"): "Loop End" sets
;;;;   the voice's bit of ENDX and takes the repeat address, and without
;;;;   "Loop Repeat" the voice is released with its envelope at 0; else the
;;;;   next block. An address is in the chip's own units: its step and its
;;;;   mask are the chip's.
;;;; - The pitch counter (SPUV-STEP, SPUV-ADVANCE): 1000h is the chip's
;;;;   sample rate, a step is at most 4000h, 12 fraction bits; with pitch
;;;;   modulation the step is scaled by the output of the voice before
;;;;   ("Pitch Modulation Enable Flags").
;;;; - A sample (SPUV-SAMPLE): four decoded samples through the Gaussian
;;;;   table ("4-Point Gaussian Interpolation"), or the noise generator's
;;;;   level, times the envelope.
;;;; - The ADSR envelope (SPUV-ENVELOPE, "Envelope Operation depending on
;;;;   Shift/Step/Mode/Direction"): attack to 7FFFh, decay to the sustain
;;;;   level, sustain, release to 0, each linear or exponential by the
;;;;   voice's two ADSR registers.
;;;; - The noise generator, one a bank (SPUV-NOISE-STEP, "SPU Noise
;;;;   Generator").
;;;; - A volume register's level (SPU-VOLUME-LEVEL): the fixed mode; a
;;;;   sweep is taken at its target end (approximate).
;;;;
;;;; - The reverb (SPU-REVERB-NET, "SPU Reverb Formula"): the network of
;;;;   reflections, combs and all-pass filters over the chip's work area,
;;;;   spelled in the audio state's stages; the chip gives its registers by
;;;;   name and its work area's reads and writes.
;;;;
;;;; Per sample and voice the chip calls SPUV-STEP, SPUV-SAMPLE, mixes the
;;;; output, then SPUV-ENVELOPE and SPUV-ADVANCE, and at a block's end
;;;; SPUV-NEXT-ADDRESS, its own read of the block, SPUV-DECODE.
;;;;
;;;; In the audio state (src/core/audio/audio.lisp) the bank is a DEFAUDBANK of
;;;; format SPU-ADPCM (decoded by core's AUD-ADPCM-PREDICT), interpolation
;;;; GAUSS-SPU (core's table, AUD-GAUSS4), envelope SPU-ADSR (ENV-STEP below,
;;;; the law of the PS chips), pan Q15-PAIR, the mix clamped SAT16.

(in-package :dev.audio.spu)

;; the bank: core's voice fields (DEFAUDBANK: addr, repeat, counter, envctr, env, out, phase), then the chip's own
(defaudbank spu-voices 24 spuv-
  (flags u32) (prev1 s32) (prev2 s32)
  ;; each voice's decoded block: 3 samples of the block before, then its 28
  (buf (make-array 768 :element-type '(signed-byte 16) :initial-element 0) :type (simple-array (signed-byte 16) (768)))
  ;; the block the chip read for SPUV-DECODE
  (block (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0) :type (simple-array (unsigned-byte 8) (16)))
  (endx 0 :type u32)                      ; the voices that met "Loop End", a bit each
  (noise 1 :type s32)                     ; the noise generator's level
  (noise-timer 0 :type u32))

(defmacro clamp16 (x)
  (let ((s (gensym "X")))
    `(let ((,s ,x)) (cond ((< ,s -32768) -32768) ((> ,s 32767) 32767) (t ,s)))))

(defun spuv-reset (b)
  "the bank at the chip's reset: every voice off, its envelope 0, ENDX 0, the noise generator at its start"
  (declare (type spu-voices b))
  (dotimes (v 24) (setf (aref (spuv-phase b) v) 0 (aref (spuv-env b) v) 0))
  (setf (spuv-endx b) 0 (spuv-noise b) 1 (spuv-noise-timer b) 0)
  nil)

;;; ---- ADPCM -------------------------------------------------------------------------------

(defun spuv-decode (b v a)
  "the block in SPUV-BLOCK, read at the chip's address A, into voice V's buffer (the last 3 samples kept before it)"
  (declare (type spu-voices b) (type u8 v) (type u32 a))
  (let* ((o (* 32 v)) (blk (spuv-block b)) (buf (spuv-buf b))
         (hdr (aref blk 0)) (shift (logand hdr 15)) (filter (logand (ash hdr -4) 7))
         (shift2 (if (> shift 12) 9 shift))
         (p1 (aref (spuv-prev1 b) v)) (p2 (aref (spuv-prev2 b) v)))
    (declare (type s32 p1 p2))
    (setf (aref (spuv-flags b) v) (aref blk 1))
    (dotimes (k 3) (setf (aref buf (+ o k)) (aref buf (+ o 28 k))))
    (dotimes (i 28)
      (let* ((byte (aref blk (+ 2 (ash i -1))))
             (nib (if (logbitp 0 i) (ash byte -4) (logand byte 15)))
             (s (* (sext 4 nib) (ash 1 (- 12 shift2))))
             (x (aud-adpcm-predict s p1 p2 filter)))
        (declare (type s32 s x))
        (setf (aref buf (+ o 3 i)) x)
        (setq p2 p1 p1 x)))
    (setf (aref (spuv-prev1 b) v) p1 (aref (spuv-prev2 b) v) p2)
    ;; "Loop Start: Copy current address to [1F801C0Eh+N*10h]"
    (when (logbitp 2 (aref (spuv-flags b) v))
      (setf (aref (spuv-repeat b) v) a)))
  nil)

(defun spuv-next-address (b v step mask)
  "voice V leaves its block: \"Loop End\" jumps to the repeat address (and without \"Loop Repeat\" releases, the
   envelope at zero), else the next block, STEP on in the chip's units within MASK"
  (declare (type spu-voices b) (type u8 v) (type u32 step mask))
  (let ((f (aref (spuv-flags b) v)))
    (if (logbitp 0 f)
        (progn
          (setf (spuv-endx b) (logior (spuv-endx b) (ash 1 v)))
          (setf (aref (spuv-addr b) v) (aref (spuv-repeat b) v))
          (unless (logbitp 1 f)
            (setf (aref (spuv-phase b) v) 4 (aref (spuv-env b) v) 0)))
        (setf (aref (spuv-addr b) v) (logand (+ (aref (spuv-addr b) v) step) mask))))
  nil)

;;; ---- envelopes ----------------------------------------------------------------------------
(defun env-step (level counter exp decr shift step)
  "one sample's step of an envelope at LEVEL with its COUNTER, by [PSXSPX]'s
   \"Envelope Operation\" -> the new level + 65536 * the new counter"
  (declare (type s32 level) (type u32 counter exp decr shift step))
  (let* ((st (if (= decr 1) (- step 8) (- 7 step)))
         (adsr-step (* st (ash 1 (max 0 (- 11 shift)))))   ; (a product: ash of a negative traps in ctil)
         (inc (ash #x8000 (- (max 0 (- shift 11))))))
    (declare (type s32 st adsr-step inc))
    (cond ((and (= exp 1) (= decr 0) (> level #x6000))
           (cond ((< shift 10) (setq adsr-step (ash adsr-step -2)))
                 ((>= shift 11) (setq inc (ash inc -2)))
                 (t (setq adsr-step (ash adsr-step -1) inc (ash inc -1)))))
          ((and (= exp 1) (= decr 1))
           (setq adsr-step (ash (* adsr-step level) -15))))
    (unless (and (= step 3) (= shift 31))
      (setq inc (max inc 1)))
    (let ((c (+ counter inc)))
      (if (not (logbitp 15 c))
          (+ (logand level #xFFFF) (* 65536 c))
          (let ((l (+ level adsr-step)))
            (setq l (if (= decr 0) (clamp16 l) (max l 0)))
            (+ (logand l #xFFFF) 0))))))

(defun spuv-envelope (b v a1 a2)
  "voice V's ADSR, a sample, by its registers ADSR1 (A1) and ADSR2 (A2)"
  (declare (type spu-voices b) (type u8 v) (type u16 a1 a2))
  (let* ((ph (aref (spuv-phase b) v)) (lv (aref (spuv-env b) v))
         (r 0))
    (declare (type u64 r))
    (case ph
      (1 (setq r (env-step lv (aref (spuv-envctr b) v) (bit-at a1 15) 0 (bit-field a1 10 5) (bit-field a1 8 2))))
      (2 (setq r (env-step lv (aref (spuv-envctr b) v) 1 1 (bit-field a1 4 4) 0)))
      (3 (setq r (env-step lv (aref (spuv-envctr b) v) (bit-at a2 15) (bit-at a2 14) (bit-field a2 8 5) (bit-field a2 6 2))))
      (4 (setq r (env-step lv (aref (spuv-envctr b) v) (bit-at a2 5) 1 (bit-field a2 0 5) 0)))
      (t (return-from spuv-envelope nil)))
    (let ((l (sext 16 (logand r #xFFFF))))
      (setf (aref (spuv-env b) v) l (aref (spuv-envctr b) v) (logand (ash r -16) #xFFFF))
      (cond ((and (= ph 1) (>= l #x7FFF)) (setf (aref (spuv-phase b) v) 2 (aref (spuv-envctr b) v) 0))
            ((and (= ph 2) (<= l (* (+ (logand a1 15) 1) #x800))) (setf (aref (spuv-phase b) v) 3 (aref (spuv-envctr b) v) 0))
            ((and (= ph 4) (<= l 0)) (setf (aref (spuv-env b) v) 0 (aref (spuv-phase b) v) 0)))))
  nil)

(defun spu-volume-level (r)
  "a volume register: direct mode's level (bit 15 0: the value * 2); a sweep's target end (approximate)"
  (declare (type u16 r))
  (if (logbitp 15 r)
      (if (logbitp 13 r) 0 #x7FFF)
      (* 2 (sext 15 (logand r #x7FFF)))))

;;; ---- a sample ------------------------------------------------------------------------------

(defun spuv-noise-step (b nshift nstep)
  "the noise generator a sample on, by the chip's noise clock: its shift NSHIFT and its step NSTEP (4 to 7)"
  (declare (type spu-voices b) (type u32 nshift nstep))
  (let* ((tm (- (sext 32 (spuv-noise-timer b)) nstep))
         (n (spuv-noise b))
         (parity (logxor (bit-at n 15) (bit-at n 12) (bit-at n 11) (bit-at n 10) 1)))
    (declare (type s32 tm))
    (when (< tm 0)
      (setf (spuv-noise b) (sext 16 (wrap 16 (+ (* n 2) parity))))
      (setq tm (+ tm (ash #x20000 (- nshift))))
      (when (< tm 0) (setq tm (+ tm (ash #x20000 (- nshift))))))
    (setf (spuv-noise-timer b) (wrap 32 tm)))
  nil)

(defun spuv-step (b v pitch modulated)
  "voice V's step this sample from its PITCH register: with MODULATED 1 (never voice 0), scaled by the output of the
   voice before"
  (declare (type spu-voices b) (type u8 v) (type u16 pitch) (type u32 modulated))
  (if (= modulated 1)
      (logand (ash (* (sext 16 pitch) (+ (aref (spuv-out b) (- v 1)) #x8000)) -15) #xFFFF)
      pitch))

(defun spuv-sample (b v noise)
  "voice V's output this sample: its four samples at the pitch counter through the Gaussian table, or with NOISE 1
   the noise generator's level, times its envelope; kept in SPUV-OUT"
  (declare (type spu-voices b) (type u8 v) (type u32 noise))
  (let* ((c (aref (spuv-counter b) v)) (i (min 27 (ash c -12))) (g (bit-field c 4 8)) (o (+ (* 32 v) i))
         (buf (spuv-buf b))
         (s (if (= noise 1)
                (spuv-noise b)
                (aud-gauss4 g (aref buf o) (aref buf (+ o 1)) (aref buf (+ o 2)) (aref buf (+ o 3)))))
         (out (ash (* (clamp16 s) (aref (spuv-env b) v)) -15)))
    (declare (type s32 s out))
    (setf (aref (spuv-out b) v) out)
    out))

(defun spuv-advance (b v step)
  "voice V's pitch counter STEP on (4000h at most) -> 1 when it left its block: the chip then gives the next one
   (SPUV-NEXT-ADDRESS, SPUV-DECODE)"
  (declare (type spu-voices b) (type u8 v) (type u32 step))
  (let ((nc (+ (aref (spuv-counter b) v) (min step #x4000))))
    (declare (type u32 nc))
    (if (>= nc (ash 28 12))
        (progn (setf (aref (spuv-counter b) v) (- nc (ash 28 12))) 1)
        (progn (setf (aref (spuv-counter b) v) nc) 0))))

;;; ---- keys ----------------------------------------------------------------------------------

(defun spuv-key-on (b v start)
  "voice V keyed on at the chip's address START: attack from 0; the chip then gives its first block"
  (declare (type spu-voices b) (type u8 v) (type u32 start))
  (setf (aref (spuv-addr b) v) start
        (aref (spuv-repeat b) v) start
        (aref (spuv-counter b) v) 0 (aref (spuv-env b) v) 0 (aref (spuv-envctr b) v) 0 (aref (spuv-phase b) v) 1
        (aref (spuv-prev1 b) v) 0 (aref (spuv-prev2 b) v) 0)
  (dotimes (k 32) (setf (aref (spuv-buf b) (+ (* 32 v) k)) 0))
  (setf (spuv-endx b) (logand (spuv-endx b) (lognot (ash 1 v))))
  nil)

(defun spuv-key-off (b v)
  "voice V keyed off: released, unless it is off"
  (declare (type spu-voices b) (type u8 v))
  (unless (= (aref (spuv-phase b) v) 0)
    (setf (aref (spuv-phase b) v) 4 (aref (spuv-envctr b) v) 0))
  nil)

;;; ---- the reverb ----------------------------------------------------------------------------------

;; (spu-reverb-net (LIN RIN) PARAM READ WRITE OUTL OUTR): a step of [PSXSPX]'s "SPU Reverb Formula" with the input
;; LIN RIN, its output set into the places OUTL OUTR. (PARAM name) is the chip's form for each register by its
;; [PSXSPX] name: the volumes (vLIN vRIN vIIR vWALL vCOMB1-4 vAPF1-2 vLOUT vROUT, signed Q15) and the work area's
;; offsets in bytes (mLSAME mRSAME dLSAME dRSAME mLDIFF mRDIFF dLDIFF dRDIFF mLCOMB1-4 mRCOMB1-4 mLAPF1-2 mRAPF1-2
;; dAPF1-2); (READ off) reads the work area OFF bytes from its current address, (WRITE off v) writes it as the chip
;; does. The stages are the audio state's (AUD-RV-REFL, AUD-RV-APF-IN, AUD-RV-APF-OUT), in the formula's order:
;; an all-pass stage's output reads its delayed sample again after its write.
(defmacro spu-reverb-net ((lin rin) param read write outl outr)
  (labels ((p (name) (list param name))
           (rd (x) (list read x))
           (wr (x v) (list write x v))
           (named (fmt k) (intern (format nil fmt k) :dev.audio.spu))
           (comb (side)
             `(+ ,@(loop for k from 1 to 4
                         collect `(aud-q15 ,(p (named "VCOMB~D" k)) ,(rd (p (named side k))))))))
    (let ((l (gensym "L")) (r (gensym "R")) (lo (gensym "LO")) (ro (gensym "RO")))
      `(let* ((,l (aud-q15 ,lin ,(p 'vlin))) (,r (aud-q15 ,rin ,(p 'vrin))))
         (declare (type s32 ,l ,r))
         ;; same side and different side reflections
         ,@(loop for (m d in) in `((mlsame dlsame ,l) (mrsame drsame ,r) (mldiff drdiff ,l) (mrdiff dldiff ,r))
                 collect (wr (p m) `(aud-rv-refl ,in ,(rd (p d)) ,(rd `(- ,(p m) 2)) ,(p 'vwall) ,(p 'viir))))
         ;; the combs
         (let ((,lo ,(comb "MLCOMB~D")) (,ro ,(comb "MRCOMB~D")))
           (declare (type s32 ,lo ,ro))
           ;; the all-pass filters
           ,@(loop for (x m d v) in `((,lo mlapf1 dapf1 vapf1) (,ro mrapf1 dapf1 vapf1)
                                      (,lo mlapf2 dapf2 vapf2) (,ro mrapf2 dapf2 vapf2))
                   append `((setq ,x (aud-rv-apf-in ,x ,(p v) ,(rd `(- ,(p m) ,(p d)))))
                            ,(wr (p m) x)
                            (setq ,x (aud-rv-apf-out ,x ,(p v) ,(rd `(- ,(p m) ,(p d)))))))
           (setq ,outl (aud-q15 (clamp16 ,lo) ,(p 'vlout)) ,outr (aud-q15 (clamp16 ,ro) ,(p 'vrout))))))))

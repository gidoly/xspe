;;;; spu.lisp - the SPU: 24 voices (src/dev/audio/spu), the CD audio input, SPU RAM, capture, reverb, IRQ9; audio out.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The voices are a bank of src/dev/audio/spu's description, which the PS2's SPU2
;;;; makes too: the ADPCM decoding, the interpolation, the envelope, the
;;;; pitch counter and the noise generator are there; the registers, the
;;;; sound RAM, the IRQ address and the mix are here.
;;;;
;;;; [PSXSPX] "Sound Processing Unit (SPU)": 512 KiB of sound RAM, 24 voices
;;;; playing SPU-ADPCM (16-byte blocks of 28 samples: a shift/filter byte, a
;;;; flag byte, 4-bit samples; "Flag Bits": loop end, loop repeat, loop
;;;; start) at a pitch (1000h = 44100 Hz) with 4-point Gaussian
;;;; interpolation ("4-Point Gaussian Interpolation", the table below), an
;;;; ADSR envelope ("Envelope Operation depending on Shift/Step/Mode/
;;;; Direction"), left and right volumes (fixed, or sweeping by the same
;;;; envelope), pitch modulation by the voice before, noise instead of the
;;;; samples ("SPU Noise Generator"); the CD audio input (CD-DA and
;;;; XA-ADPCM from the CD-ROM controller, through the CD's own volume
;;;; matrix ATV0-ATV3, then AVOLL/AVOLR); the main volume; IRQ9 when a voice
;;;; or a transfer touches the IRQ address (ATTR.6). Registers at
;;;; 1F801C00h-1F801FFFh, all 16-bit; transfers by the FIFO (1F801DA8h,
;;;; ATTR mode 1) or DMA4 (modes 2 and 3) at the transfer address.
;;;;
;;;; The capture buffers ("Capture Interrupt"): each sample, the CD input's
;;;; left and right (after the CD volume matrix) and voices 1 and 3's
;;;; outputs are written to SPU RAM at 000h, 400h, 800h and C00h + 2 x the
;;;; capture position (0-1FFh, STATX.11 its upper half), which raises IRQ9
;;;; when it reaches the IRQ address (with RAM_CTRL bits 2-3 not both 0).
;;;;
;;;; Reverb ("SPU Reverb Formula"): the voices with EON (and the CD input
;;;; with ATTR.2) go, by vLIN/vRIN, through the same-side and different-side
;;;; reflections, the four combs and the two all-pass filters in the work
;;;; area (ESA up to 7FFFEh, its address moving a sample at 22050 Hz),
;;;; written only with ATTR.7, out by EVOLL/EVOLR into the mix. The input is
;;;; two samples averaged and the output held for two (approximate: the
;;;; hardware resamples with a 39-tap FIR filter). Without ATTR.7 the
;;;; reverb is silent here; the hardware still reads its buffer then ("Reverb
;;;; Disable"), which with a work area not cleared gives noise this keeps
;;;; out (approximate).
;;;;
;;;; Not modelled yet: sweep phase inversion; vIIR's -8000h quirk. The reverb
;;;; saturates where it writes the work area and at its output, as [PSXSPX]
;;;; says; [BEETLEPSX] saturates to 16 bits between its steps too (the
;;;; reflections' inputs, the all-pass filters' sums), which is not done here.
;;;;
;;;; The SPU runs a sample every 768 CPU cycles (44.1 kHz, the audio
;;;; state's clock), in batches at its event; the stereo mix goes to the
;;;; host's ring at the host's rate (src/lib/audout.lisp), by the rule the
;;;; host asks for (HOLD by default: a frame each time the host's rate in
;;;; steps of 44100 passes, as before the audio state), unless audio is off
;;;; (*AUDIO-ON* 0). The mix's s16 go to the ring as they are (before, the
;;;; platform's f32 x 32767 truncated each one, a value in two lost).
;;;; The reverb is a declared voice (SPU1-REVERB-NET) over a declared delay
;;;; line, its work area (RV-WORK).

(in-package :sys.ps1)

(defconstant spu-cycles 768)            ; 33868800 / 44100
(defconstant spu-batch 32)              ; samples a batch
(defconstant spu-sched-batches 8)       ; 256 samples (5.8 ms) between wakeups when IRQ9 cannot fire

(declaim (type (simple-array (unsigned-byte 16) (512)) *spu-reg*)
         (type (simple-array (unsigned-byte 8) (524288)) *spu-ram*)
         (type u32 *spu-tsa* *spu-stat-irq* *cd-wr* *cd-rd*)
         (type u64 *spu-next*)
         (type (simple-array (signed-byte 16) (16384)) *cd-ring-l* *cd-ring-r*)
         (type u8 *audio-on*))
(defparameter *spu-reg* (make-array 512 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *spu-ram* (make-array 524288 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *spu-voices* (make-spu-voices) "the 24 voices")
(defparameter *spu-tsa* 0)              ; the transfer's current byte address
(defparameter *spu-stat-irq* 0)
(defparameter *spu-next* #xFFFFFFFFFFFFFFFF)  ; the cycle of the next sample
(defparameter *audio-on* 1)
;; CD audio (CD-DA and XA-ADPCM), 44.1 kHz stereo, a ring
(defparameter *cd-ring-l* (make-array 16384 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *cd-ring-r* (make-array 16384 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *cd-wr* 0)
(defparameter *cd-rd* 0)
;; reverb: the work area's current address, the input being averaged, the output held
(declaim (type u32 *rv-cur* *rv-phase*) (type s32 *rv-inl* *rv-inr* *rv-outl* *rv-outr*))
(defparameter *rv-cur* 0)
(defparameter *rv-phase* 0)
(defparameter *rv-inl* 0)
(defparameter *rv-inr* 0)
(defparameter *rv-outl* 0)
(defparameter *rv-outr* 0)

(declaim (type u32 *spu-capture*))
(defparameter *spu-capture* 0)          ; the capture position, 0-1FFh

;; 32-sample batch scratch buffers for voice-outer mixing
(declaim (type (simple-array (signed-byte 32) (32))
               *spu-b-dry-l* *spu-b-dry-r* *spu-b-wet-l* *spu-b-wet-r*
               *spu-b-noise* *spu-b-prev* *spu-b-cap1* *spu-b-cap3*))
(defparameter *spu-b-dry-l* (make-array 32 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *spu-b-dry-r* (make-array 32 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *spu-b-wet-l* (make-array 32 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *spu-b-wet-r* (make-array 32 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *spu-b-noise* (make-array 32 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *spu-b-prev*  (make-array 32 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *spu-b-cap1*  (make-array 32 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *spu-b-cap3*  (make-array 32 :element-type '(signed-byte 32) :initial-element 0))

;;; The registers, 16 bits each, by the names of [PSXSPX] "SPU Memory Layout" and the parts it points to. Each is kept in
;;; *SPU-REG*; what the chip itself gives (ENVX, LSAX, ENDX, STATX, the current volumes) is read from the voices.
(defmacro sreg (off) `(aref *spu-reg* (ash ,off -1)))   ; OFF: from 1F801C00h
(defmacro vreg (v r) `(aref *spu-reg* (+ (* 8 ,v) (ash ,r -1))))

(defdevice spu :size #x400 :width 16 :order :le
  ;; 1A0h, 1BCh, 1BEh and from 260h on ("SPU Unknown Registers"): they keep what is written
  :rest (sreg (logand off #x3FE)) :rest-write ((setf (sreg (logand off #x3FE)) v)))
;; a voice
(defdevreg spu voll  (#x000 :count 24 :stride 16) :place (vreg i 0))
(defdevreg spu volr  (#x002 :count 24 :stride 16) :place (vreg i 2))
(defdevreg spu pitch (#x004 :count 24 :stride 16) :place (vreg i 4))
(defdevreg spu ssa   (#x006 :count 24 :stride 16) :place (vreg i 6))       ; the start address
(defdevreg spu adsr1 (#x008 :count 24 :stride 16) :place (vreg i 8))
(defdevreg spu adsr2 (#x00A :count 24 :stride 16) :place (vreg i #xA))
(defdevreg spu envx  (#x00C :count 24 :stride 16) :place (vreg i #xC)
  :read (logand (aref (spuv-env *spu-voices*) i) #xFFFF)
  :write ((setf (aref (spuv-env *spu-voices*) i) (sext 16 v))))
(defdevreg spu lsax  (#x00E :count 24 :stride 16) :place (vreg i #xE)      ; the repeat address
  :read (ash (aref (spuv-repeat *spu-voices*) i) -3)
  :write ((setf (aref (spuv-repeat *spu-voices*) i) (logand (* 8 v) #x7FFF8))))
;; the whole chip. A pair is a bit a voice: 0-15, then 16-23
(defdevreg spu mvoll #x180 :place (sreg #x180))                            ; the main volume
(defdevreg spu mvolr #x182 :place (sreg #x182))
(defdevreg spu evoll #x184 :place (sreg #x184))                            ; the reverb's output volume
(defdevreg spu evolr #x186 :place (sreg #x186))
(defdevreg spu kon   (#x188 :count 2) :place (sreg (+ #x188 (* 2 i))) :write ((spu-key-on (ash v (if (= i 0) 0 16)))))
(defdevreg spu koff  (#x18C :count 2) :place (sreg (+ #x18C (* 2 i))) :write ((spu-key-off (ash v (if (= i 0) 0 16)))))
(defdevreg spu pmon  (#x190 :count 2) :place (sreg (+ #x190 (* 2 i))))     ; pitch modulation
(defdevreg spu non   (#x194 :count 2) :place (sreg (+ #x194 (* 2 i))))     ; noise
(defdevreg spu eon   (#x198 :count 2) :place (sreg (+ #x198 (* 2 i))))     ; reverb
(defdevreg spu endx  (#x19C :count 2) :access :ro :read (logand (ash (spuv-endx *spu-voices*) (if (= i 0) 0 -16)) #xFFFF))
(defdevreg spu esa   #x1A2 :place (sreg #x1A2) :write ((setq *rv-cur* (logand (* 8 v) #x7FFFE))))   ; the reverb's work area
(defdevreg spu irqa  #x1A4 :place (sreg #x1A4))
(defdevreg spu tsa   #x1A6 :place (sreg #x1A6) :write ((setq *spu-tsa* (logand (* 8 v) #x7FFF8))))
(defdevreg spu data  #x1A8 :place (sreg #x1A8) :write ((spu-ram-write v)))
(defdevreg spu attr  #x1AA :place (sreg #x1AA)
  :fields ((cd 0) (external 1) (cd-reverb 2) (external-reverb 3) (transfer 4 2) (irq 6) (reverb 7) (noise-step 8 2)
           (noise-shift 10 4) (unmute 14) (on 15))
  :write ((unless (logbitp 6 v) (setq *spu-stat-irq* 0))))
(defdevreg spu ram-ctrl #x1AC :place (sreg #x1AC))
(defdevreg spu statx #x1AE :access :ro
  :fields ((mode 0 6 :is (devreg spu attr))
           (irq 6 1 :is *spu-stat-irq*)
           (dma 7 1 :is (if (>= (devfield spu attr transfer) 2) 1 0))
           (dma-write 8 1 :is (if (= (devfield spu attr transfer) 2) 1 0))
           (dma-read 9 1 :is (if (= (devfield spu attr transfer) 3) 1 0))
           (capture-half 11 1 :is (if (>= *spu-capture* #x100) 1 0))))
(defdevreg spu avoll #x1B0 :place (sreg #x1B0))                            ; the CD input's volume
(defdevreg spu avolr #x1B2 :place (sreg #x1B2))
(defdevreg spu bvoll #x1B4 :place (sreg #x1B4))                            ; the external input's: nothing is there
(defdevreg spu bvolr #x1B6 :place (sreg #x1B6))
(defdevreg spu mvolxl #x1B8 :place (sreg #x1B8))                           ; the current main volume: not computed
(defdevreg spu mvolxr #x1BA :place (sreg #x1BA))
(defdevreg spu reverb (#x1C0 :count 32) :place (sreg (+ #x1C0 (* 2 i))))   ; by name in RV-PARAM
(defdevreg spu volxl (#x200 :count 24 :stride 4) :access :ro :read (logand (spu-volume-level (devreg spu voll i)) #xFFFF))
(defdevreg spu volxr (#x202 :count 24 :stride 4) :access :ro :read (logand (spu-volume-level (devreg spu volr i)) #xFFFF))
(define-device-access spu :read spu-registers-read :write spu-registers-write)

(defun spu-irq-armed-p ()
  "IRQ9 enabled on the chip and not yet flagged in STATX.6"
  (let ((attr (devreg spu attr)))
    (and (logbitp 15 attr) (logbitp 6 attr) (= *spu-stat-irq* 0))))

(defun spu-schedule ()
  "next SPU wakeup: 32 samples while IRQ9 can fire, else aligned to 256-sample boundaries (draining 32-sample batches on access)"
  (if (spu-irq-armed-p)
      (sched-at ev-spu *spu-next*)
      (let* ((period (* spu-cycles spu-batch spu-sched-batches))
             (r (mod *spu-next* period)))
        (declare (type u64 period r))
        (sched-at ev-spu (if (= r 0) *spu-next* (+ *spu-next* (- period r))))))
  nil)

(defun spu-read16 (o)
  "register at O, once the samples due before it are made"
  (declare (type u32 o))
  (when (<= *spu-next* *now*) (spu-event))
  (ps1-spu-sync)
  (spu-registers-read o))

(defun spu-write16 (o h)
  "H to the register at O, once the samples due before it are made"
  (declare (type u32 o) (type u16 h))
  (when (<= *spu-next* *now*) (spu-event))
  (ps1-spu-sync)
  (spu-registers-write o h)
  (spu-schedule))

(defun spu-irq-check (addr)
  "SPU RAM byte ADDR is accessed: IRQ9 when it is the IRQ address's 16-byte block"
  (declare (type u32 addr))
  (when (and (spu-irq-armed-p)
             (= (logand addr #x7FFF0) (logand (* 8 (devreg spu irqa)) #x7FFF0)))
    (setq *spu-stat-irq* 1)
    (irq-raise +irq-spu+))
  nil)

(defun spu-reset ()
  (ps1-spu-sync)
  (dotimes (i 512) (setf (aref *spu-reg* i) 0))
  (spuv-reset *spu-voices*)
  (setq *spu-tsa* 0 *spu-stat-irq* 0 *cd-wr* 0 *cd-rd* 0)
  (setq *spu-next* (+ *now* (* spu-cycles spu-batch)))
  (spu-schedule)
  nil)

;;; ---- a voice's block ---------------------------------------------------------------------

(defun v-decode (v)
  "voice V's block at its address to the voices (the IRQ address checked): its 16 bytes read, decoded"
  (declare (type u8 v))
  (let ((a (logand (aref (spuv-addr *spu-voices*) v) #x7FFF0)) (blk (spuv-block *spu-voices*)))
    (spu-irq-check a)
    (dotimes (k 16) (setf (aref blk k) (aref *spu-ram* (+ a k))))
    (spuv-decode *spu-voices* v a))
  nil)

(defun v-decode-fast (v)
  "decode voice V's 16-byte ADPCM block directly from *SPU-RAM* in 14 byte pairs (bit-exact with V-DECODE)"
  (declare (type u8 v))
  (let* ((b *spu-voices*)
         (a (logand (aref (spuv-addr b) v) #x7FFF0))
         (ram *spu-ram*)
         (o (* 32 v))
         (buf (spuv-buf b))
         (hdr (aref ram a))
         (fl (aref ram (+ a 1)))
         (p1 (aref (spuv-prev1 b) v))
         (p2 (aref (spuv-prev2 b) v)))
    (declare (type u32 a o hdr fl) (type s32 p1 p2))
    (spu-irq-check a)
    (setf (aref (spuv-flags b) v) fl)
    (setf (aref buf o) (aref buf (+ o 28))
          (aref buf (+ o 1)) (aref buf (+ o 29))
          (aref buf (+ o 2)) (aref buf (+ o 30)))
    (with-adpcm (xa hdr (logand (ash hdr -4) 7)) (p1 p2)
      (dotimes (j 14)
        (let ((byte (aref ram (+ a 2 j)))
              (dst (+ o 3 (* 2 j))))
          (declare (type u32 byte dst))
          (setf (aref buf dst) (adpcm-next byte)
                (aref buf (+ dst 1)) (adpcm-next (ash byte -4))))))
    (setf (aref (spuv-prev1 b) v) p1 (aref (spuv-prev2 b) v) p2)
    (when (logbitp 2 fl)
      (setf (aref (spuv-repeat b) v) a)))
  nil)

(defun v-decode-silent (v)
  "silent voice V (env 0, phase 0 or 4): check IRQ and update flags/repeat without decoding ADPCM"
  (declare (type u8 v))
  (let* ((a (logand (aref (spuv-addr *spu-voices*) v) #x7FFF0))
         (fl (aref *spu-ram* (+ a 1))))
    (declare (type u32 a fl))
    (spu-irq-check a)
    (setf (aref (spuv-flags *spu-voices*) v) fl)
    (when (logbitp 2 fl)
      (setf (aref (spuv-repeat *spu-voices*) v) a)))
  nil)

;;; ---- a sample ------------------------------------------------------------------------------

(defun cd-ring-push (l r)
  (declare (type s32 l r))
  (let ((w *cd-wr*))
    (when (< (wrap 14 (- w *cd-rd*)) 16000)
      (setf (aref *cd-ring-l* w) (clamp16 l) (aref *cd-ring-r* w) (clamp16 r))
      (setq *cd-wr* (wrap 14 (+ w 1)))))
  nil)

(defun spu-capture-write (base v)
  "sample V to capture buffer BASE (000h, 400h, 800h, C00h) at the capture position"
  (declare (type u32 base) (type s32 v))
  (let ((a (+ base (* 2 *spu-capture*))))
    (setf (aref *spu-ram* a) (logand v #xFF) (aref *spu-ram* (+ a 1)) (logand (ash v -8) #xFF))
    (when (and (spu-irq-armed-p) (/= (logand (devreg spu ram-ctrl) #xC) 0))
      (spu-irq-check a)))
  nil)

;; the reverb's work area in the SPU RAM, ESA up to 7FFFEh: its offsets are bytes from the current address, and it is
;; written only with ATTR.7. ESA and the offsets count 8 bytes, so all are even and the area has 2 bytes at least.
;; "BufferAddress = MAX(ESA, (BufferAddress+2) AND 7FFFEh)"
(defmacro rv-base () '(logand (* 8 (devreg spu esa)) #x7FFFE))
(defdelay rv-work :type s16 :at *rv-cur* :step (max (rv-base) (logand (+ *rv-cur* 2) #x7FFFE))
  :in (*spu-ram* (rv-base)) :length (- #x80000 (rv-base)) :when (logbitp 7 (devreg spu attr)))

;; the reverb's registers by [PSXSPX]'s names: the volumes signed, the offsets x 8 in bytes
(defmacro rv (name)
  (let* ((names '(dapf1 dapf2 viir vcomb1 vcomb2 vcomb3 vcomb4 vwall vapf1 vapf2 mlsame mrsame mlcomb1 mrcomb1
                  mlcomb2 mrcomb2 dlsame drsame mldiff mrdiff mlcomb3 mrcomb3 mlcomb4 mrcomb4 dldiff drdiff mlapf1
                  mrapf1 mlapf2 mrapf2 vlin vrin))
         (k (position name names)))
    (cond ((eq name 'vlout) '(sext 16 (devreg spu evoll)))
          ((eq name 'vrout) '(sext 16 (devreg spu evolr)))
          ((null k) (error "rv: ~S is no reverb register" name))
          ((char= (char (symbol-name name) 0) #\V) `(sext 16 (devreg spu reverb ,k)))
          (t `(* 8 (devreg spu reverb ,k))))))

;; [PSXSPX]'s "SPU Reverb Formula", a step at 22050 Hz with the input LIN RIN: the same side's and the other side's
;; reflections, the four combs and the two all-passes of each side
(defvoice spu1-reverb-net ()
  (:gain aud-q15)
  (:let (inl s32 (g lin (rv vlin))) (inr s32 (g rin (rv vrin))))
  (:reflect (rv-work (rv mlsame)) :from (rv-work (rv dlsame)) :in inl :wall (rv vwall) :iir (rv viir) :back 2)
  (:reflect (rv-work (rv mrsame)) :from (rv-work (rv drsame)) :in inr :wall (rv vwall) :iir (rv viir) :back 2)
  (:reflect (rv-work (rv mldiff)) :from (rv-work (rv drdiff)) :in inl :wall (rv vwall) :iir (rv viir) :back 2)
  (:reflect (rv-work (rv mrdiff)) :from (rv-work (rv dldiff)) :in inr :wall (rv vwall) :iir (rv viir) :back 2)
  (:taps combl ((rv vcomb1) (rv-work (rv mlcomb1))) ((rv vcomb2) (rv-work (rv mlcomb2)))
               ((rv vcomb3) (rv-work (rv mlcomb3))) ((rv vcomb4) (rv-work (rv mlcomb4))))
  (:taps combr ((rv vcomb1) (rv-work (rv mrcomb1))) ((rv vcomb2) (rv-work (rv mrcomb2)))
               ((rv vcomb3) (rv-work (rv mrcomb3))) ((rv vcomb4) (rv-work (rv mrcomb4))))
  (:allpass combl (rv vapf1) :at (rv-work (rv mlapf1)) :delay (rv dapf1))
  (:allpass combr (rv vapf1) :at (rv-work (rv mrapf1)) :delay (rv dapf1))
  (:allpass combl (rv vapf2) :at (rv-work (rv mlapf2)) :delay (rv dapf2))
  (:allpass combr (rv vapf2) :at (rv-work (rv mrapf2)) :delay (rv dapf2))
  (:set *rv-outl* (g (clamp16 combl) (rv vlout)))
  (:set *rv-outr* (g (clamp16 combr) (rv vrout)))
  (:do (rv-work-step)))
(defvoices spu-reverb (spu1-reverb-net) :args ((lin s32) (rin s32)))

;; the output: the mix at 44.1 kHz, the state's clock, to the ring's rate by the rule the host asks for (HOLD, as
;; before the audio state, unless --audio-resample says another)
(defvar *spu-rs* (make-aud-rs) "44.1 kHz to the ring's rate")
(declaim (type u8 *spu-out*))
(defparameter *spu-out* 0)              ; 1: the output is open, 2: none

(defun spu-out-frame (l r)
  "a 44.1 kHz stereo frame of the mix to the host's ring"
  (declare (type s32 l r))
  (when (= *spu-out* 0)
    (setq *spu-out* (if (and (= *audio-on* 1) (= (aout-start 44100) 1)) 1 2))
    (when (= *spu-out* 1) (aud-rs-set *spu-rs* 44100 (aout-rate) (aout-rule 0))))
  (when (= *spu-out* 1)
    (aud-rs-feed (*spu-rs* l r ol or)
      (aout-frame ol or)))
  nil)

;; the voice (dev/audio/spu) on this chip's registers: its sides are the dry mix and the reverb's (EON)
(define-spu-voice spu1-voice (b v)
  :pitch (devreg spu pitch v) :modulated (if (and (> v 0) (logbitp v pmon)) 1 0) :noise (bit-at non v)
  :adsr1 (devreg spu adsr1 v) :adsr2 (devreg spu adsr2 v)
  :amps ((if (or (= (aref (spuv-phase b) v) 0) (= (aref (spuv-out b) v) 0)) 0 (spu-volume-level (devreg spu voll v)))
         (if (or (= (aref (spuv-phase b) v) 0) (= (aref (spuv-out b) v) 0)) 0 (spu-volume-level (devreg spu volr v)))
         (if (or (= (aref (spuv-phase b) v) 0) (= (aref (spuv-out b) v) 0) (not (logbitp v eon))) 0 (spu-volume-level (devreg spu voll v)))
         (if (or (= (aref (spuv-phase b) v) 0) (= (aref (spuv-out b) v) 0) (not (logbitp v eon))) 0 (spu-volume-level (devreg spu volr v))))
  :block-step 16 :mask #x7FFFF :fetch (v-decode v)
  :silent (spuv-voice-silent-p b v) :fetch-silent (v-decode-silent v))

;; what stands behind the voices: a sample off the CD's ring into the capture buffers and, with ATTR.0, at AVOLL/AVOLR
;; into the dry mix and, with ATTR.2 too, into the reverb's input
(defvoice spu1-cd ()
  (:let (cl s32 (if (= *cd-rd* *cd-wr*) 0 (aref *cd-ring-l* *cd-rd*)))
        (cr s32 (if (= *cd-rd* *cd-wr*) 0 (aref *cd-ring-r* *cd-rd*))))
  (:branch (:while (/= *cd-rd* *cd-wr*)) (:set *cd-rd* (wrap 14 (+ *cd-rd* 1))))
  (:do (spu-capture-write 0 cl))
  (:do (spu-capture-write #x400 cr))
  (:do (spu-capture-write #x800 (aref (spuv-out *spu-voices*) 1)))
  (:do (spu-capture-write #xC00 (aref (spuv-out *spu-voices*) 3)))
  (:set *spu-capture* (logand (+ *spu-capture* 1) #x1FF))
  (:while (logbitp 0 attr))
  (:let (ql s32 (ash (* cl (sext 16 (devreg spu avoll))) -15)) (qr s32 (ash (* cr (sext 16 (devreg spu avolr))) -15)))
  (:send dry-l ql)
  (:send dry-r qr)
  (:while (logbitp 2 attr))
  (:send wet-l ql)
  (:send wet-r qr))

(defvoice spu1-reverb ()                ; at 22050 Hz: two samples' input added and halved, its output held for two
  (:set *rv-inl* (+ *rv-inl* (clamp16 wet-l)))
  (:set *rv-inr* (+ *rv-inr* (clamp16 wet-r)))
  (:branch (:every 2 :up *rv-phase*)
           (:branch (:while (logbitp 7 attr)) (:do (spu-reverb (ash *rv-inl* -1) (ash *rv-inr* -1))))
           (:branch (:while (not (logbitp 7 attr))) (:set *rv-outl* 0) (:set *rv-outr* 0))
           (:set *rv-inl* 0)
           (:set *rv-inr* 0))
  (:send dry-l *rv-outl*)
  (:send dry-r *rv-outr*))

(defvoice spu1-main ()                  ; the main volume, with ATTR.14, and the frame to the host
  (:do (spu-out-frame
        (if (logbitp 14 attr) (clamp16 (ash (* (clamp16 dry-l) (spu-volume-level (devreg spu mvoll))) -15)) 0)
        (if (logbitp 14 attr) (clamp16 (ash (* (clamp16 dry-r) (spu-volume-level (devreg spu mvolr))) -15)) 0))))

(defun spu-sample ()
  "one 44.1 kHz sample of every voice, mixed"
  (let ((attr (devreg spu attr)) (pmon (logior (devreg spu pmon 0) (ash (devreg spu pmon 1) 16)))
        (non (logior (devreg spu non 0) (ash (devreg spu non 1) 16)))
        (eon (logior (devreg spu eon 0) (ash (devreg spu eon 1) 16))))
    (spuv-noise-step *spu-voices* (bit-field attr 10 4) (+ 4 (bit-field attr 8 2)))
    (let ((b *spu-voices*))
      ;; the voices' four sides are the buses that the CD and the reverb add to
      (voices-sound (spu1-voice spu1-cd spu1-reverb spu1-main) dry-l dry-r wet-l wet-r))))

(defun spu-idle-p ()
  "true when all 24 voices are off with zero pitch and envelope, CD ring is empty, reverb is off and silent, and IRQ9 cannot fire"
  (let ((attr (devreg spu attr)) (b *spu-voices*))
    (when (or (/= *cd-rd* *cd-wr*) (logbitp 7 attr) (/= *rv-outl* 0) (/= *rv-outr* 0) (spu-irq-armed-p))
      (return-from spu-idle-p nil))
    (dotimes (v 24)
      (when (or (/= (aref (spuv-phase b) v) 0)
                (/= (aref (spuv-env b) v) 0)
                (/= (devreg spu pitch v) 0))
        (return-from spu-idle-p nil))))
  t)

(defun spu-idle-batch ()
  "one 32-sample batch when SPU-IDLE-P holds: capture zeroed, noise stepped, silence sent to the host"
  (let* ((attr (devreg spu attr))
         (nshift (bit-field attr 10 4))
         (nstep (+ 4 (bit-field attr 8 2)))
         (b *spu-voices*)
         (ram *spu-ram*))
    (declare (type u32 nshift nstep))
    (dotimes (v 24) (setf (aref (spuv-out b) v) 0))
    (dotimes (k spu-batch)
      (spuv-noise-step b nshift nstep)
      (let ((a (* 2 *spu-capture*)))
        (declare (type u32 a))
        (setf (aref ram a) 0 (aref ram (+ a 1)) 0
              (aref ram (+ #x400 a)) 0 (aref ram (+ #x401 a)) 0
              (aref ram (+ #x800 a)) 0 (aref ram (+ #x801 a)) 0
              (aref ram (+ #xC00 a)) 0 (aref ram (+ #xC01 a)) 0))
      (setq *spu-capture* (logand (+ *spu-capture* 1) #x1FF)))
    (setq *rv-inl* 0 *rv-inr* 0)
    (spu-ensure-out)
    (when (= *spu-out* 1)
      (dotimes (k spu-batch) (spu-out-frame 0 0))))
  nil)

(defun spu-batch-safe-p (attr)
  "true when no voice can fetch ADPCM blocks from capture RAM (< 1000h) or active reverb RAM (>= ESA) during a 32-sample batch"
  (declare (type u16 attr))
  (let* ((b *spu-voices*)
         (addrs (spuv-addr b))
         (reps (spuv-repeat b))
         (hi (if (logbitp 7 attr) (logand (* 8 (devreg spu esa)) #x7FFFE) #x80000)))
    (declare (type u32 hi))
    (dotimes (v 24)
      (when (/= (devreg spu pitch v) 0)
        (let ((a (aref addrs v)) (r (aref reps v)))
          (declare (type u32 a r))
          (when (or (< a #x1000) (> (+ a #x60) hi)
                    (< r #x1000) (> (+ r #x60) hi))
            (return-from spu-batch-safe-p nil))))))
  t)

(defun spu-batch-voice-steady (b v pitch env is-eon)
  "fast path for a steady-sustain ADPCM voice (ph=3, env>0, s-sh=31, s-st=3, no noise/PMON/capture)"
  (declare (type spu-voices b) (type u8 v) (type u16 pitch) (type s32 env))
  (let* ((vl (spu-volume-level (devreg spu voll v)))
         (vr (spu-volume-level (devreg spu volr v)))
         (pc (aref (spuv-counter b) v))
         (step (min pitch #x4000))
         (buf (spuv-buf b))
         (buf-base (* 32 v))
         (dry-l *spu-b-dry-l*)
         (dry-r *spu-b-dry-r*)
         (wet-l *spu-b-wet-l*)
         (wet-r *spu-b-wet-r*)
         (ph 3)
         (last-out 0))
    (declare (type s32 vl vr last-out)
             (type u32 pc step buf-base)
             (type u8 ph))
    (if (< (+ pc (* spu-batch step)) #x1C000)
        ;; Zero block crossings in all 32 samples: tight branchless Gaussian + mix loop
        (if is-eon
            (dotimes (k spu-batch)
              (let* ((i (ash pc -12))
                     (g (bit-field pc 4 8))
                     (o (+ buf-base i))
                     (raw (clamp16 (aud-gauss4 g (aref buf o) (aref buf (+ o 1))
                                               (aref buf (+ o 2)) (aref buf (+ o 3)))))
                     (out (ash (* raw env) -15))
                     (dl (ash (* out vl) -15))
                     (dr (ash (* out vr) -15)))
                (declare (type u32 i g o) (type s32 raw out dl dr))
                (setq last-out out pc (+ pc step))
                (setf (aref dry-l k) (+ (aref dry-l k) dl)
                      (aref dry-r k) (+ (aref dry-r k) dr)
                      (aref wet-l k) (+ (aref wet-l k) dl)
                      (aref wet-r k) (+ (aref wet-r k) dr))))
            (dotimes (k spu-batch)
              (let* ((i (ash pc -12))
                     (g (bit-field pc 4 8))
                     (o (+ buf-base i))
                     (raw (clamp16 (aud-gauss4 g (aref buf o) (aref buf (+ o 1))
                                               (aref buf (+ o 2)) (aref buf (+ o 3)))))
                     (out (ash (* raw env) -15))
                     (dl (ash (* out vl) -15))
                     (dr (ash (* out vr) -15)))
                (declare (type u32 i g o) (type s32 raw out dl dr))
                (setq last-out out pc (+ pc step))
                (setf (aref dry-l k) (+ (aref dry-l k) dl)
                      (aref dry-r k) (+ (aref dry-r k) dr)))))
        ;; Block crossing(s) during batch, steady sustain (handles Loop End without Repeat)
        (dotimes (k spu-batch)
          (let ((quiet (and (= env 0) (or (= ph 0) (= ph 4))))
                (out 0))
            (declare (type s32 out))
            (if quiet
                (when (= ph 4) (setq ph 0))
                (let* ((i (min 27 (ash pc -12)))
                       (g (bit-field pc 4 8))
                       (o (+ buf-base i))
                       (raw (clamp16 (aud-gauss4 g (aref buf o) (aref buf (+ o 1))
                                                 (aref buf (+ o 2)) (aref buf (+ o 3))))))
                  (declare (type u32 i g o) (type s32 raw))
                  (setq out (ash (* raw env) -15))
                  (when (/= out 0)
                    (let ((dl (ash (* out vl) -15))
                          (dr (ash (* out vr) -15)))
                      (declare (type s32 dl dr))
                      (setf (aref dry-l k) (+ (aref dry-l k) dl)
                            (aref dry-r k) (+ (aref dry-r k) dr))
                      (when is-eon
                        (setf (aref wet-l k) (+ (aref wet-l k) dl)
                              (aref wet-r k) (+ (aref wet-r k) dr)))))))
            (setq last-out out pc (+ pc step))
            (loop while (>= pc #x1C000) do
              (setq pc (- pc #x1C000))
              (setf (aref (spuv-phase b) v) ph
                    (aref (spuv-env b) v) env)
              (spuv-next-address b v 16 #x7FFFF)
              (setq ph (aref (spuv-phase b) v)
                    env (aref (spuv-env b) v))
              (if quiet (v-decode-silent v) (v-decode-fast v))))))
    (setf (aref (spuv-phase b) v) ph
          (aref (spuv-env b) v) env
          (aref (spuv-counter b) v) pc
          (aref (spuv-out b) v) last-out))
  nil)

(defun spu-batch-voice (b v pmon non eon)
  "run voice V for SPU-BATCH (32) samples into the batch dry/wet/capture/PMON buffers"
  (declare (type spu-voices b) (type u8 v) (type u32 pmon non eon))
  (let* ((pitch (devreg spu pitch v))
         (ph (aref (spuv-phase b) v))
         (env (aref (spuv-env b) v))
         (is-mod (if (and (> v 0) (logbitp v pmon)) 1 0))
         (need-prev (and (< v 23) (logbitp (+ v 1) pmon)))
         (prev *spu-b-prev*)
         (cap1 *spu-b-cap1*)
         (cap3 *spu-b-cap3*))
    (declare (type u16 pitch) (type u8 ph is-mod) (type s32 env))
    (cond
      ;; Silent at batch start (env=0, phase 0 or 4): stays silent for the entire batch
      ((and (= env 0) (or (= ph 0) (= ph 4)))
       (when (= v 1) (dotimes (k spu-batch) (setf (aref cap1 k) 0)))
       (when (= v 3) (dotimes (k spu-batch) (setf (aref cap3 k) 0)))
       (setf (aref (spuv-out b) v) 0)
       (cond
         ((= pitch 0)
          (when need-prev (dotimes (k spu-batch) (setf (aref prev k) 0)))
          (when (= ph 4) (setf (aref (spuv-phase b) v) 0)))
         ((= is-mod 0)
          (when need-prev (dotimes (k spu-batch) (setf (aref prev k) 0)))
          (let ((step (min pitch #x4000))
                (pc (aref (spuv-counter b) v)))
            (declare (type u32 step pc))
            (if (< (+ pc (* spu-batch step)) #x1C000)
                (progn
                  (setf (aref (spuv-counter b) v) (+ pc (* spu-batch step)))
                  (when (= ph 4) (setf (aref (spuv-phase b) v) 0)))
                (progn
                  (dotimes (k spu-batch)
                    (when (= ph 4) (setq ph 0))
                    (setq pc (+ pc step))
                    (loop while (>= pc #x1C000) do
                      (setq pc (- pc #x1C000))
                      (setf (aref (spuv-phase b) v) ph)
                      (spuv-next-address b v 16 #x7FFFF)
                      (setq ph (aref (spuv-phase b) v))
                      (v-decode-silent v)))
                  (setf (aref (spuv-phase b) v) ph
                        (aref (spuv-counter b) v) pc)))))
         (t
          (let ((pc (aref (spuv-counter b) v))
                (spitch (sext 16 pitch)))
            (declare (type u32 pc) (type s32 spitch))
            (dotimes (k spu-batch)
              (when (= ph 4) (setq ph 0))
              (let ((pitched (logand (ash (* spitch (+ (aref prev k) #x8000)) -15) #xFFFF)))
                (declare (type u32 pitched))
                (when need-prev (setf (aref prev k) 0))
                (when (/= pitched 0)
                  (setq pc (+ pc (min pitched #x4000)))
                  (loop while (>= pc #x1C000) do
                    (setq pc (- pc #x1C000))
                    (setf (aref (spuv-phase b) v) ph)
                    (spuv-next-address b v 16 #x7FFFF)
                    (setq ph (aref (spuv-phase b) v))
                    (v-decode-silent v)))))
            (setf (aref (spuv-phase b) v) ph
                  (aref (spuv-counter b) v) pc)))))
      ;; Fast path: steady sustain ADPCM voice (ph=3, env>0, s-sh=31, s-st=3, no noise/PMON/capture)
      ((and (= ph 3) (> env 0) (/= pitch 0)
            (= is-mod 0) (not need-prev) (/= v 1) (/= v 3)
            (= (bit-at non v) 0)
            (= (bit-field (devreg spu adsr2 v) 8 5) 31)
            (= (bit-field (devreg spu adsr2 v) 6 2) 3))
       (spu-batch-voice-steady b v pitch env (logbitp v eon)))
      ;; Active voice: hoist registers, volumes, ADSR bitfields, and loop-carried voice state
      (t
       (let* ((adsr1 (devreg spu adsr1 v))
              (adsr2 (devreg spu adsr2 v))
              (vl (spu-volume-level (devreg spu voll v)))
              (vr (spu-volume-level (devreg spu volr v)))
              (is-noise (bit-at non v))
              (is-eon (logbitp v eon))
              (ctr (aref (spuv-envctr b) v))
              (pc (aref (spuv-counter b) v))
              (buf (spuv-buf b))
              (buf-base (* 32 v))
              (spitch (sext 16 pitch))
              (pitch-step (min pitch #x4000))
              (sustain-lvl (* (+ (logand adsr1 15) 1) #x800))
              (a-exp (bit-at adsr1 15))
              (a-sh (bit-field adsr1 10 5))
              (a-st (bit-field adsr1 8 2))
              (d-sh (bit-field adsr1 4 4))
              (s-exp (bit-at adsr2 15))
              (s-dec (bit-at adsr2 14))
              (s-sh (bit-field adsr2 8 5))
              (s-st (bit-field adsr2 6 2))
              (r-exp (bit-at adsr2 5))
              (r-sh (bit-field adsr2 0 5))
              (dry-l *spu-b-dry-l*)
              (dry-r *spu-b-dry-r*)
              (wet-l *spu-b-wet-l*)
              (wet-r *spu-b-wet-r*)
              (noise-b *spu-b-noise*)
              (last-out 0))
         (declare (type u16 adsr1 adsr2)
                  (type s32 vl vr spitch sustain-lvl last-out)
                  (type u32 is-noise ctr pc buf-base pitch-step
                            a-exp a-sh a-st d-sh s-exp s-dec s-sh s-st r-exp r-sh))
         (dotimes (k spu-batch)
           (let ((quiet (and (= env 0) (or (= ph 0) (= ph 4))))
                 (out 0))
             (declare (type s32 out))
             (if quiet
                 (when (= ph 4) (setq ph 0))
                 (let ((raw (if (= is-noise 1)
                                (clamp16 (aref noise-b k))
                                (let* ((i (min 27 (ash pc -12)))
                                       (g (bit-field pc 4 8))
                                       (o (+ buf-base i)))
                                  (declare (type u32 i g o))
                                  (clamp16 (aud-gauss4 g (aref buf o) (aref buf (+ o 1))
                                                       (aref buf (+ o 2)) (aref buf (+ o 3))))))))
                   (declare (type s32 raw))
                   (setq out (ash (* raw env) -15))
                   (when (and (/= ph 0) (/= out 0))
                     (let ((dl (ash (* out vl) -15))
                           (dr (ash (* out vr) -15)))
                       (declare (type s32 dl dr))
                       (setf (aref dry-l k) (+ (aref dry-l k) dl)
                             (aref dry-r k) (+ (aref dry-r k) dr))
                       (when is-eon
                         (setf (aref wet-l k) (+ (aref wet-l k) dl)
                               (aref wet-r k) (+ (aref wet-r k) dr)))))))
             (setq last-out out)
             (let ((pitched (if (and (= is-mod 1) (/= pitch 0))
                                (logand (ash (* spitch (+ (aref prev k) #x8000)) -15) #xFFFF)
                                pitch)))
               (declare (type u32 pitched))
               (when need-prev (setf (aref prev k) out))
               (when (= v 1) (setf (aref cap1 k) out))
               (when (= v 3) (setf (aref cap3 k) out))
               (unless quiet
                 (case ph
                   (1 (env-move env ctr a-exp 0 a-sh a-st)
                      (when (>= env #x7FFF) (setq ph 2 ctr 0)))
                   (2 (env-move env ctr 1 1 d-sh 0)
                      (when (<= env sustain-lvl) (setq ph 3 ctr 0)))
                   (3 (unless (and (= s-sh 31) (= s-st 3))
                        (env-move env ctr s-exp s-dec s-sh s-st)))
                   (4 (env-move env ctr r-exp 1 r-sh 0)
                      (when (<= env 0) (setq ph 0 env 0)))))
               (when (/= pitched 0)
                 (setq pc (+ pc (if (= is-mod 0) pitch-step (min pitched #x4000))))
                 (loop while (>= pc #x1C000) do
                   (setq pc (- pc #x1C000))
                   (setf (aref (spuv-phase b) v) ph
                         (aref (spuv-env b) v) env)
                   (spuv-next-address b v 16 #x7FFFF)
                   (setq ph (aref (spuv-phase b) v)
                         env (aref (spuv-env b) v))
                   (if quiet (v-decode-silent v) (v-decode-fast v)))))))
         (setf (aref (spuv-phase b) v) ph
               (aref (spuv-env b) v) env
               (aref (spuv-envctr b) v) ctr
               (aref (spuv-counter b) v) pc
               (aref (spuv-out b) v) last-out)))))
  nil)

(defun spu-batch-finish-norev (attr)
  "CD audio, capture buffers, silent reverb update, and main output for a 32-sample batch with ATTR.7 = 0"
  (declare (type u16 attr))
  (let* ((cd-on (logbitp 0 attr))
         (cd-rev (and cd-on (logbitp 2 attr)))
         (avoll (sext 16 (devreg spu avoll)))
         (avolr (sext 16 (devreg spu avolr)))
         (unmute (logbitp 14 attr))
         (mvoll (if unmute (spu-volume-level (devreg spu mvoll)) 0))
         (mvolr (if unmute (spu-volume-level (devreg spu mvolr)) 0))
         (irqa-blk (logand (* 8 (devreg spu irqa)) #x7FFF0))
         (cap-irq (and (spu-irq-armed-p) (/= (logand (devreg spu ram-ctrl) #xC) 0) (< irqa-blk #x1000)))
         (rd *cd-rd*)
         (wr *cd-wr*)
         (cap *spu-capture*)
         (rv-ph *rv-phase*)
         (rv-il *rv-inl*)
         (rv-ir *rv-inr*)
         (rv-ol *rv-outl*)
         (rv-or *rv-outr*)
         (ram *spu-ram*)
         (dry-l *spu-b-dry-l*)
         (dry-r *spu-b-dry-r*)
         (wet-l *spu-b-wet-l*)
         (wet-r *spu-b-wet-r*)
         (cap1 *spu-b-cap1*)
         (cap3 *spu-b-cap3*)
         (cdl *cd-ring-l*)
         (cdr *cd-ring-r*))
    (declare (type s32 avoll avolr mvoll mvolr rv-il rv-ir rv-ol rv-or)
             (type u32 irqa-blk rd wr cap rv-ph))
    (when (= *spu-out* 0)
      (setq *spu-out* (if (and (= *audio-on* 1) (= (aout-start 44100) 1)) 1 2))
      (when (= *spu-out* 1) (aud-rs-set *spu-rs* 44100 (aout-rate) (aout-rule 0))))
    (let ((out-on (= *spu-out* 1)))
      (dotimes (k spu-batch)
        (let ((cl 0) (cr 0) (dl (aref dry-l k)) (dr (aref dry-r k))
              (wl (aref wet-l k)) (wr-s (aref wet-r k))
              (a (* 2 cap)) (c1 (aref cap1 k)) (c3 (aref cap3 k)))
          (declare (type s32 cl cr dl dr wl wr-s c1 c3) (type u32 a))
          (when (/= rd wr)
            (setq cl (aref cdl rd) cr (aref cdr rd) rd (wrap 14 (+ rd 1))))
          (setf (aref ram a) (logand cl #xFF) (aref ram (+ a 1)) (logand (ash cl -8) #xFF)
                (aref ram (+ #x400 a)) (logand cr #xFF) (aref ram (+ #x401 a)) (logand (ash cr -8) #xFF)
                (aref ram (+ #x800 a)) (logand c1 #xFF) (aref ram (+ #x801 a)) (logand (ash c1 -8) #xFF)
                (aref ram (+ #xC00 a)) (logand c3 #xFF) (aref ram (+ #xC01 a)) (logand (ash c3 -8) #xFF))
          (when cap-irq
            (spu-irq-check a)
            (spu-irq-check (+ #x400 a))
            (spu-irq-check (+ #x800 a))
            (spu-irq-check (+ #xC00 a)))
          (setq cap (logand (+ cap 1) #x1FF))
          (when cd-on
            (let ((ql (ash (* cl avoll) -15)) (qr (ash (* cr avolr) -15)))
              (declare (type s32 ql qr))
              (setq dl (+ dl ql) dr (+ dr qr))
              (when cd-rev (setq wl (+ wl ql) wr-s (+ wr-s qr)))))
          (setq rv-il (+ rv-il (clamp16 wl))
                rv-ir (+ rv-ir (clamp16 wr-s))
                rv-ph (+ rv-ph 1))
          (when (>= rv-ph 2)
            (setq rv-ph 0 rv-ol 0 rv-or 0 rv-il 0 rv-ir 0))
          (setq dl (+ dl rv-ol) dr (+ dr rv-or))
          (when out-on
            (spu-out-frame
             (if unmute (clamp16 (ash (* (clamp16 dl) mvoll) -15)) 0)
             (if unmute (clamp16 (ash (* (clamp16 dr) mvolr) -15)) 0))))))
    (setq *cd-rd* rd *spu-capture* cap
          *rv-phase* rv-ph *rv-inl* rv-il *rv-inr* rv-ir *rv-outl* rv-ol *rv-outr* rv-or))
  nil)

(defun spu-batch-finish-rev (attr)
  "CD audio, capture buffers, hoisted 22.05 kHz reverb, and main output for a 32-sample batch with ATTR.7 = 1"
  (declare (type u16 attr))
  (let* ((cd-on (logbitp 0 attr))
         (cd-rev (and cd-on (logbitp 2 attr)))
         (avoll (sext 16 (devreg spu avoll)))
         (avolr (sext 16 (devreg spu avolr)))
         (unmute (logbitp 14 attr))
         (mvoll (if unmute (spu-volume-level (devreg spu mvoll)) 0))
         (mvolr (if unmute (spu-volume-level (devreg spu mvolr)) 0))
         (irqa-blk (logand (* 8 (devreg spu irqa)) #x7FFF0))
         (cap-irq (and (spu-irq-armed-p) (/= (logand (devreg spu ram-ctrl) #xC) 0) (< irqa-blk #x1000)))
         (base (logand (* 8 (devreg spu esa)) #x7FFFE))
         (size (- #x80000 base))
         ;; hoist reverb volumes once for the batch
         (vlin (rv vlin)) (vrin (rv vrin)) (vwall (rv vwall)) (viir (rv viir))
         (vcomb1 (rv vcomb1)) (vcomb2 (rv vcomb2)) (vcomb3 (rv vcomb3)) (vcomb4 (rv vcomb4))
         (vapf1 (rv vapf1)) (vapf2 (rv vapf2)) (vlout (rv vlout)) (vrout (rv vrout))
         ;; hoist reverb offsets reduced mod SIZE once (eliminates 300+ divisions per batch)
         (m-mlsame (mod (rv mlsame) size)) (m-mlsame2 (mod (- (rv mlsame) 2) size)) (m-dlsame (mod (rv dlsame) size))
         (m-mrsame (mod (rv mrsame) size)) (m-mrsame2 (mod (- (rv mrsame) 2) size)) (m-drsame (mod (rv drsame) size))
         (m-mldiff (mod (rv mldiff) size)) (m-mldiff2 (mod (- (rv mldiff) 2) size)) (m-drdiff (mod (rv drdiff) size))
         (m-mrdiff (mod (rv mrdiff) size)) (m-mrdiff2 (mod (- (rv mrdiff) 2) size)) (m-dldiff (mod (rv dldiff) size))
         (m-mlc1 (mod (rv mlcomb1) size)) (m-mlc2 (mod (rv mlcomb2) size))
         (m-mlc3 (mod (rv mlcomb3) size)) (m-mlc4 (mod (rv mlcomb4) size))
         (m-mrc1 (mod (rv mrcomb1) size)) (m-mrc2 (mod (rv mrcomb2) size))
         (m-mrc3 (mod (rv mrcomb3) size)) (m-mrc4 (mod (rv mrcomb4) size))
         (m-mlapf1 (mod (rv mlapf1) size)) (m-mlapf1d (mod (- (rv mlapf1) (rv dapf1)) size))
         (m-mrapf1 (mod (rv mrapf1) size)) (m-mrapf1d (mod (- (rv mrapf1) (rv dapf1)) size))
         (m-mlapf2 (mod (rv mlapf2) size)) (m-mlapf2d (mod (- (rv mlapf2) (rv dapf2)) size))
         (m-mrapf2 (mod (rv mrapf2) size)) (m-mrapf2d (mod (- (rv mrapf2) (rv dapf2)) size))
         (rd *cd-rd*)
         (wr *cd-wr*)
         (cap *spu-capture*)
         (rv-cur *rv-cur*)
         (rv-ph *rv-phase*)
         (rv-il *rv-inl*)
         (rv-ir *rv-inr*)
         (rv-ol *rv-outl*)
         (rv-or *rv-outr*)
         (ram *spu-ram*)
         (dry-l *spu-b-dry-l*)
         (dry-r *spu-b-dry-r*)
         (wet-l *spu-b-wet-l*)
         (wet-r *spu-b-wet-r*)
         (cap1 *spu-b-cap1*)
         (cap3 *spu-b-cap3*)
         (cdl *cd-ring-l*)
         (cdr *cd-ring-r*))
    (declare (type s32 avoll avolr mvoll mvolr rv-il rv-ir rv-ol rv-or
                       vlin vrin vwall viir vcomb1 vcomb2 vcomb3 vcomb4 vapf1 vapf2 vlout vrout)
             (type u32 irqa-blk base size rd wr cap rv-cur rv-ph
                       m-mlsame m-mlsame2 m-dlsame m-mrsame m-mrsame2 m-drsame
                       m-mldiff m-mldiff2 m-drdiff m-mrdiff m-mrdiff2 m-dldiff
                       m-mlc1 m-mlc2 m-mlc3 m-mlc4 m-mrc1 m-mrc2 m-mrc3 m-mrc4
                       m-mlapf1 m-mlapf1d m-mrapf1 m-mrapf1d m-mlapf2 m-mlapf2d m-mrapf2 m-mrapf2d))
    (when (= *spu-out* 0)
      (setq *spu-out* (if (and (= *audio-on* 1) (= (aout-start 44100) 1)) 1 2))
      (when (= *spu-out* 1) (aud-rs-set *spu-rs* 44100 (aout-rate) (aout-rule 0))))
    (macrolet ((rv-rd (rel off-m)
                 `(let* ((idx (+ ,rel ,off-m))
                         (a (+ base (if (>= idx size) (- idx size) idx))))
                    (declare (type u32 idx a))
                    (sext 16 (logior (aref ram a) (ash (aref ram (+ a 1)) 8)))))
               (rv-wr (rel off-m val)
                 `(let* ((idx (+ ,rel ,off-m))
                         (a (+ base (if (>= idx size) (- idx size) idx)))
                         (x (clamp16 ,val)))
                    (declare (type u32 idx a) (type s32 x))
                    (setf (aref ram a) (logand x #xFF)
                          (aref ram (+ a 1)) (logand (ash x -8) #xFF))))
               (q15 (a v) `(ash (* ,a ,v) -15)))
      (let ((out-on (= *spu-out* 1)))
        (dotimes (k spu-batch)
          (let ((cl 0) (cr 0) (dl (aref dry-l k)) (dr (aref dry-r k))
                (wl (aref wet-l k)) (wr-s (aref wet-r k))
                (a (* 2 cap)) (c1 (aref cap1 k)) (c3 (aref cap3 k)))
            (declare (type s32 cl cr dl dr wl wr-s c1 c3) (type u32 a))
            (when (/= rd wr)
              (setq cl (aref cdl rd) cr (aref cdr rd) rd (wrap 14 (+ rd 1))))
            (setf (aref ram a) (logand cl #xFF) (aref ram (+ a 1)) (logand (ash cl -8) #xFF)
                  (aref ram (+ #x400 a)) (logand cr #xFF) (aref ram (+ #x401 a)) (logand (ash cr -8) #xFF)
                  (aref ram (+ #x800 a)) (logand c1 #xFF) (aref ram (+ #x801 a)) (logand (ash c1 -8) #xFF)
                  (aref ram (+ #xC00 a)) (logand c3 #xFF) (aref ram (+ #xC01 a)) (logand (ash c3 -8) #xFF))
            (when cap-irq
              (spu-irq-check a)
              (spu-irq-check (+ #x400 a))
              (spu-irq-check (+ #x800 a))
              (spu-irq-check (+ #xC00 a)))
            (setq cap (logand (+ cap 1) #x1FF))
            (when cd-on
              (let ((ql (ash (* cl avoll) -15)) (qr (ash (* cr avolr) -15)))
                (declare (type s32 ql qr))
                (setq dl (+ dl ql) dr (+ dr qr))
                (when cd-rev (setq wl (+ wl ql) wr-s (+ wr-s qr)))))
            (setq rv-il (+ rv-il (clamp16 wl))
                  rv-ir (+ rv-ir (clamp16 wr-s))
                  rv-ph (+ rv-ph 1))
            (when (>= rv-ph 2)
              (setq rv-ph 0)
              (let* ((rel (if (and (>= rv-cur base) (< rv-cur #x80000))
                              (- rv-cur base)
                              (mod (- rv-cur base) size)))
                     (inl (q15 (ash rv-il -1) vlin))
                     (inr (q15 (ash rv-ir -1) vrin)))
                (declare (type u32 rel) (type s32 inl inr))
                (let ((p (rv-rd rel m-mlsame2)))
                  (declare (type s32 p))
                  (rv-wr rel m-mlsame (+ (q15 (- (+ inl (q15 (rv-rd rel m-dlsame) vwall)) p) viir) p)))
                (let ((p (rv-rd rel m-mrsame2)))
                  (declare (type s32 p))
                  (rv-wr rel m-mrsame (+ (q15 (- (+ inr (q15 (rv-rd rel m-drsame) vwall)) p) viir) p)))
                (let ((p (rv-rd rel m-mldiff2)))
                  (declare (type s32 p))
                  (rv-wr rel m-mldiff (+ (q15 (- (+ inl (q15 (rv-rd rel m-drdiff) vwall)) p) viir) p)))
                (let ((p (rv-rd rel m-mrdiff2)))
                  (declare (type s32 p))
                  (rv-wr rel m-mrdiff (+ (q15 (- (+ inr (q15 (rv-rd rel m-dldiff) vwall)) p) viir) p)))
                (let ((lo (+ (q15 vcomb1 (rv-rd rel m-mlc1)) (q15 vcomb2 (rv-rd rel m-mlc2))
                             (q15 vcomb3 (rv-rd rel m-mlc3)) (q15 vcomb4 (rv-rd rel m-mlc4))))
                      (ro (+ (q15 vcomb1 (rv-rd rel m-mrc1)) (q15 vcomb2 (rv-rd rel m-mrc2))
                             (q15 vcomb3 (rv-rd rel m-mrc3)) (q15 vcomb4 (rv-rd rel m-mrc4)))))
                  (declare (type s32 lo ro))
                  (setq lo (- lo (q15 vapf1 (rv-rd rel m-mlapf1d))))
                  (rv-wr rel m-mlapf1 lo)
                  (setq lo (+ (q15 lo vapf1) (rv-rd rel m-mlapf1d)))
                  (setq ro (- ro (q15 vapf1 (rv-rd rel m-mrapf1d))))
                  (rv-wr rel m-mrapf1 ro)
                  (setq ro (+ (q15 ro vapf1) (rv-rd rel m-mrapf1d)))
                  (setq lo (- lo (q15 vapf2 (rv-rd rel m-mlapf2d))))
                  (rv-wr rel m-mlapf2 lo)
                  (setq lo (+ (q15 lo vapf2) (rv-rd rel m-mlapf2d)))
                  (setq ro (- ro (q15 vapf2 (rv-rd rel m-mrapf2d))))
                  (rv-wr rel m-mrapf2 ro)
                  (setq ro (+ (q15 ro vapf2) (rv-rd rel m-mrapf2d)))
                  (setq rv-ol (q15 (clamp16 lo) vlout)
                        rv-or (q15 (clamp16 ro) vrout)))
                (setq rv-cur (max base (logand (+ rv-cur 2) #x7FFFE))))
              (setq rv-il 0 rv-ir 0))
            (setq dl (+ dl rv-ol) dr (+ dr rv-or))
            (when out-on
              (spu-out-frame
               (if unmute (clamp16 (ash (* (clamp16 dl) mvoll) -15)) 0)
               (if unmute (clamp16 (ash (* (clamp16 dr) mvolr) -15)) 0)))))))
    (setq *cd-rd* rd *spu-capture* cap *rv-cur* rv-cur
          *rv-phase* rv-ph *rv-inl* rv-il *rv-inr* rv-ir *rv-outl* rv-ol *rv-outr* rv-or))
  nil)

(defun spu-batch-run ()
  "one 32-sample batch with hoisted state and voice-outer mixing; bit-exact with 32 calls to SPU-SAMPLE"
  (let ((attr (devreg spu attr)))
    (declare (type u16 attr))
    (unless (spu-batch-safe-p attr)
      (dotimes (k spu-batch) (spu-sample))
      (return-from spu-batch-run nil))
    (let* ((b *spu-voices*)
           (pmon (logior (devreg spu pmon 0) (ash (devreg spu pmon 1) 16)))
           (non (logior (devreg spu non 0) (ash (devreg spu non 1) 16)))
           (eon (logior (devreg spu eon 0) (ash (devreg spu eon 1) 16)))
           (nshift (bit-field attr 10 4))
           (nstep (+ 4 (bit-field attr 8 2)))
           (noise-b *spu-b-noise*)
           (dry-l *spu-b-dry-l*)
           (dry-r *spu-b-dry-r*)
           (wet-l *spu-b-wet-l*)
           (wet-r *spu-b-wet-r*))
      (declare (type u32 pmon non eon nshift nstep))
      (let ((nt (- (sext 32 (spuv-noise-timer b)) (* spu-batch nstep))))
        (declare (type s32 nt))
        (if (>= nt 0)
            (progn
              (setf (spuv-noise-timer b) (wrap 32 nt))
              (when (/= non 0)
                (let ((nv (spuv-noise b)))
                  (declare (type s32 nv))
                  (dotimes (k spu-batch) (setf (aref noise-b k) nv)))))
            (dotimes (k spu-batch)
              (spuv-noise-step b nshift nstep)
              (setf (aref noise-b k) (spuv-noise b)))))
      (dotimes (k spu-batch)
        (setf (aref dry-l k) 0 (aref dry-r k) 0
              (aref wet-l k) 0 (aref wet-r k) 0))
      (dotimes (v 24)
        (spu-batch-voice b v pmon non eon))
      (if (logbitp 7 attr)
          (spu-batch-finish-rev attr)
          (spu-batch-finish-norev attr))))
  nil)

(defun spu-ensure-out ()
  "open host audio output once on the main thread before pushing SPU batches to a worker"
  (when (= *spu-out* 0)
    (setq *spu-out* (if (and (= *audio-on* 1) (= (aout-start 44100) 1)) 1 2))
    (when (= *spu-out* 1) (aud-rs-set *spu-rs* 44100 (aout-rate) (aout-rule 0))))
  nil)

(defun ps1-spu-step (batches)
  "PS1-SPU :STREAM unit item body: synthesize BATCHES 32-sample batches on the unit's thread"
  (declare (type u64 batches))
  (let ((n (wrap 32 batches)))
    (declare (type u32 n))
    (if (spu-idle-p)
        (dotimes (k n) (spu-idle-batch))
        (dotimes (k n) (spu-batch-run))))
  nil)

(defun spu-event ()
  "the samples due"
  (with-time-bucket-void (:audio)
    (when (<= *spu-next* *now*)
      (let* ((step (* spu-cycles spu-batch))
             (batches (+ (floor (- *now* *spu-next*) step) 1)))
        (declare (type u64 step batches))
        (setq *spu-next* (+ *spu-next* (* batches step)))
        (spu-ensure-out)
        (if (and (ps1-spu-threaded-p) (not (spu-irq-armed-p)))
            (ps1-spu-stage batches)
            (progn
              (ps1-spu-sync)
              (ps1-spu-step batches)))))
    (spu-schedule)))

;;; ---- what the registers do ------------------------------------------------------------------

(defun spu-key-on (bits)
  (declare (type u32 bits))
  (dotimes (v 24)
    (when (logbitp v bits)
      (spuv-key-on *spu-voices* v (logand (* 8 (devreg spu ssa v)) #x7FFF8))
      (v-decode v)))
  nil)

(defun spu-key-off (bits)
  (declare (type u32 bits))
  (dotimes (v 24)
    (when (logbitp v bits) (spuv-key-off *spu-voices* v)))
  nil)

(defun spu-ram-write (h)
  "a halfword to SPU RAM at the transfer address"
  (declare (type u16 h))
  (let ((a *spu-tsa*))
    (setf (aref *spu-ram* a) (logand h #xFF) (aref *spu-ram* (logior a 1)) (ash h -8))
    (spu-irq-check a)
    (setq *spu-tsa* (logand (+ a 2) #x7FFFE)))
  nil)

(defun spu-ram-read ()
  (let* ((a *spu-tsa*) (h (logior (aref *spu-ram* a) (ash (aref *spu-ram* (logior a 1)) 8))))
    (spu-irq-check a)
    (setq *spu-tsa* (logand (+ a 2) #x7FFFE))
    h))

(defun spu-dma-write (w)
  (declare (type u32 w))
  (when (<= *spu-next* *now*) (spu-event))
  (ps1-spu-sync)
  (spu-ram-write (logand w #xFFFF))
  (spu-ram-write (ash w -16)))

(defun spu-dma-read ()
  (when (<= *spu-next* *now*) (spu-event))
  (ps1-spu-sync)
  (logior (spu-ram-read) (ash (spu-ram-read) 16)))

(defun spu-dma-irq-range (tsa words)
  "check SPU IRQ9 once for WORDS 32-bit words (2*WORDS halfwords) accessed starting at byte address TSA"
  (declare (type u32 tsa words))
  (when (and (> words 0) (spu-irq-armed-p))
    (let ((irqa (logand (* 8 (devreg spu irqa)) #x7FFF0)))
      (declare (type u32 irqa))
      (when (if (>= words #x20000)
                t
                (let ((end (+ tsa (ash words 2))))
                  (declare (type u32 end))
                  (if (<= end #x80000)
                      (and (< tsa (+ irqa 16)) (> end irqa))
                      (or (< tsa (+ irqa 16)) (> (- end #x80000) irqa)))))
        (setq *spu-stat-irq* 1)
        (irq-raise +irq-spu+))))
  nil)

(defun spu-dma-write-block (addr step words contig)
  "bulk DMA4 RAM->SPU transfer of WORDS 32-bit words with hoisted SPU RAM/TSA and O(1) IRQ9 check"
  (declare (type u32 addr words) (type s32 step) (type u8 contig))
  (when (= words 0) (return-from spu-dma-write-block nil))
  (when (<= *spu-next* *now*) (spu-event))
  (ps1-spu-sync)
  (let ((ram *spu-ram*)
        (tsa *spu-tsa*))
    (declare (type u32 tsa))
    (spu-dma-irq-range tsa words)
    (if (and (= contig 1) (= step 4) (< words #x20000) (<= (+ tsa (ash words 2)) #x80000))
        (let ((p (logand addr #x1FFFFC)))
          (declare (type u32 p))
          (dotimes (k words)
            (let ((w (ram-read32 p)))
              (declare (type u32 w))
              (setf (aref ram tsa) (logand w #xFF)
                    (aref ram (+ tsa 1)) (logand (ash w -8) #xFF)
                    (aref ram (+ tsa 2)) (logand (ash w -16) #xFF)
                    (aref ram (+ tsa 3)) (ash w -24)))
            (setq tsa (+ tsa 4) p (+ p 4))))
        (let ((p (if (= contig 1) (logand addr #x1FFFFC) addr)))
          (declare (type u32 p))
          (dotimes (k words)
            (let ((w (if (= contig 1) (ram-read32 p) (ram-read32 (logand p #x1FFFFC)))))
              (declare (type u32 w))
              (setf (aref ram tsa) (logand w #xFF)
                    (aref ram (logior tsa 1)) (logand (ash w -8) #xFF))
              (setq tsa (logand (+ tsa 2) #x7FFFE))
              (setf (aref ram tsa) (logand (ash w -16) #xFF)
                    (aref ram (logior tsa 1)) (ash w -24))
              (setq tsa (logand (+ tsa 2) #x7FFFE)))
            (setq p (if (= contig 1) (wrap 32 (+ p step)) (wrap 24 (+ p step)))))))
    (setq *spu-tsa* (logand tsa #x7FFFE)))
  nil)

(defun spu-dma-read-block (addr step words contig)
  "bulk DMA4 SPU->RAM transfer of WORDS 32-bit words with hoisted SPU RAM/TSA and O(1) IRQ9 check"
  (declare (type u32 addr words) (type s32 step) (type u8 contig))
  (when (= words 0) (return-from spu-dma-read-block nil))
  (when (<= *spu-next* *now*) (spu-event))
  (ps1-spu-sync)
  (let ((ram *spu-ram*)
        (tsa *spu-tsa*))
    (declare (type u32 tsa))
    (spu-dma-irq-range tsa words)
    (if (and (= contig 1) (= step 4) (< words #x20000) (<= (+ tsa (ash words 2)) #x80000))
        (let ((p (logand addr #x1FFFFC)))
          (declare (type u32 p))
          (dotimes (k words)
            (let ((w (logior (aref ram tsa)
                             (ash (aref ram (+ tsa 1)) 8)
                             (ash (aref ram (+ tsa 2)) 16)
                             (ash (aref ram (+ tsa 3)) 24))))
              (declare (type u32 w))
              (mem-write 32 p (bswap 32 w)))
            (setq tsa (+ tsa 4) p (+ p 4))))
        (let ((p (if (= contig 1) (logand addr #x1FFFFC) addr)))
          (declare (type u32 p))
          (dotimes (k words)
            (let ((lo (logior (aref ram tsa) (ash (aref ram (logior tsa 1)) 8)))
                  (tsa1 (logand (+ tsa 2) #x7FFFE)))
              (declare (type u32 lo tsa1))
              (let ((w (logior lo (ash (logior (aref ram tsa1) (ash (aref ram (logior tsa1 1)) 8)) 16))))
                (declare (type u32 w))
                (if (= contig 1)
                    (mem-write 32 p (bswap 32 w))
                    (ram-write32 (logand p #x1FFFFC) w)))
              (setq tsa (logand (+ tsa1 2) #x7FFFE)))
            (setq p (if (= contig 1) (wrap 32 (+ p step)) (wrap 24 (+ p step)))))))
    (setq *spu-tsa* (logand tsa #x7FFFE)))
  nil)

;;; ---- CD audio ------------------------------------------------------------------------------

(defun cd-atv (l r side)
  "the CD's volume matrix (ATV0-ATV3, 80h = 1): left (SIDE 0) or right output from L R"
  (declare (type s32 l r) (type u8 side))
  (if (= side 0)
      (ash (+ (* l *cd-atv0*) (* r *cd-atv3*)) -7)
      (ash (+ (* r *cd-atv2*) (* l *cd-atv1*)) -7)))

(defun cdda-sector (ea)
  "a CD-DA sector (588 stereo samples, little-endian) to the CD audio input"
  (declare (type u32 ea))
  (with-time-bucket-void (:audio)
    (when (<= *spu-next* *now*) (spu-event))
    (ps1-spu-sync)
    (dotimes (i 588)
      (let ((l (sext 16 (logior (mem-read 8 (+ ea (* 4 i))) (ash (mem-read 8 (+ ea (* 4 i) 1)) 8))))
            (r (sext 16 (logior (mem-read 8 (+ ea (* 4 i) 2)) (ash (mem-read 8 (+ ea (* 4 i) 3)) 8)))))
        (cd-ring-push (cd-atv l r 0) (cd-atv l r 1)))))
  nil)

;; XA-ADPCM ([PSXSPX] "CDROM XA Audio ADPCM Compression" in "CDROM
;; Format"): a Form 2 sector of 18 groups of 128 bytes (16 header bytes,
;; 112 of data), each 8 sound units of 28 4-bit samples (or 4 of 8-bit),
;; mono or stereo, at 37800 or 18900 Hz (coding info, subheader byte 3);
;; decode_28_nibbles with the four XA filters, "13..15 = Reserved/Same as
;; 9". To 44.1 kHz by the "25-point Zigzag Interpolation": the samples into
;; a ring of 32, every six of them seven outputs through Table1..Table7;
;; 18900 Hz samples go in twice (approximate: the hardware's zigzag differs
;; at that rate, "spread across about fifty 44100Hz samples").
(declaim (type (simple-array (signed-byte 32) (4)) *xa-prev*)
         (type (simple-array (signed-byte 16) (4032)) *xa-l* *xa-r*)
         (type (simple-array (signed-byte 32) (64)) *xa-ring*)
         (type (simple-array (signed-byte 32) (203)) *zigzag*)
         (type u32 *xa-p* *xa-six*))
(defparameter *xa-prev* (make-array 4 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *xa-l* (make-array 4032 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *xa-r* (make-array 4032 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *xa-ring* (make-array 64 :element-type '(signed-byte 32) :initial-element 0))  ; left 0-31, right 32-63
(defparameter *xa-p* 0)
(defparameter *xa-six* 6)
;; Table1..Table7 of [PSXSPX], 29 factors each (index 1-29)
(defparameter *zigzag*
  (make-array 203 :element-type '(signed-byte 32) :initial-contents '(
   0 0 0 0 0 -2 10 -34 65 -84 52 9 -266 1024 -2680 9036 26516 -6016 3021 -1571 848 -365 107 10 -16 17 -8 3 -1
   0 0 0 -2 0 3 -19 60 -75 162 -227 306 -67 -615 3229 29883 -4532 2488 -1471 882 -424 166 -27 5 6 -8 3 -1 0
   0 0 -1 3 -2 -5 31 -74 179 -402 689 -926 1272 -1446 31033 -1446 1272 -926 689 -402 179 -74 31 -5 -2 3 -1 0 0
   0 -1 3 -8 6 5 -27 166 -424 882 -1471 2488 -4532 29883 3229 -615 -67 306 -227 162 -75 60 -19 3 0 -2 0 0 0
   -1 3 -8 17 -16 10 107 -365 848 -1571 3021 -6016 26516 9036 -2680 1024 -266 9 52 -84 65 -34 10 -1 0 1 0 0 0
   2 -8 16 -35 43 26 -235 635 -1352 2810 -5882 21472 15367 -4681 2062 -839 347 -68 -23 70 -35 17 -5 0 0 0 0 0 0
   -5 17 -35 70 -23 -68 347 -839 2062 -4681 15367 21472 -5882 2810 -1352 635 -235 26 43 -35 16 -8 2 0 0 0 0 0 0
  )))

(defun xa-zigzag (k ch)
  "ZigZagInterpolate(p, Table K+1) of channel CH's ring"
  (declare (type u32 k ch))
  (let ((sum 0))
    (declare (type s64 sum))
    (loop for i from 1 to 29 do
      (setq sum (+ sum (truncate (* (aref *xa-ring* (+ (* 32 ch) (logand (- *xa-p* i) 31)))
                                    (aref *zigzag* (+ (* 29 k) (- i 1))))
                                 #x8000))))
    (clamp16 sum)))

(defun xa-out37800 (l r)
  "a 37800 Hz sample pair into the rings; every sixth, seven 44.1 kHz pairs out"
  (declare (type s32 l r))
  (setf (aref *xa-ring* (logand *xa-p* 31)) l (aref *xa-ring* (+ 32 (logand *xa-p* 31))) r)
  (setq *xa-p* (wrap 32 (+ *xa-p* 1)) *xa-six* (- *xa-six* 1))
  (when (= *xa-six* 0)
    (setq *xa-six* 6)
    (dotimes (k 7)
      (let ((ol (xa-zigzag k 0)) (or2 (xa-zigzag k 1)))
        (cd-ring-push (cd-atv ol or2 0) (cd-atv ol or2 1)))))
  nil)

(defun xa-sector (ea)
  "an XA-ADPCM sector (raw, at EA) to the CD audio input"
  (declare (type u32 ea))
  (with-time-bucket-void (:audio)
    (when (<= *spu-next* *now*) (spu-event))
    (ps1-spu-sync)
    (let* ((ci (mem-read 8 (+ ea 19))) (stereo (logbitp 0 ci)) (half (logbitp 2 ci)) (bits8 (logbitp 4 ci))
           (nl 0) (nr 0))
      (declare (type u32 nl nr))
      (dotimes (g 18)
        (let ((grp (+ ea 24 (* g 128))))
          (dotimes (u (if bits8 4 8))
            (let* ((hdr (mem-read 8 (+ grp 4 u))) (ch (if stereo (logand u 1) 0))
                   (p1 (aref *xa-prev* (* 2 ch))) (p2 (aref *xa-prev* (+ 1 (* 2 ch)))))
              (declare (type s32 p1 p2))
              (with-adpcm (xa hdr (logand (ash hdr -4) 3)) (p1 p2)
                (dotimes (i 28)
                  (let ((x (if bits8
                               (adpcm-next (mem-read 8 (+ grp 16 u (* 4 i))) 8)
                               (adpcm-next (ash (mem-read 8 (+ grp 16 (ash u -1) (* 4 i))) (if (logbitp 0 u) -4 0))))))
                    (declare (type s32 x))
                    (if (and stereo (= ch 1))
                        (progn (setf (aref *xa-r* nr) x) (setq nr (+ nr 1)))
                        (progn (setf (aref *xa-l* nl) x) (setq nl (+ nl 1)))))))
              (setf (aref *xa-prev* (* 2 ch)) p1 (aref *xa-prev* (+ 1 (* 2 ch))) p2)))))
      (dotimes (i nl)
        (let ((l (aref *xa-l* i)) (r (if stereo (aref *xa-r* (min i (max 1 nr))) (aref *xa-l* i))))
          (dotimes (k (if half 2 1))
            (xa-out37800 l r))))))
  nil)

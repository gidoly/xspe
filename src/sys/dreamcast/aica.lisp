;;;; aica.lisp - Sega Dreamcast AICA sound processor (64 channels PCM/ADPCM, timers, RTC, ARM7DI, core:audio out).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.dreamcast)

;;; ---------------------------------------------------------------------------
;;; 1. State arrays & registers
;;; ---------------------------------------------------------------------------

(declaim (type (simple-array u32 (1024)) *aica-ch-regs*))
(defparameter *aica-ch-regs* (make-array 1024 :element-type 'u32 :initial-element 0))

(declaim (type (simple-array u8 (64)) *aica-ch-active*))
(defparameter *aica-ch-active* (make-array 64 :element-type 'u8 :initial-element 0))

(declaim (type (simple-array u32 (64)) *aica-ch-step*))
(defparameter *aica-ch-step* (make-array 64 :element-type 'u32 :initial-element #x10000))

(declaim (type (simple-array u32 (64)) *aica-ch-phase*))
(defparameter *aica-ch-phase* (make-array 64 :element-type 'u32 :initial-element 0))

(declaim (type (simple-array s32 (64)) *aica-adpcm-last*))
(defparameter *aica-adpcm-last* (make-array 64 :element-type 's32 :initial-element 0))

(declaim (type (simple-array s32 (64)) *aica-adpcm-step*))
(defparameter *aica-adpcm-step* (make-array 64 :element-type 's32 :initial-element 127))

(declaim (type (simple-array u32 (64)) *aica-adpcm-pos*))
(defparameter *aica-adpcm-pos* (make-array 64 :element-type 'u32 :initial-element 0))

;;; ADPCM tables
(declaim (type (simple-array s32 (8)) *adpcm-qs* *adpcm-scale*))
(defparameter *adpcm-qs* (make-array 8 :element-type 's32 :initial-contents '(#x0E6 #x0E6 #x0E6 #x0E6 #x133 #x199 #x200 #x266)))
(defparameter *adpcm-scale* (make-array 8 :element-type 's32 :initial-contents '(1 3 5 7 9 11 13 15)))

;;; Common registers
(declaim (type u32 *aica-mvol*))
(defparameter *aica-mvol* 15)

(declaim (type u32 *aica-scieb*))
(defparameter *aica-scieb* 0)

(declaim (type u32 *aica-scipd*))
(defparameter *aica-scipd* 0)

(declaim (type u32 *aica-mcieb*))
(defparameter *aica-mcieb* 0)

(declaim (type u32 *aica-mcipd*))
(defparameter *aica-mcipd* 0)

(declaim (type u32 *aica-arm-rst*))
(defparameter *aica-arm-rst* 1)

(declaim (type u32 *aica-rtc-hi*))
(defparameter *aica-rtc-hi* #x5000)

(declaim (type u32 *aica-rtc-lo*))
(defparameter *aica-rtc-lo* 0)

(declaim (type u32 *aica-rtc-en*))
(defparameter *aica-rtc-en* 0)

(declaim (type u32 *aica-tima*))
(defparameter *aica-tima* 0)

(declaim (type u32 *aica-timb*))
(defparameter *aica-timb* 0)

(declaim (type u32 *aica-timc*))
(defparameter *aica-timc* 0)

;;; Audio resampler output state
(defvar *aica-rs* (make-aud-rs))
(declaim (type u8 *audio-on* *aica-out*))
(defparameter *audio-on* 1)
(defparameter *aica-out* 0)

;;; ---------------------------------------------------------------------------
;;; 2. Functions
;;; ---------------------------------------------------------------------------

(defun aica-update-irqs ()
  "Update ARM7DI FIQ line and Holly SPU interrupt based on SCIEB/SCIPD and MCIEB/MCIPD."
  (if (/= (logand *aica-scieb* *aica-scipd*) 0)
      (setf (isa.a32::arm-fiq-line *aica-cpu*) 1)
      (setf (isa.a32::arm-fiq-line *aica-cpu*) 0))
  (if (/= (logand *aica-mcieb* *aica-mcipd*) 0)
      (holly-raise-ext +ist-ext-spu+)
      (holly-clear-ext +ist-ext-spu+))
  nil)

(defun aica-arm-reset ()
  "Reset ARM7DI CPU registers to power-on state."
  (dotimes (i 16)
    (setf (aref (isa.a32::arm-r *aica-cpu*) i) 0))
  (dotimes (i 22)
    (setf (aref (isa.a32::arm-bank *aica-cpu*) i) 0))
  (dotimes (i 6)
    (setf (aref (isa.a32::arm-spsr *aica-cpu*) i) 0))
  (isa.a32::arm-reset *aica-cpu*)
  (setf (isa.a32::arm-pc *aica-cpu*) 0
        (isa.a32::arm-npc *aica-cpu*) 0)
  nil)

(defun aica-reset ()
  "Full AICA reset: clear all state, reset ARM7DI, schedule first sample event."
  ;; Clear channel arrays
  (dotimes (i 1024)
    (setf (aref *aica-ch-regs* i) 0))
  (dotimes (i 64)
    (setf (aref *aica-ch-active* i) 0)
    (setf (aref *aica-ch-step* i) #x10000)
    (setf (aref *aica-ch-phase* i) 0)
    (setf (aref *aica-adpcm-last* i) 0)
    (setf (aref *aica-adpcm-step* i) 127)
    (setf (aref *aica-adpcm-pos* i) 0))
  ;; Clear common registers
  (setf *aica-mvol* 15)
  (setf *aica-arm-rst* 1)
  (setf *aica-armed* 0)
  (setf *aica-scieb* 0)
  (setf *aica-scipd* 0)
  (setf *aica-mcieb* 0)
  (setf *aica-mcipd* 0)
  (setf *aica-rtc-hi* #x5000)
  (setf *aica-rtc-lo* 0)
  (setf *aica-rtc-en* 0)
  (setf *aica-tima* 0)
  (setf *aica-timb* 0)
  (setf *aica-timc* 0)
  ;; Audio state
  (setf *aica-samples* 0)
  (setf *aica-last-l* 0)
  (setf *aica-last-r* 0)
  (setf *aica-out* 0)
  ;; Reset ARM and schedule
  (aica-arm-reset)
  (sched-in +ev-aica+ +aica-sample-cycles+)
  nil)

(defun aica-step-compute (pitch-reg)
  "Compute the 16.16 fixed-point phase step from a pitch register value."
  (declare (type u32 pitch-reg))
  (let* ((o (ldb (byte 4 11) pitch-reg))
         (oct (if (>= o 8) (- o 16) o))
         (fns (ldb (byte 10 0) pitch-reg))
         (base (+ #x10000 (ash fns 6))))
    (let ((step (if (>= oct 0)
                    (wrap 32 (ash base oct))
                    (ash base (- oct)))))
      (if (< step 1) 1 step))))

(defun aica-keyon-exec ()
  "Process key-on/key-off for all 64 channels based on reg0 bit 14."
  (dotimes (ch 64)
    (let* ((w0 (aref *aica-ch-regs* (ash ch 4)))
           (kyonb (ldb (byte 1 14) w0)))
      (if (= kyonb 1)
          (progn
            (setf (aref *aica-ch-active* ch) 1)
            (setf (aref *aica-ch-phase* ch) 0)
            (setf (aref *aica-adpcm-last* ch) 0)
            (setf (aref *aica-adpcm-step* ch) 127)
            (setf (aref *aica-adpcm-pos* ch) 0))
          (setf (aref *aica-ch-active* ch) 0))))
  nil)

(defun aica-decode-sample (ch)
  "Decode one sample from channel CH. Returns s32 PCM value."
  (declare (type u32 ch))
  (let* ((base (ash ch 4))
         (w0 (aref *aica-ch-regs* base))
         (w1 (aref *aica-ch-regs* (+ base 1)))
         (sa (logand (logior (ash (logand w0 #x7F) 16)
                             (logand w1 #xFFFF))
                     #x001FFFFF))
         (pcms (ldb (byte 2 7) w0))
         (lpctl (ldb (byte 1 9) w0))
         (lsa (logand (aref *aica-ch-regs* (+ base 2)) #xFFFF))
         (lea (logand (aref *aica-ch-regs* (+ base 3)) #xFFFF))
         (phase (aref *aica-ch-phase* ch))
         (sidx (ash phase -16)))
    ;; End-of-loop check and sample decode
    (let ((sample 0))
      (declare (type s32 sample))
      (when (and (> lea 0) (>= sidx lea))
        (if (= lpctl 1)
            (progn (setq sidx lsa) (setq phase (ash lsa 16)))
            (progn (setf (aref *aica-ch-active* ch) 0) (setq sa 0))))
      (when (/= (aref *aica-ch-active* ch) 0)
        (setq sample
              (cond
                ((= pcms 0)
                 (let* ((addr (+ sa (* 2 sidx)))
                        (v (mem-read 16 (+ +aica-ram+ (logand addr #x001FFFFE)) :le)))
                   (declare (type u32 addr) (type u16 v))
                   (if (>= v #x8000) (- (the s32 v) #x10000) (the s32 v))))
                ((= pcms 1)
                 (let* ((addr (+ sa sidx))
                        (v (mem-read 8 (+ +aica-ram+ (logand addr #x001FFFFF)))))
                   (declare (type u32 addr) (type u8 v))
                   (ash (if (>= v 128) (- (the s32 v) 256) (the s32 v)) 8)))
                (t
                 (let ((pos (aref *aica-adpcm-pos* ch))
                       (last (aref *aica-adpcm-last* ch))
                       (step (aref *aica-adpcm-step* ch)))
                   (declare (type u32 pos) (type s32 last step))
                   (loop
                     (when (> pos sidx) (return last))
                     (let* ((byte-addr (+ sa (ash pos -1)))
                            (b (mem-read 8 (+ +aica-ram+ (logand byte-addr #x001FFFFF))))
                            (nibble (if (= (logand pos 1) 1) (logand b #xF) (ash b -4)))
                            (scale-val (aref *adpcm-scale* (logand nibble 7)))
                            (qs-val (aref *adpcm-qs* (logand nibble 7)))
                            (delta (floor (* step scale-val) 8))
                            (new-last (if (>= nibble 8) (- last delta) (+ last delta)))
                            (clamped (min 32767 (max -32768 new-last)))
                            (new-step (min 24576 (max 127 (ash (* step qs-val) -8)))))
                       (declare (type u32 byte-addr) (type u8 b nibble)
                                (type s32 scale-val qs-val delta new-last clamped new-step))
                       (setq last clamped step new-step pos (+ pos 1))))
                   (setf (aref *aica-adpcm-pos* ch) pos
                         (aref *aica-adpcm-last* ch) last
                         (aref *aica-adpcm-step* ch) step)
                   last))))
        (setf (aref *aica-ch-phase* ch) (wrap 32 (+ phase (aref *aica-ch-step* ch)))))
      sample)))

(defun aica-sample-event ()
  "Main AICA sample event: run ARM7DI, mix channels, output audio."
  ;; Step ARM7DI if not in reset
  (if (= *aica-arm-rst* 0)
      (dotimes (k 64)
        (isa.a32::arm-step *aica-cpu*)))
  ;; Mix active channels
  (let ((suml 0) (sumr 0))
    (dotimes (ch 64)
      (if (/= (aref *aica-ch-active* ch) 0)
          (let* ((sample (aica-decode-sample ch))
                 (reg9 (aref *aica-ch-regs* (+ (ash ch 4) 9)))
                 (disdl (ldb (byte 4 8) reg9))
                 (dipan (ldb (byte 5 0) reg9))
                 (vol (logand *aica-mvol* 15)))
            (if (/= disdl 0)
                (let ((l-gain (ash (* vol sample) -4))
                      (r-gain (ash (* vol sample) -4)))
                  ;; Simple stereo: DISDL controls left, DIPAN bit 0 controls right
                  (setf suml (+ suml l-gain))
                  (setf sumr (+ sumr r-gain)))))))
    ;; Clamp to s16 range
    (setf suml (min 32767 (max -32768 suml)))
    (setf sumr (min 32767 (max -32768 sumr)))
    (setf *aica-last-l* suml)
    (setf *aica-last-r* sumr)
    (incf *aica-samples*))
  ;; Output to core:audio
  (when (= *aica-out* 0)
    (setq *aica-out* (if (and (= *audio-on* 1) (= (aout-start 44100) 1)) 1 2))
    (when (= *aica-out* 1) (aud-rs-set *aica-rs* 44100 (aout-rate) (aout-rule 0))))
  (when (= *aica-out* 1)
    (aud-rs-feed (*aica-rs* *aica-last-l* *aica-last-r* ol or)
      (aout-frame ol or)))
  ;; Schedule next sample event
  (sched-in +ev-aica+ +aica-sample-cycles+)
  nil)

(defun aica-read32 (pa)
  "Read a 32-bit AICA or RTC register at physical address PA."
  (declare (type u32 pa))
  (if (>= pa #x00710000)
      (case (logand pa #xF)
        (#x0 *aica-rtc-hi*)
        (#x4 *aica-rtc-lo*)
        (#x8 *aica-rtc-en*)
        (t 0))
      (let ((off (logand pa #x7FFF)))
        (declare (type u32 off))
        (cond
          ((< off #x2000)
           (let ((ch (ash off -7))
                 (reg-idx (logand (ash off -2) #xF)))
             (declare (type u32 ch reg-idx))
             (aref *aica-ch-regs* (+ (ash ch 4) reg-idx))))
          ((= off #x2800) *aica-mvol*)
          ((= off #x2890) *aica-tima*)
          ((= off #x2894) *aica-timb*)
          ((= off #x2898) *aica-timc*)
          ((= off #x289C) *aica-scieb*)
          ((= off #x28A0) *aica-scipd*)
          ((= off #x28B4) *aica-mcieb*)
          ((= off #x28B8) *aica-mcipd*)
          ((= off #x2C00) *aica-arm-rst*)
          (t 0)))))

(defun aica-write32 (pa v)
  "Write a 32-bit value V to AICA or RTC register at physical address PA."
  (declare (type u32 pa v))
  (if (>= pa #x00710000)
      (case (logand pa #xF)
        (#x0 (when (= *aica-rtc-en* 1) (setq *aica-rtc-hi* v)))
        (#x4 (when (= *aica-rtc-en* 1) (setq *aica-rtc-lo* v)))
        (#x8 (setq *aica-rtc-en* (logand v 1)))
        (t nil))
      (let ((off (logand pa #x7FFF)))
        (declare (type u32 off))
        (cond
          ((< off #x2000)
           (let ((ch (ash off -7))
                 (reg-idx (logand (ash off -2) #xF)))
             (declare (type u32 ch reg-idx))
             (setf (aref *aica-ch-regs* (+ (ash ch 4) reg-idx)) v)
             (when (and (= reg-idx 0) (= (ldb (byte 1 15) v) 1))
               (aica-keyon-exec))
             (when (= reg-idx 6)
               (setf (aref *aica-ch-step* ch) (aica-step-compute v)))))
          ((= off #x2800) (setq *aica-mvol* (logand v 15)))
          ((= off #x2890) (setq *aica-tima* v))
          ((= off #x2894) (setq *aica-timb* v))
          ((= off #x2898) (setq *aica-timc* v))
          ((= off #x289C) (setq *aica-scieb* (logand v #x7FF)) (aica-update-irqs))
          ((= off #x28A0) (setq *aica-scipd* (logior *aica-scipd* (ash 1 5))) (aica-update-irqs))
          ((= off #x28A4) (setq *aica-scipd* (logandc2 *aica-scipd* v)) (aica-update-irqs))
          ((= off #x28B4) (setq *aica-mcieb* (logand v #x7FF)) (aica-update-irqs))
          ((= off #x28B8) (setq *aica-mcipd* (logior *aica-mcipd* (ash 1 5))) (aica-update-irqs))
          ((= off #x28BC) (setq *aica-mcipd* (logandc2 *aica-mcipd* v)) (aica-update-irqs))
          ((= off #x2C00)
           (let ((rst-bit (ldb (byte 1 0) v)))
             (declare (type u32 rst-bit))
             (if (= rst-bit 1)
                 (setq *aica-arm-rst* 1 *aica-armed* 0)
                 (progn
                   (when (= *aica-arm-rst* 1) (aica-arm-reset))
                   (setq *aica-arm-rst* 0 *aica-armed* 1)))))
          (t nil))))
  nil)

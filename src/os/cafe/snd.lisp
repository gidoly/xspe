;;;; snd.lisp - Cafe OS sndcore2 (AX) audio state, 96-voice mixer, callbacks and DRCVS settings [WUT].
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Declarative sndcore2 HLE state from [WUT] (include/sndcore2/core.h, device.h, drcvs.h, voice.h):
;;;;   - AXInit / AXInitWithParams / AXQuit / AXIsInit, renderer sample rate (32 kHz / 48 kHz)
;;;;   - Per-device (TV=0, DRC=1) mode, final-mix callback and per-bus aux callbacks
;;;;   - App frame / exceed callbacks and DRCVS surround configuration
;;;;   - 96-voice AX voice pool with GC/Wii/Wii U 4-bit DSP-ADPCM, PCM16be and PCM8 decoding,
;;;;     16.16 src-ratio resampling, loop/one-shot control, Q15 volume/TV stereo mix -> lib:audio-put

(in-package :os.cafe)

(defconstant +ax-result-success+ 0)
(defconstant +ax-voice-ratio-less-than-zero+ #xFFFFFFFF)
(defconstant +ax-max-voices+ 96)
(defconstant +ax-voice-stride+ 128)
(defconstant +cafe-ax-voices-base+ (+ +hle-data-base+ #x4000)) ; 96 * 128 B = 0x3000 (0x4000..0x6FFF)
(defconstant +ax-fmt-adpcm+ 0)
(defconstant +ax-fmt-pcm16+ 10)
(defconstant +ax-fmt-pcm8+ 25)
(defconstant +ax-vsync-samples+ 800) ; 48000 Hz / 60 Hz = 800 stereo frames per VSync

(declaim (type u32 *ax-inited* *ax-renderer* *ax-mixer-sel* *ax-app-frame-cb* *ax-exceed-cb*
               *ax-drcvs-mode*)
         (type (simple-array (unsigned-byte 32) (4)) *ax-dev-mode* *ax-final-cb*)
         (type (simple-array (unsigned-byte 32) (16)) *ax-aux-cb* *ax-aux-ud*)
         (type (simple-array (unsigned-byte 8) (96))
               *ax-v-used* *ax-v-state* *ax-v-fmt* *ax-v-loop* *ax-v-src-type* *ax-v-primed*
               *ax-v-adpcm-ps* *ax-v-adpcm-loop-ps*)
         (type (simple-array (unsigned-byte 32) (96))
               *ax-v-prio* *ax-v-cb* *ax-v-ud* *ax-v-data* *ax-v-loop-off* *ax-v-end-off*
               *ax-v-cur-off* *ax-v-frac* *ax-v-src-ratio* *ax-v-type*
               *ax-v-vol* *ax-v-ve-delta* *ax-v-mix-l* *ax-v-mix-r*)
         (type (simple-array (signed-byte 16) (96))
               *ax-v-sample* *ax-v-adpcm-yn1* *ax-v-adpcm-yn2* *ax-v-adpcm-loop-yn1* *ax-v-adpcm-loop-yn2*)
         (type (simple-array (signed-byte 16) (1536)) *ax-v-adpcm-coefs*))

(defparameter *ax-inited* 0)
(defparameter *ax-renderer* 1) ; 0=32kHz, 1=48kHz [WUT]
(defparameter *ax-mixer-sel* 0)
(defparameter *ax-app-frame-cb* 0)
(defparameter *ax-exceed-cb* 0)
(defparameter *ax-drcvs-mode* 1)
(defparameter *ax-dev-mode* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 1))
(defparameter *ax-final-cb* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-aux-cb* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-aux-ud* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))

;; 96-voice AX voice pool state
(defparameter *ax-v-used* (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ax-v-state* (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ax-v-fmt* (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ax-v-loop* (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ax-v-src-type* (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ax-v-primed* (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ax-v-adpcm-ps* (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ax-v-adpcm-loop-ps* (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ax-v-prio* (make-array 96 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-v-cb* (make-array 96 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-v-ud* (make-array 96 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-v-data* (make-array 96 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-v-loop-off* (make-array 96 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-v-end-off* (make-array 96 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-v-cur-off* (make-array 96 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-v-frac* (make-array 96 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-v-src-ratio* (make-array 96 :element-type '(unsigned-byte 32) :initial-element #x10000))
(defparameter *ax-v-type* (make-array 96 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-v-vol* (make-array 96 :element-type '(unsigned-byte 32) :initial-element #x8000))
(defparameter *ax-v-ve-delta* (make-array 96 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ax-v-mix-l* (make-array 96 :element-type '(unsigned-byte 32) :initial-element #x8000))
(defparameter *ax-v-mix-r* (make-array 96 :element-type '(unsigned-byte 32) :initial-element #x8000))
(defparameter *ax-v-sample* (make-array 96 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *ax-v-adpcm-yn1* (make-array 96 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *ax-v-adpcm-yn2* (make-array 96 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *ax-v-adpcm-loop-yn1* (make-array 96 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *ax-v-adpcm-loop-yn2* (make-array 96 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *ax-v-adpcm-coefs* (make-array 1536 :element-type '(signed-byte 16) :initial-element 0))

;;; ---- Big-endian 16-bit guest memory helpers -----------------------------------------------

(defun cafe-ax-read16 (ea)
  "Read unsigned big-endian 16-bit integer from guest address EA."
  (declare (type u32 ea))
  (logior (ash (cafe-hw-read8 ea) 8)
          (cafe-hw-read8 (wrap 32 (+ ea 1)))))

(defun cafe-ax-reads16 (ea)
  "Read signed big-endian 16-bit integer from guest address EA."
  (declare (type u32 ea))
  (let ((u (cafe-ax-read16 ea)))
    (declare (type u32 u))
    (if (>= u #x8000) (- (the (signed-byte 32) u) #x10000) (the (signed-byte 32) u))))

(defun cafe-ax-write16 (ea val)
  "Write big-endian 16-bit integer VAL to guest address EA."
  (declare (type u32 ea val))
  (cafe-hw-write8 ea (logand (ash val -8) #xFF))
  (cafe-hw-write8 (wrap 32 (+ ea 1)) (logand val #xFF))
  nil)

(defun cafe-ax-voice-addr (slot)
  "Guest-visible AXVoice struct pointer for voice SLOT (0..95)."
  (declare (type u32 slot))
  (wrap 32 (+ +cafe-ax-voices-base+ (* slot +ax-voice-stride+))))

(defun cafe-ax-voice-slot (voice)
  "Map guest AXVoice pointer VOICE to slot index 0..95, or +AX-MAX-VOICES+ if invalid."
  (declare (type u32 voice))
  (if (and (>= voice +cafe-ax-voices-base+)
           (< voice (wrap 32 (+ +cafe-ax-voices-base+ (* +ax-max-voices+ +ax-voice-stride+))))
           (= (logand (- voice +cafe-ax-voices-base+) (- +ax-voice-stride+ 1)) 0))
      (ash (- voice +cafe-ax-voices-base+) -7)
      +ax-max-voices+))

;;; ---- Reset and device/callback APIs -------------------------------------------------------

(defun cafe-ax-reset ()
  "Reset Cafe OS sndcore2 (AX) audio state and all 96 voice slots."
  (setq *ax-inited* 0 *ax-renderer* 1 *ax-mixer-sel* 0
        *ax-app-frame-cb* 0 *ax-exceed-cb* 0 *ax-drcvs-mode* 1)
  (dotimes (i 4)
    (setf (aref *ax-dev-mode* i) 1 (aref *ax-final-cb* i) 0))
  (dotimes (i 16)
    (setf (aref *ax-aux-cb* i) 0 (aref *ax-aux-ud* i) 0))
  (dotimes (i +ax-max-voices+)
    (setf (aref *ax-v-used* i) 0 (aref *ax-v-state* i) 0
          (aref *ax-v-fmt* i) +ax-fmt-adpcm+ (aref *ax-v-loop* i) 0
          (aref *ax-v-src-type* i) 0 (aref *ax-v-primed* i) 0
          (aref *ax-v-adpcm-ps* i) 0 (aref *ax-v-adpcm-loop-ps* i) 0
          (aref *ax-v-prio* i) 0 (aref *ax-v-cb* i) 0 (aref *ax-v-ud* i) 0
          (aref *ax-v-data* i) 0 (aref *ax-v-loop-off* i) 0
          (aref *ax-v-end-off* i) 0 (aref *ax-v-cur-off* i) 0
          (aref *ax-v-frac* i) 0 (aref *ax-v-src-ratio* i) #x10000
          (aref *ax-v-type* i) 0 (aref *ax-v-vol* i) #x8000
          (aref *ax-v-ve-delta* i) 0 (aref *ax-v-mix-l* i) #x8000
          (aref *ax-v-mix-r* i) #x8000 (aref *ax-v-sample* i) 0
          (aref *ax-v-adpcm-yn1* i) 0 (aref *ax-v-adpcm-yn2* i) 0
          (aref *ax-v-adpcm-loop-yn1* i) 0 (aref *ax-v-adpcm-loop-yn2* i) 0))
  (dotimes (i 1536)
    (setf (aref *ax-v-adpcm-coefs* i) 0))
  nil)

(defun cafe-ax-aux-slot (dev bus)
  "Flat slot index for (DEV 0..3, BUS 0..3)."
  (declare (type u32 dev bus))
  (logior (ash (logand dev 3) 2) (logand bus 3)))

(defun cafe-ax-init (params)
  "AXInit / AXInitWithParams: initialise AX renderer (default 48 kHz) [WUT]."
  (declare (type u32 params))
  (setq *ax-inited* 1
        *ax-renderer* (if (/= params 0) (cafe-hw-read32 params) 1))
  nil)

(defun cafe-ax-get-aux-cb (dev bus out-cb out-ud)
  "AXGetAuxCallback: return registered aux callback and user pointer for (DEV, BUS) [WUT]."
  (declare (type u32 dev bus out-cb out-ud))
  (let ((s (cafe-ax-aux-slot dev bus)))
    (declare (type u32 s))
    (when (/= out-cb 0) (cafe-hw-write32 out-cb (aref *ax-aux-cb* s)))
    (when (/= out-ud 0) (cafe-hw-write32 out-ud (aref *ax-aux-ud* s))))
  +ax-result-success+)

(defun cafe-ax-reg-aux-cb (dev bus cb ud)
  "AXRegisterAuxCallback: store aux callback and user pointer for (DEV, BUS) [WUT]."
  (declare (type u32 dev bus cb ud))
  (let ((s (cafe-ax-aux-slot dev bus)))
    (declare (type u32 s))
    (setf (aref *ax-aux-cb* s) cb
          (aref *ax-aux-ud* s) ud))
  +ax-result-success+)

(defun cafe-ax-get-final-cb (dev out-cb)
  "AXGetDeviceFinalMixCallback: return registered final-mix callback for DEV [WUT]."
  (declare (type u32 dev out-cb))
  (when (/= out-cb 0)
    (cafe-hw-write32 out-cb (aref *ax-final-cb* (logand dev 3))))
  +ax-result-success+)

(defun cafe-ax-reg-final-cb (dev cb)
  "AXRegisterDeviceFinalMixCallback: store final-mix callback for DEV [WUT]."
  (declare (type u32 dev cb))
  (setf (aref *ax-final-cb* (logand dev 3)) cb)
  +ax-result-success+)

(defun cafe-ax-get-dev-mode (dev out-mode)
  "AXGetDeviceMode: write current speaker mode (1 = stereo) for DEV [WUT]."
  (declare (type u32 dev out-mode))
  (when (/= out-mode 0)
    (cafe-hw-write32 out-mode (aref *ax-dev-mode* (logand dev 3))))
  +ax-result-success+)

;;; ---- Voice pool lifecycle and configuration [WUT sndcore2/voice.h] ------------------------

(defun cafe-ax-acquire-voice (prio cb ud)
  "AXAcquireVoice / AXAcquireVoiceEx: allocate a voice slot and return guest AXVoice pointer (or 0)."
  (declare (type u32 prio cb ud))
  (dotimes (i +ax-max-voices+ 0)
    (when (= (aref *ax-v-used* i) 0)
      (setf (aref *ax-v-used* i) 1
            (aref *ax-v-state* i) 0
            (aref *ax-v-prio* i) prio
            (aref *ax-v-cb* i) cb
            (aref *ax-v-ud* i) ud
            (aref *ax-v-fmt* i) +ax-fmt-adpcm+
            (aref *ax-v-loop* i) 0
            (aref *ax-v-data* i) 0
            (aref *ax-v-loop-off* i) 0
            (aref *ax-v-end-off* i) 0
            (aref *ax-v-cur-off* i) 0
            (aref *ax-v-frac* i) 0
            (aref *ax-v-src-ratio* i) #x10000
            (aref *ax-v-src-type* i) 0
            (aref *ax-v-type* i) 0
            (aref *ax-v-vol* i) #x8000
            (aref *ax-v-ve-delta* i) 0
            (aref *ax-v-mix-l* i) #x8000
            (aref *ax-v-mix-r* i) #x8000
            (aref *ax-v-primed* i) 0
            (aref *ax-v-sample* i) 0
            (aref *ax-v-adpcm-ps* i) 0
            (aref *ax-v-adpcm-yn1* i) 0
            (aref *ax-v-adpcm-yn2* i) 0
            (aref *ax-v-adpcm-loop-ps* i) 0
            (aref *ax-v-adpcm-loop-yn1* i) 0
            (aref *ax-v-adpcm-loop-yn2* i) 0)
      (let ((base (* i 16))
            (ptr (cafe-ax-voice-addr i)))
        (declare (type u32 base ptr))
        (dotimes (k 16) (setf (aref *ax-v-adpcm-coefs* (+ base k)) 0))
        ;; Populate guest-visible AXVoice header (big-endian index, state, volume, renderer)
        (cafe-hw-write32 ptr i)
        (cafe-hw-write32 (wrap 32 (+ ptr 4)) 0)
        (cafe-hw-write32 (wrap 32 (+ ptr 8)) #x8000)
        (cafe-hw-write32 (wrap 32 (+ ptr 12)) *ax-renderer*)
        (return ptr)))))

(defun cafe-ax-free-voice (voice)
  "AXFreeVoice: release voice slot and mark stopped."
  (declare (type u32 voice))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (< i +ax-max-voices+)
      (setf (aref *ax-v-used* i) 0
            (aref *ax-v-state* i) 0
            (aref *ax-v-primed* i) 0)
      (cafe-hw-write32 (wrap 32 (+ voice 4)) 0)))
  nil)

(defun cafe-ax-set-voice-state (voice state)
  "AXSetVoiceState: start (1) or stop (0) voice and mirror state to guest AXVoice."
  (declare (type u32 voice state))
  (let ((i (cafe-ax-voice-slot voice))
        (st (if (/= state 0) 1 0)))
    (declare (type u32 i) (type u8 st))
    (when (and (< i +ax-max-voices+) (= (aref *ax-v-used* i) 1))
      (setf (aref *ax-v-state* i) st)
      (when (= st 1) (setf (aref *ax-v-primed* i) 0))
      (cafe-hw-write32 (wrap 32 (+ voice 4)) st)))
  nil)

(defun cafe-ax-is-voice-running (voice)
  "AXIsVoiceRunning: return 1 when VOICE is allocated and playing, else 0."
  (declare (type u32 voice))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (if (and (< i +ax-max-voices+) (= (aref *ax-v-used* i) 1) (= (aref *ax-v-state* i) 1)) 1 0)))

(defun cafe-ax-set-voice-offsets (voice offs samples override-p)
  "AXSetVoiceOffsets / AXSetVoiceOffsetsEx: load AXVoiceOffsets struct from guest RAM [WUT]."
  (declare (type u32 voice offs samples override-p))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (and (< i +ax-max-voices+) (/= offs 0))
      (let* ((fmt (logand (cafe-ax-read16 offs) #xFF))
             (lp (if (/= (cafe-ax-read16 (wrap 32 (+ offs 2))) 0) 1 0))
             (loop-off (cafe-hw-read32 (wrap 32 (+ offs 4))))
             (end-off (cafe-hw-read32 (wrap 32 (+ offs 8))))
             (cur-off (cafe-hw-read32 (wrap 32 (+ offs 12))))
             (raw-data (cafe-hw-read32 (wrap 32 (+ offs 16))))
             (data (if (/= override-p 0) samples raw-data)))
        (declare (type u32 fmt loop-off end-off cur-off raw-data data) (type u8 lp))
        (setf (aref *ax-v-fmt* i) (ldb (byte 8 0) fmt)
              (aref *ax-v-loop* i) lp
              (aref *ax-v-loop-off* i) loop-off
              (aref *ax-v-end-off* i) end-off
              (aref *ax-v-cur-off* i) cur-off
              (aref *ax-v-data* i) data
              (aref *ax-v-frac* i) 0
              (aref *ax-v-primed* i) 0))))
  nil)

(defun cafe-ax-get-voice-offsets (voice offs)
  "AXGetVoiceOffsets: write current AXVoiceOffsets struct to guest RAM [WUT]."
  (declare (type u32 voice offs))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (and (< i +ax-max-voices+) (/= offs 0))
      (cafe-ax-write16 offs (aref *ax-v-fmt* i))
      (cafe-ax-write16 (wrap 32 (+ offs 2)) (aref *ax-v-loop* i))
      (cafe-hw-write32 (wrap 32 (+ offs 4)) (aref *ax-v-loop-off* i))
      (cafe-hw-write32 (wrap 32 (+ offs 8)) (aref *ax-v-end-off* i))
      (cafe-hw-write32 (wrap 32 (+ offs 12)) (aref *ax-v-cur-off* i))
      (cafe-hw-write32 (wrap 32 (+ offs 16)) (aref *ax-v-data* i))))
  nil)

(defun cafe-ax-set-voice-cur-off (voice off)
  "AXSetVoiceCurrentOffset: update voice playback cursor."
  (declare (type u32 voice off))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (< i +ax-max-voices+)
      (setf (aref *ax-v-cur-off* i) off
            (aref *ax-v-primed* i) 0)))
  nil)

(defun cafe-ax-set-voice-loop-off (voice off)
  "AXSetVoiceLoopOffset: update voice loop start offset."
  (declare (type u32 voice off))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (< i +ax-max-voices+) (setf (aref *ax-v-loop-off* i) off)))
  nil)

(defun cafe-ax-set-voice-end-off (voice off)
  "AXSetVoiceEndOffset: update voice end offset."
  (declare (type u32 voice off))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (< i +ax-max-voices+) (setf (aref *ax-v-end-off* i) off)))
  nil)

(defun cafe-ax-set-voice-loop (voice lp)
  "AXSetVoiceLoop: enable (1) or disable (0) voice looping."
  (declare (type u32 voice lp))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (< i +ax-max-voices+) (setf (aref *ax-v-loop* i) (if (/= lp 0) 1 0))))
  nil)

(defun cafe-ax-set-voice-type (voice vtype)
  "AXSetVoiceType: store voice type."
  (declare (type u32 voice vtype))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (< i +ax-max-voices+) (setf (aref *ax-v-type* i) vtype)))
  nil)

(defun cafe-ax-set-voice-ve (voice ve)
  "AXSetVoiceVe: load Q15 volume and delta from AXVoiceVeData [WUT]."
  (declare (type u32 voice ve))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (and (< i +ax-max-voices+) (/= ve 0))
      (let ((vol (cafe-ax-read16 ve))
            (delta (cafe-ax-read16 (wrap 32 (+ ve 2)))))
        (declare (type u32 vol delta))
        (setf (aref *ax-v-vol* i) vol
              (aref *ax-v-ve-delta* i) delta)
        (cafe-hw-write32 (wrap 32 (+ voice 8)) vol))))
  nil)

(defun cafe-ax-set-voice-ve-delta (voice delta)
  "AXSetVoiceVeDelta: set volume ramp delta."
  (declare (type u32 voice delta))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (< i +ax-max-voices+) (setf (aref *ax-v-ve-delta* i) (logand delta #xFFFF))))
  nil)

(defun cafe-ax-set-voice-dev-mix (voice dev bus mix)
  "AXSetVoiceDeviceMix / AXSetVoiceDeviceMixOld: load TV stereo L/R Q15 gains for (DEV=0, BUS=0) [WUT]."
  (declare (type u32 voice dev bus mix))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (and (< i +ax-max-voices+) (/= mix 0) (= dev 0) (= bus 0))
      (setf (aref *ax-v-mix-l* i) (cafe-ax-read16 mix)
            (aref *ax-v-mix-r* i) (cafe-ax-read16 (wrap 32 (+ mix #x10))))))
  +ax-result-success+)

(defun cafe-ax-set-voice-src (voice src)
  "AXSetVoiceSrc: load 16.16 src-ratio (clamped to 64.0x) and initial 16-bit frac from AXVoiceSrc [WUT]."
  (declare (type u32 voice src))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (and (< i +ax-max-voices+) (/= src 0))
      (let* ((ratio (cafe-hw-read32 src))
             (clamped (if (> ratio #x400000) #x400000 ratio))
             (frac (cafe-ax-read16 (wrap 32 (+ src 4)))))
        (declare (type u32 ratio clamped frac))
        (setf (aref *ax-v-src-ratio* i) clamped
              (aref *ax-v-frac* i) frac))))
  nil)

(defun cafe-ax-set-voice-src-ratio-f32 (voice ratio-bits)
  "AXSetVoiceSrcRatio: convert IEEE-754 :f32 RATIO-BITS to 16.16 fixed-point ratio [WUT]."
  (declare (type u32 voice ratio-bits))
  (let ((mag (logand ratio-bits #x7FFFFFFF)))
    (declare (type u32 mag))
    (when (and (logbitp 31 ratio-bits) (/= mag 0) (<= mag #x7F800000))
      (return-from cafe-ax-set-voice-src-ratio-f32 +ax-voice-ratio-less-than-zero+)))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (< i +ax-max-voices+)
      (let ((fp (fcvt-to-int :f32 :rne (fmul :f32 :rne ratio-bits (int-to-f :f32 :rne 65536)) 0 #x400000)))
        (declare (type (signed-byte 32) fp))
        (setf (aref *ax-v-src-ratio* i) (the u32 (if (< fp 0) 0 fp))))))
  +ax-result-success+)

(defun cafe-ax-set-voice-src-type (voice stype)
  "AXSetVoiceSrcType: store SRC interpolation type."
  (declare (type u32 voice stype))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (< i +ax-max-voices+) (setf (aref *ax-v-src-type* i) (ldb (byte 8 0) stype))))
  nil)

(defun cafe-ax-set-voice-adpcm (voice adpcm)
  "AXSetVoiceAdpcm: load 16 s16be DSP-ADPCM coefficients and (ps, yn1, yn2) [WUT]."
  (declare (type u32 voice adpcm))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (and (< i +ax-max-voices+) (/= adpcm 0))
      (let ((base (* i 16)))
        (declare (type u32 base))
        (dotimes (k 16)
          (setf (aref *ax-v-adpcm-coefs* (+ base k))
                (the (signed-byte 16) (cafe-ax-reads16 (wrap 32 (+ adpcm (* k 2)))))))
        (setf (aref *ax-v-adpcm-ps* i) (ldb (byte 8 0) (cafe-ax-read16 (wrap 32 (+ adpcm #x22))))
              (aref *ax-v-adpcm-yn1* i) (the (signed-byte 16) (cafe-ax-reads16 (wrap 32 (+ adpcm #x24))))
              (aref *ax-v-adpcm-yn2* i) (the (signed-byte 16) (cafe-ax-reads16 (wrap 32 (+ adpcm #x26))))))))
  nil)

(defun cafe-ax-set-voice-adpcm-loop (voice loop-data)
  "AXSetVoiceAdpcmLoop: load loop (ps, yn1, yn2) for DSP-ADPCM wrap [WUT]."
  (declare (type u32 voice loop-data))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (and (< i +ax-max-voices+) (/= loop-data 0))
      (setf (aref *ax-v-adpcm-loop-ps* i) (ldb (byte 8 0) (cafe-ax-read16 loop-data))
            (aref *ax-v-adpcm-loop-yn1* i) (the (signed-byte 16) (cafe-ax-reads16 (wrap 32 (+ loop-data 2))))
            (aref *ax-v-adpcm-loop-yn2* i) (the (signed-byte 16) (cafe-ax-reads16 (wrap 32 (+ loop-data 4)))))))
  nil)

(defun cafe-ax-set-voice-priority (voice prio)
  "AXSetVoicePriority: update voice scheduling priority."
  (declare (type u32 voice prio))
  (let ((i (cafe-ax-voice-slot voice)))
    (declare (type u32 i))
    (when (< i +ax-max-voices+) (setf (aref *ax-v-prio* i) prio)))
  nil)

;;; ---- DSP-ADPCM / PCM16be / PCM8 voice decoder and stereo mixer ----------------------------

(defun cafe-ax-stop-voice-slot (i)
  "Stop voice slot I and mirror state=0 to guest AXVoice."
  (declare (type u32 i))
  (setf (aref *ax-v-state* i) 0
        (aref *ax-v-primed* i) 0)
  (cafe-hw-write32 (wrap 32 (+ (cafe-ax-voice-addr i) 4)) 0)
  nil)

(defun cafe-ax-decode-one (i)
  "Decode one source sample for voice slot I into *AX-V-SAMPLE*[I] and advance cursor (handling loop/stop)."
  (declare (type u32 i))
  (let ((fmt (aref *ax-v-fmt* i))
        (data (aref *ax-v-data* i))
        (cur (aref *ax-v-cur-off* i))
        (end (aref *ax-v-end-off* i))
        (lp (aref *ax-v-loop* i)))
    (declare (type u8 fmt lp) (type u32 data cur end))
    (when (= data 0)
      (cafe-ax-stop-voice-slot i)
      (setf (aref *ax-v-sample* i) 0)
      (return-from cafe-ax-decode-one nil))
    (when (> cur end)
      (if (/= lp 0)
          (progn
            (setq cur (aref *ax-v-loop-off* i))
            (when (= fmt +ax-fmt-adpcm+)
              (setf (aref *ax-v-adpcm-ps* i) (aref *ax-v-adpcm-loop-ps* i)
                    (aref *ax-v-adpcm-yn1* i) (aref *ax-v-adpcm-loop-yn1* i)
                    (aref *ax-v-adpcm-yn2* i) (aref *ax-v-adpcm-loop-yn2* i))))
          (progn
            (cafe-ax-stop-voice-slot i)
            (setf (aref *ax-v-sample* i) 0)
            (return-from cafe-ax-decode-one nil))))
    (cond
      ((= fmt +ax-fmt-pcm16+)
       (let ((s (cafe-ax-reads16 (wrap 32 (+ data (ash cur 1))))))
         (declare (type (signed-byte 32) s))
         (setf (aref *ax-v-sample* i) (the (signed-byte 16) s)
               (aref *ax-v-cur-off* i) (wrap 32 (+ cur 1)))))
      ((= fmt +ax-fmt-pcm8+)
       (let* ((u (cafe-hw-read8 (wrap 32 (+ data cur))))
              (s (ash (if (>= u 128) (- (the (signed-byte 32) u) 256) (the (signed-byte 32) u)) 8)))
         (declare (type u32 u) (type (signed-byte 32) s))
         (setf (aref *ax-v-sample* i) (the (signed-byte 16) s)
               (aref *ax-v-cur-off* i) (wrap 32 (+ cur 1)))))
      (t
       ;; Nintendo GC/Wii/Wii U 4-bit DSP-ADPCM: 8-byte frames (2 header nibbles + 14 sample nibbles)
       (when (< (logand cur 15) 2)
         (let ((hdr-byte (ash (logand cur #xFFFFFFF0) -1)))
           (declare (type u32 hdr-byte))
           (setf (aref *ax-v-adpcm-ps* i) (ldb (byte 8 0) (cafe-hw-read8 (wrap 32 (+ data hdr-byte)))))
           (setq cur (logior (logand cur #xFFFFFFF0) 2)))
         (when (> cur end)
           (cafe-ax-stop-voice-slot i)
           (setf (aref *ax-v-sample* i) 0)
           (return-from cafe-ax-decode-one nil)))
       (let* ((b (cafe-hw-read8 (wrap 32 (+ data (ash cur -1)))))
              (u (if (= (logand cur 1) 0) (ash b -4) (logand b 15)))
              (nib (if (>= u 8) (- (the (signed-byte 32) u) 16) (the (signed-byte 32) u)))
              (ps (aref *ax-v-adpcm-ps* i))
              (pred (logand (ash ps -4) 7))
              (scale (logand ps 15))
              (cbase (+ (* i 16) (* pred 2)))
              (nib64 (the (signed-byte 64) nib))
              (c0 (the (signed-byte 64) (aref *ax-v-adpcm-coefs* cbase)))
              (c1 (the (signed-byte 64) (aref *ax-v-adpcm-coefs* (+ cbase 1))))
              (yn1 (the (signed-byte 64) (aref *ax-v-adpcm-yn1* i)))
              (yn2 (the (signed-byte 64) (aref *ax-v-adpcm-yn2* i)))
              (raw (ash (+ (ash (ash nib64 scale) 11) 1024 (* c0 yn1) (* c1 yn2)) -11))
              (clamped (the (signed-byte 32) (if (> raw 32767) 32767 (if (< raw -32768) -32768 raw))))
              (next-cur (wrap 32 (+ cur 1))))
         (declare (type u32 b u cbase next-cur)
                  (type u8 ps pred scale)
                  (type (signed-byte 32) nib clamped)
                  (type (signed-byte 64) nib64 c0 c1 yn1 yn2 raw))
         (setf (aref *ax-v-adpcm-yn2* i) (aref *ax-v-adpcm-yn1* i)
               (aref *ax-v-adpcm-yn1* i) (the (signed-byte 16) clamped)
               (aref *ax-v-sample* i) (the (signed-byte 16) clamped))
         (if (> next-cur end)
             (if (/= lp 0)
                 (setf (aref *ax-v-cur-off* i) (aref *ax-v-loop-off* i)
                       (aref *ax-v-adpcm-ps* i) (aref *ax-v-adpcm-loop-ps* i)
                       (aref *ax-v-adpcm-yn1* i) (aref *ax-v-adpcm-loop-yn1* i)
                       (aref *ax-v-adpcm-yn2* i) (aref *ax-v-adpcm-loop-yn2* i))
                 (setf (aref *ax-v-cur-off* i) next-cur))
             (progn
               (when (= (logand next-cur 15) 0)
                 (setf (aref *ax-v-adpcm-ps* i)
                       (ldb (byte 8 0) (cafe-hw-read8 (wrap 32 (+ data (ash next-cur -1))))))
                 (setq next-cur (wrap 32 (+ next-cur 2))))
               (setf (aref *ax-v-cur-off* i) next-cur)))))))
  nil)

(defun cafe-ax-voice-step (i step)
  "Read current sample for playing voice I (priming on first tick) and advance phase by 16.16 STEP -> s16."
  (declare (type u32 i step))
  (when (= (aref *ax-v-primed* i) 0)
    (setf (aref *ax-v-primed* i) 1)
    (cafe-ax-decode-one i)
    (when (= (aref *ax-v-state* i) 0)
      (return-from cafe-ax-voice-step 0)))
  (let* ((out (the (signed-byte 32) (aref *ax-v-sample* i)))
         (f (+ (the u64 (aref *ax-v-frac* i)) (the u64 step)))
         (whole (wrap 32 (ash f -16))))
    (declare (type (signed-byte 32) out) (type u64 f) (type u32 whole))
    (setf (aref *ax-v-frac* i) (logand (wrap 32 f) #xFFFF))
    (dotimes (k whole)
      (when (= (aref *ax-v-state* i) 0) (return))
      (cafe-ax-decode-one i))
    out))

(defun cafe-ax-mix-samples (n)
  "Mix N stereo 48 kHz frames across all playing AX voices and push to lib:audio-put."
  (declare (type u32 n))
  (let ((any 0)
        (is-32k (if (= *ax-renderer* 0) 1 0)))
    (declare (type u8 any is-32k))
    (dotimes (i +ax-max-voices+)
      (when (and (= (aref *ax-v-used* i) 1) (= (aref *ax-v-state* i) 1))
        (setq any 1)
        (return)))
    (if (= any 0)
        (dotimes (f n)
          (audio-put 0.0 0.0))
        (dotimes (f n)
          (let ((acc-l 0.0)
                (acc-r 0.0))
            (declare (type single-float acc-l acc-r))
            (dotimes (i +ax-max-voices+)
              (when (and (= (aref *ax-v-used* i) 1) (= (aref *ax-v-state* i) 1))
                (let* ((ratio (aref *ax-v-src-ratio* i))
                       (step (if (= is-32k 1)
                                 (wrap 32 (floor (* (the u64 ratio) 2) 3))
                                 ratio))
                       (s (cafe-ax-voice-step i step))
                       (sf (/ (float s 1.0) 32768.0))
                       (vgain (/ (float (aref *ax-v-vol* i) 1.0) 32768.0))
                       (gl (* vgain (/ (float (aref *ax-v-mix-l* i) 1.0) 32768.0)))
                       (gr (* vgain (/ (float (aref *ax-v-mix-r* i) 1.0) 32768.0))))
                  (declare (type u32 ratio step) (type (signed-byte 32) s)
                           (type single-float sf vgain gl gr))
                  (setq acc-l (+ acc-l (* sf gl))
                        acc-r (+ acc-r (* sf gr))))))
            (audio-put (max -1.0 (min 1.0 acc-l))
                       (max -1.0 (min 1.0 acc-r)))))))
  nil)

(defun cafe-ax-vsync-mix ()
  "Periodic 60 Hz VSync hook: mix one 1/60 s (800-frame) stereo 48 kHz block when AX is initialised."
  (when (/= *ax-inited* 0)
    (cafe-ax-mix-samples +ax-vsync-samples+))
  nil)

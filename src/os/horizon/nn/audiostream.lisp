;;;; audiostream.lisp - nn::audio output/input streams and virtual devices (Switch 2 / Ounce SDK).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/nn/audio_stream.c and audio.hook ([SCARLETNX]). *(UNVERIFIED)*
;;;;
;;;; Implements all 33 audio-stream hooks directly without an auddmg:u session:
;;;; virtual input/output device queries ("VirtualAudioIn" / "VirtualAudioOut",
;;;; 10 ms latency, 2 channels), output streams converting PCM formats 1..5 to
;;;; stereo s16 resampled via aud-rs into host AUDIO-PUT paced by guest virtual
;;;; time (NN-AUDIO-TICK), and silent input streams filling at their sample rate.

(in-package :os.horizon.nn)

(defconstant +auds-max+ 16)
(defconstant +auds-ring-frames+ 65536)          ; fixed ring capacity per stream (frames)
(defconstant +auds-ring-words+ 131072)          ; (* 65536 2) stereo i16 words per stream
(defconstant +auds-ring-pool+ 2097152)          ; (* 16 131072)
(defconstant +auds-stopped+ 1)
(defconstant +auds-started+ 2)
(defconstant +auds-failed+ #x1EE6F)
(defconstant +auds-fmt-float+ 5)
(defconstant +auds-input-format-at+ #x114)
(defconstant +auds-vol-one+ #x3F800000)         ; 1.0f
(defconstant +auds-tick-us+ 5000)               ; 5 ms virtual audio tick

(declaim (type (simple-array (unsigned-byte 64) (16)) *as-guest* *as-last* *as-carry* *as-played* *as-underruns*)
         (type (simple-array (unsigned-byte 8) (16)) *as-input* *as-format* *as-sample-bytes* *as-state*)
         (type (simple-array (unsigned-byte 32) (16)) *as-ev* *as-rate* *as-channels* *as-capacity*
               *as-head* *as-filled* *as-gain*)
         (type (simple-array aud-rs (16)) *as-rs*)
         (type (simple-array (signed-byte 16) (2097152)) *as-ring*))
(defparameter *as-guest* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *as-input* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *as-ev* (make-array 16 :element-type '(unsigned-byte 32) :initial-element event-max))
(defparameter *as-rate* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *as-channels* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *as-format* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *as-sample-bytes* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *as-capacity* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *as-head* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *as-filled* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *as-state* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *as-gain* (make-array 16 :element-type '(unsigned-byte 32) :initial-element +auds-vol-one+))
(defparameter *as-last* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *as-carry* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *as-played* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *as-underruns* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *as-rs*
  (let ((v (make-array 16))) (dotimes (i 16 v) (setf (aref v i) (make-aud-rs)))))
(defparameter *as-ring* (make-array 2097152 :element-type '(signed-byte 16) :initial-element 0))

(defun nnaudio-stream-reset ()
  "reset all nn::audio input/output stream slots (UNVERIFIED)"
  (dotimes (s +auds-max+)
    (setf (aref *as-guest* s) 0
          (aref *as-input* s) 0
          (aref *as-ev* s) event-max
          (aref *as-rate* s) 0
          (aref *as-channels* s) 0
          (aref *as-format* s) 0
          (aref *as-sample-bytes* s) 0
          (aref *as-capacity* s) 0
          (aref *as-head* s) 0
          (aref *as-filled* s) 0
          (aref *as-state* s) 0
          (aref *as-gain* s) +auds-vol-one+
          (aref *as-last* s) 0
          (aref *as-carry* s) 0
          (aref *as-played* s) 0
          (aref *as-underruns* s) 0)
    (aud-rs-set (aref *as-rs* s) 48000 48000 2))
  nil)

(defun auds-slot-of (guest is-input)
  "slot index of stream GUEST with input flag IS-INPUT (0 or 1), or +AUDS-MAX+"
  (declare (type (unsigned-byte 64) guest) (type (unsigned-byte 8) is-input))
  (when (= guest 0) (return-from auds-slot-of +auds-max+))
  (dotimes (i +auds-max+)
    (when (and (= (aref *as-guest* i) guest) (= (aref *as-input* i) is-input))
      (return-from auds-slot-of i)))
  +auds-max+)

(defun auds-clamp-s16 (v)
  (declare (type single-float v))
  (cond ((>= v 32767.0) 32767)
        ((<= v -32768.0) -32768)
        (t (truncate v))))

(defun auds-gain-sanitize (gain-bits)
  (declare (type (unsigned-byte 32) gain-bits))
  (let ((mag (logand gain-bits #x7FFFFFFF)))
    (declare (type (unsigned-byte 32) mag))
    (if (or (> mag #x7F800000) (/= (logand gain-bits #x80000000) 0))
        0
        gain-bits)))

(defun auds-read-sample-s16 (p fmt gain)
  "read one sample of format FMT (1..5) at guest address P scaled by GAIN -> signed-byte 16"
  (declare (type (unsigned-byte 64) p) (type (unsigned-byte 8) fmt) (type single-float gain))
  (let ((v 0.0))
    (declare (type single-float v))
    (case fmt
      (1 (setq v (/ (float (sext 8 (wr8 p)) 1.0) 128.0)))
      (2 (setq v (/ (float (sext 16 (wr16 p)) 1.0) 32768.0)))
      (3 (let ((raw (logior (wr8 p) (ash (wr8 (+ p 1)) 8) (ash (wr8 (+ p 2)) 16))))
           (declare (type (unsigned-byte 32) raw))
           (setq v (/ (float (sext 24 raw) 1.0) 8388608.0))))
      (4 (setq v (/ (float (sext 32 (wr32 p)) 1.0) 2147483648.0)))
      (t (let ((bits (wr32 p)))
           (declare (type (unsigned-byte 32) bits))
           (when (<= (logand bits #x7FFFFFFF) #x7F800000)
             (setq v (bits-f32 bits))))))
    (setq v (* v gain))
    (when (> v 1.0) (setq v 1.0))
    (when (< v -1.0) (setq v -1.0))
    (auds-clamp-s16 (* v 32767.0))))

(defun auds-put-sample (p fmt x gain)
  "write signed-byte 16 sample X scaled by GAIN at guest address P in format FMT (1..5)"
  (declare (type (unsigned-byte 64) p) (type (unsigned-byte 8) fmt)
           (type (signed-byte 16) x) (type single-float gain))
  (let ((v (* (float x 1.0) gain)))
    (declare (type single-float v))
    (case fmt
      (1 (let* ((f (/ v 256.0))
                (q (cond ((>= f 127.0) 127) ((<= f -128.0) -128) (t (truncate f)))))
           (declare (type single-float f) (type (signed-byte 32) q))
           (ww8 p (logand q #xFF))))
      (2 (let ((s (if (= gain 1.0) x (auds-clamp-s16 v))))
           (declare (type (signed-byte 16) s))
           (ww16 p (logand s #xFFFF))))
      (3 (let* ((f (* v 256.0))
                (c (cond ((>= f 8388607.0) 8388607) ((<= f -8388608.0) -8388608) (t (truncate f))))
                (u (logand c #xFFFFFF)))
           (declare (type single-float f) (type (signed-byte 32) c) (type (unsigned-byte 32) u))
           (ww8 p (logand u #xFF))
           (ww8 (+ p 1) (logand (ash u -8) #xFF))
           (ww8 (+ p 2) (logand (ash u -16) #xFF))))
      (4 (let ((s (* (float x 1d0) (float gain 1d0) 65536.0d0)))
           (declare (type double-float s))
           (let ((c (cond ((>= s 2147483647.0d0) 2147483647)
                          ((<= s -2147483648.0d0) -2147483648)
                          (t (truncate s)))))
             (declare (type (signed-byte 64) c))
             (ww32 p (logand c #xFFFFFFFF)))))
      (t (ww32 p (f32-bits (/ v 32768.0))))))
  nil)

(defun nnaudio-stream-tick (now)
  "advance every started audio output and input stream up to NOW (us) (UNVERIFIED)"
  (declare (type (unsigned-byte 64) now))
  (when (/= *ar-dsp-busy* 0)
    (let ((has-out 0))
      (declare (type (unsigned-byte 8) has-out))
      (dotimes (s +auds-max+)
        (when (and (/= (aref *as-guest* s) 0) (= (aref *as-state* s) +auds-started+)
                   (= (aref *as-input* s) 0) (> (aref *as-filled* s) 0))
          (setq has-out 1)
          (return)))
      (when (= has-out 1) (audren-wait-dsp))))
  (let ((dvol (bits-f32 *nn-audio-device-volume*)))
    (declare (type single-float dvol))
    (dotimes (s +auds-max+)
      (when (and (/= (aref *as-guest* s) 0) (= (aref *as-state* s) +auds-started+))
        (let* ((last (aref *as-last* s))
               (dus (if (> now last) (- now last) 0))
               (rate (aref *as-rate* s))
               (sec (floor dus 1000000))
               (rem-us (mod dus 1000000))
               (num (+ (* rem-us rate) (aref *as-carry* s)))
               (want (+ (* sec rate) (floor num 1000000)))
               (ev (aref *as-ev* s)))
          (declare (type (unsigned-byte 64) last dus num want) (type (unsigned-byte 32) rate ev))
          (setf (aref *as-last* s) now
                (aref *as-carry* s) (mod num 1000000))
          (if (= (aref *as-input* s) 1)
              (let* ((cap (aref *as-capacity* s))
                     (filled (aref *as-filled* s))
                     (room (if (< filled cap) (- cap filled) 0))
                     (add (if (< want room) want room))
                     (base (* s +auds-ring-words+)))
                (declare (type (unsigned-byte 32) cap filled room add base))
                (dotimes (k add)
                  (let ((slot (mod (+ (aref *as-head* s) filled k) cap)))
                    (declare (type (unsigned-byte 32) slot))
                    (setf (aref *as-ring* (+ base (* slot 2))) 0
                          (aref *as-ring* (+ base (* slot 2) 1)) 0)))
                (setf (aref *as-filled* s) (+ filled add))
                (when (and (> want 0) (/= ev event-max)) (event-signal ev)))
              (let* ((filled (aref *as-filled* s))
                     (n (if (< want filled) want filled))
                     (cap (aref *as-capacity* s))
                     (base (* s +auds-ring-words+))
                     (rs (aref *as-rs* s)))
                (declare (type (unsigned-byte 32) filled n cap base))
                (when (> want filled)
                  (setf (aref *as-underruns* s) (+ (aref *as-underruns* s) 1)))
                (dotimes (k n)
                  (let* ((slot (mod (+ (aref *as-head* s) k) cap))
                         (idx (+ base (* slot 2)))
                         (l (aref *as-ring* idx))
                         (r (aref *as-ring* (+ idx 1))))
                    (declare (type (unsigned-byte 32) slot idx) (type (signed-byte 16) l r))
                    (aud-rs-feed (rs l r ol or)
                      (audio-put (max -1.0 (min 1.0 (* dvol (/ (float ol 1.0) 32768.0))))
                                 (max -1.0 (min 1.0 (* dvol (/ (float or 1.0) 32768.0))))))))
                (when (> n 0)
                  (setf (aref *as-head* s) (mod (+ (aref *as-head* s) n) cap)
                        (aref *as-filled* s) (- filled n)
                        (aref *as-played* s) (+ (aref *as-played* s) n)))
                (when (/= ev event-max) (event-signal ev))))))))
  nil)
(lock-allow machine :audio-wait nnaudio-stream-tick :issue 5210)

(defun nnaudio-stream-next-deadline ()
  "earliest periodic 5 ms deadline when a thread waits on a started stream event, else NO-DEADLINE (UNVERIFIED)"
  (let ((now (clock-now)))
    (declare (type (unsigned-byte 64) now))
    (dotimes (s +auds-max+)
      (let ((ev (aref *as-ev* s)))
        (declare (type (unsigned-byte 32) ev))
        (when (and (/= (aref *as-guest* s) 0) (= (aref *as-state* s) +auds-started+)
                   (/= ev event-max) (sync-waiting-event-p ev))
          (return-from nnaudio-stream-next-deadline (+ now +auds-tick-us+))))))
  no-deadline)

;;; ---- virtual device queries ---------------------------------------------------------------------------------

(defun auds-put-device-props (props name)
  (declare (type (unsigned-byte 64) props name))
  (when (or (= props 0) (= name 0)) (return-from auds-put-device-props +auds-failed+))
  (if (> props name)
      (loop for i from 255 downto 0 do (ww8 (+ props i) (wr8 (+ name i))))
      (dotimes (i 256) (ww8 (+ props i) (wr8 (+ name i)))))
  (ww8 (+ props 255) 0)
  (ww64 (+ props #x100) 10000000)
  (ww32 (+ props #x108) 2)
  0)

(defhook audio-list-virtual-inputs "_ZN2nn5audio23ListVirtualInputDevicesEPNS0_15AudioDeviceNameEi"
  :family audio-stream :ret :i32 :args ((names :addr) (count :i32))
  (if (or (= names 0) (< count 1))
      0
      (progn (dotimes (i #x100) (ww8 (+ names i) 0))
             (audio-put-name names "VirtualAudioIn")
             1)))

(defhook audio-default-virtual-input "_ZN2nn5audio28GetDefaultVirtualInputDeviceEPNS0_15AudioDeviceNameE"
  :family audio-stream :ret :u32 :args ((name :addr))
  (if (= name 0)
      +auds-failed+
      (progn (dotimes (i #x100) (ww8 (+ name i) 0))
             (audio-put-name name "VirtualAudioIn")
             0)))

(defhook audio-default-virtual-output "_ZN2nn5audio29GetDefaultVirtualOutputDeviceEPNS0_15AudioDeviceNameE"
  :family audio-stream :ret :u32 :args ((name :addr))
  (if (= name 0)
      +auds-failed+
      (progn (dotimes (i #x100) (ww8 (+ name i) 0))
             (audio-put-name name "VirtualAudioOut")
             0)))

(defhook audio-virtual-input-properties "_ZN2nn5audio31GetVirtualInputDevicePropertiesEPNS0_23VirtualDevicePropertiesERKNS0_15AudioDeviceNameE"
  :family audio-stream :ret :u32 :args ((props :addr) (name :addr))
  (auds-put-device-props props name))

(defhook audio-virtual-output-properties "_ZN2nn5audio32GetVirtualOutputDevicePropertiesEPNS0_23VirtualDevicePropertiesERKNS0_15AudioDeviceNameE"
  :family audio-stream :ret :u32 :args ((props :addr) (name :addr))
  (auds-put-device-props props name))

;;; ---- open / close / control / statistics --------------------------------------------------------------------

(defun auds-open (stream event format capacity is-input)
  "allocate/reopen a stream slot for STREAM (IS-INPUT = 0 output, 1 input) -> 0 or +AUDS-FAILED+"
  (declare (type (unsigned-byte 64) stream event format)
           (type (signed-byte 32) capacity) (type (unsigned-byte 8) is-input))
  (when (or (= stream 0) (= format 0) (<= capacity 0) (not (vm-mapped format 16)))
    (return-from auds-open +auds-failed+))
  (let ((fmt (wr32 format))
        (ch (wr32 (+ format 4)))
        (rate (wr32 (+ format 8))))
    (declare (type (unsigned-byte 32) fmt ch rate))
    (when (or (< fmt 1) (> fmt +auds-fmt-float+) (< ch 1) (> ch 8) (< rate 8000) (> rate 192000))
      (return-from auds-open +auds-failed+))
    (let ((slot (auds-slot-of stream is-input)))
      (declare (type (unsigned-byte 32) slot))
      (when (= slot +auds-max+)
        (dotimes (i +auds-max+)
          (when (and (= slot +auds-max+) (= (aref *as-guest* i) 0)) (setq slot i))))
      (when (= slot +auds-max+) (return-from auds-open +auds-failed+))
      (let ((old-ev (aref *as-ev* slot)))
        (declare (type (unsigned-byte 32) old-ev))
        (when (/= old-ev event-max) (event-unref old-ev)))
      (let ((cap (if (< capacity +auds-ring-frames+) capacity +auds-ring-frames+))
            (sbytes (if (or (= fmt +auds-fmt-float+) (= fmt 4)) 4 fmt)))
        (declare (type (unsigned-byte 32) cap sbytes))
        (setf (aref *as-guest* slot) stream
              (aref *as-input* slot) is-input
              (aref *as-ev* slot) event-max
              (aref *as-rate* slot) rate
              (aref *as-channels* slot) ch
              (aref *as-format* slot) fmt
              (aref *as-sample-bytes* slot) sbytes
              (aref *as-capacity* slot) cap
              (aref *as-head* slot) 0
              (aref *as-filled* slot) 0
              (aref *as-state* slot) +auds-stopped+
              (aref *as-gain* slot) +auds-vol-one+
              (aref *as-last* slot) 0
              (aref *as-carry* slot) 0
              (aref *as-played* slot) 0
              (aref *as-underruns* slot) 0)
        (aud-rs-set (aref *as-rs* slot) rate 48000 2)
        (when (= is-input 1)
          ;; place StreamFormat inside SDK input stream object at +8 + #x114 and store ptr at +0
          (dotimes (k 16) (ww8 (+ stream 8 +auds-input-format-at+ k) (wr8 (+ format k))))
          (ww64 stream (+ stream 8)))
        (when (/= event 0)
          (let ((e (hook-attach-event event)))
            (declare (type (unsigned-byte 32) e))
            (when (/= e event-max)
              (if (= (aref *as-guest* slot) stream)
                  (setf (aref *as-ev* slot) e)
                  (event-unref e)))))
        0))))

(defun auds-close (stream is-input)
  (declare (type (unsigned-byte 64) stream) (type (unsigned-byte 8) is-input))
  (let ((s (auds-slot-of stream is-input)))
    (declare (type (unsigned-byte 32) s))
    (when (< s +auds-max+)
      (let ((ev (aref *as-ev* s)))
        (declare (type (unsigned-byte 32) ev))
        (setf (aref *as-guest* s) 0
              (aref *as-input* s) 0
              (aref *as-ev* s) event-max
              (aref *as-state* s) 0
              (aref *as-head* s) 0
              (aref *as-filled* s) 0)
        (when (= is-input 1) (ww64 stream 0))
        (when (/= ev event-max) (event-unref ev)))))
  nil)

(defun auds-start (stream is-input)
  (declare (type (unsigned-byte 64) stream) (type (unsigned-byte 8) is-input))
  (let ((s (auds-slot-of stream is-input)))
    (declare (type (unsigned-byte 32) s))
    (if (= s +auds-max+)
        +auds-failed+
        (progn
          (when (/= (aref *as-state* s) +auds-started+)
            (setf (aref *as-state* s) +auds-started+
                  (aref *as-last* s) (clock-now)
                  (aref *as-carry* s) 0))
          0))))

(defun auds-stop (stream is-input)
  (declare (type (unsigned-byte 64) stream) (type (unsigned-byte 8) is-input))
  (let ((s (auds-slot-of stream is-input)))
    (declare (type (unsigned-byte 32) s))
    (if (= s +auds-max+)
        +auds-failed+
        (progn
          (setf (aref *as-state* s) +auds-stopped+)
          0))))

(defun auds-purge (stream is-input)
  (declare (type (unsigned-byte 64) stream) (type (unsigned-byte 8) is-input))
  (let ((s (auds-slot-of stream is-input)))
    (declare (type (unsigned-byte 32) s))
    (if (= s +auds-max+)
        +auds-failed+
        (progn
          (setf (aref *as-head* s) 0 (aref *as-filled* s) 0)
          0))))

(defun auds-state (stream is-input)
  (declare (type (unsigned-byte 64) stream) (type (unsigned-byte 8) is-input))
  (let ((s (auds-slot-of stream is-input)))
    (declare (type (unsigned-byte 32) s))
    (if (< s +auds-max+) (aref *as-state* s) 0)))

(defun auds-count (stream is-input which)
  "WHICH: 0 filled frames, 1 free frames, 2 capacity frames"
  (declare (type (unsigned-byte 64) stream) (type (unsigned-byte 8) is-input which))
  (let ((s (auds-slot-of stream is-input)))
    (declare (type (unsigned-byte 32) s))
    (if (= s +auds-max+)
        0
        (let ((cap (aref *as-capacity* s))
              (filled (aref *as-filled* s)))
          (declare (type (unsigned-byte 32) cap filled))
          (case which
            (0 filled)
            (1 (if (< filled cap) (- cap filled) 0))
            (t cap))))))

(defhook audio-open-stream-event "_ZN2nn5audio16OpenOutputStreamEPNS0_16OutputStreamTypeEPNS_2os11SystemEventEPvmRKNS0_15AudioDeviceNameERKNS0_12StreamFormatEii"
  :family audio-stream :ret :u32 :args ((stream :addr) (event :addr) (work :addr) (size :u64) (device :addr) (format :addr) (capacity :i32) (threshold :i32))
  (auds-open stream event format capacity 0))

(defhook audio-open-stream-event "_ZN2nn5audio16OpenOutputStreamEPNS0_16OutputStreamTypeEPNS_2os11SystemEventEPvmRKNS0_15AudioDeviceNameERKNS0_12StreamFormatEiiNS_4util10BitFlagSetILi32ENS0_16OutputStreamFlagEEE"
  :family audio-stream :ret :u32 :args ((stream :addr) (event :addr) (work :addr) (size :u64) (device :addr) (format :addr) (capacity :i32) (threshold :i32)))

(defhook audio-open-stream "_ZN2nn5audio16OpenOutputStreamEPNS0_16OutputStreamTypeEPvmRKNS0_15AudioDeviceNameERKNS0_12StreamFormatEiNS_4util10BitFlagSetILi32ENS0_16OutputStreamFlagEEE"
  :family audio-stream :ret :u32 :args ((stream :addr) (work :addr) (size :u64) (device :addr) (format :addr) (capacity :i32) (flags :u32))
  (auds-open stream 0 format capacity 0))

(defhook audio-close-stream "_ZN2nn5audio17CloseOutputStreamEPNS0_16OutputStreamTypeE"
  :family audio-stream :ret :void :args ((stream :addr))
  (auds-close stream 0))

(defhook audio-start-stream "_ZN2nn5audio17StartOutputStreamEPNS0_16OutputStreamTypeE"
  :family audio-stream :ret :u32 :args ((stream :addr))
  (auds-start stream 0))

(defhook audio-stop-stream "_ZN2nn5audio16StopOutputStreamEPNS0_16OutputStreamTypeE"
  :family audio-stream :ret :u32 :args ((stream :addr))
  (auds-stop stream 0))

(defhook audio-purge-stream "_ZN2nn5audio17PurgeOutputStreamEPNS0_16OutputStreamTypeE"
  :family audio-stream :ret :u32 :args ((stream :addr))
  (auds-purge stream 0))

(defhook audio-stream-state "_ZN2nn5audio20GetOutputStreamStateEPKNS0_16OutputStreamTypeE"
  :family audio-stream :ret :u32 :args ((stream :addr))
  (auds-state stream 0))

(defhook audio-stream-free-frames "_ZN2nn5audio29GetOutputStreamFreeFrameCountEPKNS0_16OutputStreamTypeE"
  :family audio-stream :ret :i32 :args ((stream :addr))
  (auds-count stream 0 1))

(defhook audio-stream-filled-frames "_ZN2nn5audio31GetOutputStreamFilledFrameCountEPKNS0_16OutputStreamTypeE"
  :family audio-stream :ret :i32 :args ((stream :addr))
  (auds-count stream 0 0))

(defhook audio-set-stream-gain "_ZN2nn5audio19SetOutputStreamGainEPNS0_16OutputStreamTypeEfNS_8TimeSpanE"
  :family audio-stream :ret :void :args ((stream :addr) (gain :f32) (fade :i64))
  (let ((s (auds-slot-of stream 0)))
    (declare (type (unsigned-byte 32) s))
    (when (< s +auds-max+)
      (setf (aref *as-gain* s) (auds-gain-sanitize gain))))
  nil)

(defhook audio-stream-statistics "_ZN2nn5audio24GetInputStreamStatisticsEPNS0_15InputStreamTypeEb"
  :family audio-stream :ret :void :args ((stream :addr) (reset :bool))
  (let ((x8 (aref (a64-x cpu) 8)))
    (declare (type (unsigned-byte 64) x8))
    (when (and (/= x8 0) (vm-mapped x8 #x18))
      (dotimes (i #x18) (ww8 (+ x8 i) 0))))
  nil)

(defhook audio-stream-statistics "_ZN2nn5audio25GetOutputStreamStatisticsEPNS0_16OutputStreamTypeEb"
  :family audio-stream :ret :void :args ((stream :addr) (reset :bool)))

(defun auds-write-stream (stream data frames)
  (declare (type (unsigned-byte 64) stream data) (type (signed-byte 32) frames))
  (when (or (<= frames 0) (= data 0)) (return-from auds-write-stream 0))
  (let ((s (auds-slot-of stream 0)))
    (declare (type (unsigned-byte 32) s))
    (when (= s +auds-max+) (return-from auds-write-stream 0))
    (let* ((cap (aref *as-capacity* s))
           (filled (aref *as-filled* s))
           (room (if (< filled cap) (- cap filled) 0))
           (n (if (< frames room) frames room))
           (ch (aref *as-channels* s))
           (fmt (aref *as-format* s))
           (sbytes (aref *as-sample-bytes* s))
           (fbytes (* sbytes ch))
           (gain (bits-f32 (aref *as-gain* s)))
           (base (* s +auds-ring-words+)))
      (declare (type (unsigned-byte 32) cap filled room n ch fmt sbytes fbytes base)
               (type single-float gain))
      (when (or (= n 0) (not (vm-mapped data (* n fbytes))))
        (return-from auds-write-stream 0))
      (dotimes (i n)
        (let* ((slot (mod (+ (aref *as-head* s) filled i) cap))
               (dst (+ base (* slot 2)))
               (src (+ data (* i fbytes)))
               (l (auds-read-sample-s16 src fmt gain))
               (r (if (= ch 1) l (auds-read-sample-s16 (+ src sbytes) fmt gain))))
          (declare (type (unsigned-byte 32) slot dst) (type (unsigned-byte 64) src)
                   (type (signed-byte 16) l r))
          (setf (aref *as-ring* dst) l
                (aref *as-ring* (+ dst 1)) r)))
      (setf (aref *as-filled* s) (+ filled n))
      n)))

(defhook audio-write-stream "_ZN2nn5audio17WriteOutputStreamEPNS0_16OutputStreamTypeEPKvi"
  :family audio-stream :ret :i32 :args ((stream :addr) (data :addr) (frames :i32))
  (auds-write-stream stream data frames))

;;; ---- input streams ------------------------------------------------------------------------------------------

(defhook audio-open-input "_ZN2nn5audio15OpenInputStreamEPNS0_15InputStreamTypeEPvmRKNS0_15AudioDeviceNameERKNS0_12StreamFormatEi"
  :family audio-stream :ret :u32 :args ((stream :addr) (work :addr) (size :u64) (device :addr) (format :addr) (capacity :i32))
  (auds-open stream 0 format capacity 1))

(defhook audio-open-input-event "_ZN2nn5audio15OpenInputStreamEPNS0_15InputStreamTypeEPNS_2os11SystemEventEPvmRKNS0_15AudioDeviceNameERKNS0_12StreamFormatEii"
  :family audio-stream :ret :u32 :args ((stream :addr) (event :addr) (work :addr) (size :u64) (device :addr) (format :addr) (capacity :i32) (threshold :i32))
  (auds-open stream event format capacity 1))

(defhook audio-input-format "_ZN2nn5audio20GetInputStreamFormatEPKNS0_15InputStreamTypeE"
  :family audio-stream :ret :addr :args ((stream :addr))
  (if (/= stream 0) (+ stream 8 +auds-input-format-at+) 0))

(defhook audio-close-input "_ZN2nn5audio16CloseInputStreamEPNS0_15InputStreamTypeE"
  :family audio-stream :ret :void :args ((stream :addr))
  (auds-close stream 1))

(defhook audio-start-input "_ZN2nn5audio16StartInputStreamEPNS0_15InputStreamTypeE"
  :family audio-stream :ret :u32 :args ((stream :addr))
  (auds-start stream 1))

(defhook audio-stop-input "_ZN2nn5audio15StopInputStreamEPNS0_15InputStreamTypeE"
  :family audio-stream :ret :u32 :args ((stream :addr))
  (auds-stop stream 1))

(defhook audio-purge-input "_ZN2nn5audio16PurgeInputStreamEPNS0_15InputStreamTypeE"
  :family audio-stream :ret :u32 :args ((stream :addr))
  (auds-purge stream 1))

(defhook audio-input-state "_ZN2nn5audio19GetInputStreamStateEPKNS0_15InputStreamTypeE"
  :family audio-stream :ret :u32 :args ((stream :addr))
  (auds-state stream 1))

(defhook audio-input-filled-frames "_ZN2nn5audio30GetInputStreamFilledFrameCountEPKNS0_15InputStreamTypeE"
  :family audio-stream :ret :i32 :args ((stream :addr))
  (auds-count stream 1 0))

(defhook audio-input-free-frames "_ZN2nn5audio28GetInputStreamFreeFrameCountEPKNS0_15InputStreamTypeE"
  :family audio-stream :ret :i32 :args ((stream :addr))
  (auds-count stream 1 1))

(defhook audio-input-capacity-frames "_ZN2nn5audio32GetInputStreamCapacityFrameCountEPKNS0_15InputStreamTypeE"
  :family audio-stream :ret :i32 :args ((stream :addr))
  (auds-count stream 1 2))

(defhook audio-set-input-gain "_ZN2nn5audio18SetInputStreamGainEPNS0_15InputStreamTypeEfNS_8TimeSpanE"
  :family audio-stream :ret :void :args ((stream :addr) (gain :f32) (fade :i64))
  (let ((s (auds-slot-of stream 1)))
    (declare (type (unsigned-byte 32) s))
    (when (< s +auds-max+)
      (setf (aref *as-gain* s) (auds-gain-sanitize gain))))
  nil)

(defhook audio-input-gain "_ZN2nn5audio18GetInputStreamGainEPKNS0_15InputStreamTypeE"
  :family audio-stream :ret :f32 :args ((stream :addr))
  (let ((s (auds-slot-of stream 1)))
    (declare (type (unsigned-byte 32) s))
    (if (< s +auds-max+) (aref *as-gain* s) 0)))

(defun auds-read-input (stream data frames)
  (declare (type (unsigned-byte 64) stream data) (type (signed-byte 32) frames))
  (when (or (<= frames 0) (= data 0)) (return-from auds-read-input 0))
  (let ((s (auds-slot-of stream 1)))
    (declare (type (unsigned-byte 32) s))
    (when (= s +auds-max+) (return-from auds-read-input 0))
    (let* ((cap (aref *as-capacity* s))
           (filled (aref *as-filled* s))
           (n (if (< frames filled) frames filled))
           (ch (aref *as-channels* s))
           (fmt (aref *as-format* s))
           (sbytes (aref *as-sample-bytes* s))
           (fbytes (* sbytes ch))
           (gain (bits-f32 (aref *as-gain* s)))
           (base (* s +auds-ring-words+)))
      (declare (type (unsigned-byte 32) cap filled n ch fmt sbytes fbytes base)
               (type single-float gain))
      (when (or (= n 0) (not (vm-mapped data (* n fbytes))))
        (return-from auds-read-input 0))
      (dotimes (i n)
        (let* ((slot (mod (+ (aref *as-head* s) i) cap))
               (x (aref *as-ring* (+ base (* slot 2))))
               (dst (+ data (* i fbytes))))
          (declare (type (unsigned-byte 32) slot) (type (signed-byte 16) x)
                   (type (unsigned-byte 64) dst))
          (dotimes (c ch)
            (auds-put-sample (+ dst (* c sbytes)) fmt x gain))))
      (setf (aref *as-head* s) (mod (+ (aref *as-head* s) n) cap)
            (aref *as-filled* s) (- filled n))
      n)))

(defhook audio-read-input "_ZN2nn5audio15ReadInputStreamEPNS0_15InputStreamTypeEPvi"
  :family audio-stream :ret :i32 :args ((stream :addr) (data :addr) (frames :i32))
  (auds-read-input stream data frames))

;;; ---- virtual audio timer wiring -----------------------------------------------------------------------------

(defun nn-audio-tick (now)
  "advance native nn::audio out and stream virtual timers up to NOW (us) (UNVERIFIED)"
  (declare (type (unsigned-byte 64) now))
  (nnaudio-out-tick now)
  (nnaudio-stream-tick now)
  nil)

(defun nn-audio-next-deadline ()
  "earliest nn::audio out or stream deadline for waited kernel events, else NO-DEADLINE (UNVERIFIED)"
  (min (nnaudio-out-next-deadline) (nnaudio-stream-next-deadline)))

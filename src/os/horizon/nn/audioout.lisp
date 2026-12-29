;;;; audioout.lisp - nn::audio's audio outs (OpenAudioOut, AppendAudioOutBuffer, ...).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/nn/audio.c and audio.hook ([SCARLETNX]). *(UNVERIFIED)*
;;;;
;;;; Implements all 18 nn-audio-out hooks directly without an audout:u session:
;;;; opens at 48 kHz 16-bit PCM (1, 2, 4, or 6 channels; else 2) named "DeviceOut",
;;;; writes the guest nn::audio::AudioOut fields, mixes appended buffers into
;;;; host audio (audio-put) paced by the virtual clock (clock-now / nn-audio-tick),
;;;; and signals the registered nn::os::SystemEvent on release, flush, and stop.

(in-package :os.horizon.nn)

(defconstant +nao-max+ 32)
(defconstant +nao-buffers+ 64)
(defconstant +nao-pool-len+ 2048)              ; (* 32 64)
(defconstant +nao-rate+ 48000)
(defconstant +nao-pcm-int16+ 2)                 ; nn::audio::SampleFormat::PcmInt16
(defconstant +nao-started+ 0)                   ; nn::audio::AudioOutState::Started
(defconstant +nao-stopped+ 1)                   ; nn::audio::AudioOutState::Stopped
(defconstant +nao-name-size+ #x100)
(defconstant +nao-buf-size+ #x28)
(defconstant +nao-vol-one+ #x3F800000)          ; 1.0f
(defconstant +nao-rc-not-found+ #x299)          ; 153-1 NotFound
(defconstant +nao-rc-operation-failed+ #x499)   ; 153-2 OperationFailed
(defconstant +nao-rc-too-many-open+ #xA99)      ; 153-5 TooManyOpen
(defconstant +nao-rc-already-open+ #x1299)      ; 153-9 AlreadyOpen

(declaim (type (simple-array (unsigned-byte 64) (32)) *nao-guest* *nao-t0* *nao-t0-frames* *nao-played*)
         (type (simple-array (unsigned-byte 8) (32)) *nao-used* *nao-started*)
         (type (simple-array (unsigned-byte 32) (32)) *nao-channels* *nao-volume* *nao-ev*
               *nao-first* *nao-nrel* *nao-nqueued* *nao-head-played*)
         (type (simple-array (unsigned-byte 64) (2048)) *nao-tag* *nao-pcm*)
         (type (simple-array (unsigned-byte 32) (2048)) *nao-frames*))
(defparameter *nao-guest* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nao-used* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nao-started* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *nao-channels* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 2))
(defparameter *nao-volume* (make-array 32 :element-type '(unsigned-byte 32) :initial-element +nao-vol-one+))
(defparameter *nao-ev* (make-array 32 :element-type '(unsigned-byte 32) :initial-element event-max))
(defparameter *nao-first* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nao-nrel* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nao-nqueued* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nao-head-played* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *nao-t0* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nao-t0-frames* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nao-played* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nao-tag* (make-array 2048 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nao-pcm* (make-array 2048 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nao-frames* (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0))

(defun nnaudio-out-reset ()
  "reset all nn::audio::AudioOut hook slots (UNVERIFIED)"
  (dotimes (s +nao-max+)
    (setf (aref *nao-guest* s) 0
          (aref *nao-used* s) 0
          (aref *nao-started* s) 0
          (aref *nao-channels* s) 2
          (aref *nao-volume* s) +nao-vol-one+
          (aref *nao-ev* s) event-max
          (aref *nao-first* s) 0
          (aref *nao-nrel* s) 0
          (aref *nao-nqueued* s) 0
          (aref *nao-head-played* s) 0
          (aref *nao-t0* s) 0
          (aref *nao-t0-frames* s) 0
          (aref *nao-played* s) 0))
  nil)

(defun nao-frames-in (us)
  "48 kHz frames elapsed in US microseconds without 64-bit overflow"
  (declare (type (unsigned-byte 64) us))
  (+ (* (floor us 1000) 48) (floor (* (mod us 1000) 48) 1000)))

(defun nao-mix-pcm (pcm ch vol-bits frame-start n)
  "emit N 48 kHz s16le frames from guest PCM at FRAME-START to host AUDIO-PUT"
  (declare (type (unsigned-byte 64) pcm) (type (unsigned-byte 32) ch vol-bits frame-start n))
  (when (and (/= pcm 0) (> n 0))
    (let ((gain (* (bits-f32 vol-bits) (bits-f32 *nn-audio-device-volume*)))
          (stride (* ch 2)))
      (declare (type single-float gain) (type (unsigned-byte 32) stride))
      (dotimes (j n)
        (let* ((base (+ pcm (* (+ frame-start j) stride)))
               (l (* gain (/ (float (sext 16 (wr16 base)) 1.0) 32768.0)))
               (r (if (= ch 1) l (* gain (/ (float (sext 16 (wr16 (+ base 2))) 1.0) 32768.0)))))
          (declare (type (unsigned-byte 64) base) (type single-float l r))
          (audio-put (max -1.0 (min 1.0 l)) (max -1.0 (min 1.0 r)))))))
  nil)
(lock-allow machine :audio-wait nao-mix-pcm :issue 5210)

(defun nao-advance (s now)
  "advance nn AudioOut slot S up to virtual time NOW (us), releasing finished buffers -> count"
  (declare (type (unsigned-byte 32) s) (type (unsigned-byte 64) now))
  (when (or (= (aref *nao-started* s) 0) (= (aref *nao-nqueued* s) 0) (< now (aref *nao-t0* s)))
    (return-from nao-advance 0))
  (when (/= *ar-dsp-busy* 0)
    (audren-wait-dsp)
    (when (or (= (aref *nao-started* s) 0) (= (aref *nao-nqueued* s) 0) (< now (aref *nao-t0* s)))
      (return-from nao-advance 0)))
  (let* ((elapsed (nao-frames-in (- now (aref *nao-t0* s))))
         (done (aref *nao-t0-frames* s))
         (avail (if (> elapsed done) (- elapsed done) 0))
         (released 0)
         (base (* s +nao-buffers+)))
    (declare (type (unsigned-byte 64) elapsed avail) (type (unsigned-byte 32) done released base))
    (loop while (> (aref *nao-nqueued* s) 0) do
      (let* ((idx (+ base (mod (+ (aref *nao-first* s) (aref *nao-nrel* s)) +nao-buffers+)))
             (hp (aref *nao-head-played* s))
             (tot (aref *nao-frames* idx))
             (left (if (< hp tot) (- tot hp) 0))
             (n (if (< avail left) avail left)))
        (declare (type (unsigned-byte 32) idx hp tot left n))
        (nao-mix-pcm (aref *nao-pcm* idx) (aref *nao-channels* s) (aref *nao-volume* s) hp n)
        (setf (aref *nao-head-played* s) (+ hp n)
              (aref *nao-t0-frames* s) (+ (aref *nao-t0-frames* s) n)
              (aref *nao-played* s) (+ (aref *nao-played* s) n))
        (setq avail (- avail n))
        (when (< (aref *nao-head-played* s) tot) (return))
        (setf (aref *nao-head-played* s) 0
              (aref *nao-nrel* s) (+ (aref *nao-nrel* s) 1)
              (aref *nao-nqueued* s) (- (aref *nao-nqueued* s) 1))
        (setq released (+ released 1))))
    (when (= (aref *nao-nqueued* s) 0)
      (setf (aref *nao-t0* s) now (aref *nao-t0-frames* s) 0))
    (when (and (> released 0) (/= (aref *nao-ev* s) event-max))
      (event-signal (aref *nao-ev* s)))
    released))

(defun nao-release-all (s)
  "release all queued buffers on AudioOut slot S -> count moved"
  (declare (type (unsigned-byte 32) s))
  (let ((n (aref *nao-nqueued* s)))
    (declare (type (unsigned-byte 32) n))
    (setf (aref *nao-nrel* s) (+ (aref *nao-nrel* s) n)
          (aref *nao-nqueued* s) 0
          (aref *nao-head-played* s) 0)
    n))

(defun nnaudio-out-tick (now)
  "advance every open nn AudioOut up to NOW (us) (UNVERIFIED)"
  (declare (type (unsigned-byte 64) now))
  (dotimes (s +nao-max+)
    (when (= (aref *nao-used* s) 1)
      (nao-advance s now)))
  nil)

(defun nnaudio-out-next-deadline ()
  "earliest buffer release deadline for a waited nn AudioOut event, else NO-DEADLINE (UNVERIFIED)"
  (let ((best no-deadline)
        (now (clock-now)))
    (declare (type (unsigned-byte 64) best now))
    (dotimes (s +nao-max+)
      (let ((ev (aref *nao-ev* s)))
        (declare (type (unsigned-byte 32) ev))
        (when (and (= (aref *nao-used* s) 1) (= (aref *nao-started* s) 1) (> (aref *nao-nqueued* s) 0)
                   (/= ev event-max) (sync-waiting-event-p ev))
          (let* ((idx (+ (* s +nao-buffers+) (mod (+ (aref *nao-first* s) (aref *nao-nrel* s)) +nao-buffers+)))
                 (hp (aref *nao-head-played* s))
                 (tot (aref *nao-frames* idx))
                 (left (if (< hp tot) (- tot hp) 0))
                 (need (+ (aref *nao-t0-frames* s) left))
                 (dl (+ (aref *nao-t0* s) (ceiling (* need 1000) 48))))
            (declare (type (unsigned-byte 32) idx hp tot left) (type (unsigned-byte 64) need dl))
            (when (< dl now) (setq dl now))
            (when (< dl best) (setq best dl))))))
    best))

(defun nao-slot-of (out)
  "slot index of guest AudioOut OUT, or +NAO-MAX+"
  (declare (type (unsigned-byte 64) out))
  (when (= out 0) (return-from nao-slot-of +nao-max+))
  (dotimes (i +nao-max+)
    (when (and (= (aref *nao-used* i) 1) (= (aref *nao-guest* i) out))
      (return-from nao-slot-of i)))
  +nao-max+)

(defun nao-find-advance (out)
  "find open slot of OUT and advance it to CLOCK-NOW -> slot or +NAO-MAX+"
  (declare (type (unsigned-byte 64) out))
  (let ((s (nao-slot-of out)))
    (declare (type (unsigned-byte 32) s))
    (when (< s +nao-max+) (nao-advance s (clock-now)))
    s))

(defun nao-put-device-out (a)
  (declare (type (unsigned-byte 64) a))
  (dotimes (i +nao-name-size+) (ww8 (+ a i) 0))
  (audio-put-name a "DeviceOut"))

(defun nao-device-out-name-ok-p (name)
  (declare (type (unsigned-byte 64) name))
  (or (= name 0) (= (wr8 name) 0)
      (and (audio-bytes-at-p name "DeviceOut") (= (wr8 (+ name 9)) 0))))

(defun nao-register-event (out event)
  "register guest SystemEvent EVENT on AudioOut OUT, reusing its kernel event if already attached"
  (declare (type (unsigned-byte 64) out event))
  (when (= event 0) (return-from nao-register-event nil))
  (let ((s (nao-find-advance out)))
    (declare (type (unsigned-byte 32) s))
    (when (= s +nao-max+) (return-from nao-register-event nil))
    (let ((ev (aref *nao-ev* s)))
      (declare (type (unsigned-byte 32) ev))
      (if (= ev event-max)
          (let ((e (hook-attach-event event)))
            (declare (type (unsigned-byte 32) e))
            (when (/= e event-max)
              (let ((s2 (nao-slot-of out)))
                (declare (type (unsigned-byte 32) s2))
                (if (and (< s2 +nao-max+) (= (aref *nao-ev* s2) event-max))
                    (setf (aref *nao-ev* s2) e)
                    (event-unref e)))))
          (let ((h (event-new-handle ev)))
            (declare (type (unsigned-byte 32) h))
            (when (/= h 0) (hook-attach-handle event h))))))
  nil)

(defun nao-open-out (out event name params off-rate off-ch off-fmt off-state off-name)
  "open a native AudioOut slot for OUT, writing guest AudioOut fields"
  (declare (type (unsigned-byte 64) out event name params)
           (type (unsigned-byte 32) off-rate off-ch off-fmt off-state off-name))
  (when (= out 0) (return-from nao-open-out +nao-rc-operation-failed+))
  (unless (nao-device-out-name-ok-p name)
    (return-from nao-open-out +nao-rc-not-found+))
  (when (< (nao-slot-of out) +nao-max+)
    (return-from nao-open-out +nao-rc-already-open+))
  (let ((slot +nao-max+))
    (declare (type (unsigned-byte 32) slot))
    (dotimes (i +nao-max+)
      (when (and (= slot +nao-max+) (= (aref *nao-used* i) 0)) (setq slot i)))
    (when (= slot +nao-max+)
      (return-from nao-open-out +nao-rc-too-many-open+))
    (let* ((req-ch (if (/= params 0) (wr16 (+ params 4)) 0))
           (ch (case req-ch ((1 2 4 6) req-ch) (otherwise 2))))
      (declare (type (unsigned-byte 32) req-ch ch))
      (setf (aref *nao-guest* slot) out
            (aref *nao-used* slot) 1
            (aref *nao-started* slot) 0
            (aref *nao-channels* slot) ch
            (aref *nao-volume* slot) +nao-vol-one+
            (aref *nao-ev* slot) event-max
            (aref *nao-first* slot) 0
            (aref *nao-nrel* slot) 0
            (aref *nao-nqueued* slot) 0
            (aref *nao-head-played* slot) 0
            (aref *nao-t0* slot) 0
            (aref *nao-t0-frames* slot) 0
            (aref *nao-played* slot) 0)
      (ww32 (+ out off-rate) +nao-rate+)
      (ww32 (+ out off-ch) ch)
      (ww32 (+ out off-fmt) +nao-pcm-int16+)
      (ww32 (+ out off-state) +nao-stopped+)
      (nao-put-device-out (+ out off-name))
      (when (/= event 0) (nao-register-event out event))
      0)))

(defhook nnaudio-open-out "_ZN2nn5audio12OpenAudioOutEPNS0_8AudioOutEPKcRKNS0_17AudioOutParameterE"
  :family nn-audio-out :ret :u32 :args ((out :addr) (name :addr) (params :addr))
  :layouts ((nn-audio-audio-out 0))
  (nao-open-out out 0 name params
                (field nn-audio-audio-out sample-rate)
                (field nn-audio-audio-out channel-count)
                (field nn-audio-audio-out sample-format)
                (field nn-audio-audio-out state)
                (field nn-audio-audio-out name)))

(defhook nnaudio-open-out-event "_ZN2nn5audio12OpenAudioOutEPNS0_8AudioOutEPNS_2os11SystemEventEPKcRKNS0_17AudioOutParameterE"
  :family nn-audio-out :ret :u32 :args ((out :addr) (event :addr) (name :addr) (params :addr))
  :layouts ((nn-audio-audio-out 0))
  (nao-open-out out event name params
                (field nn-audio-audio-out sample-rate)
                (field nn-audio-audio-out channel-count)
                (field nn-audio-audio-out sample-format)
                (field nn-audio-audio-out state)
                (field nn-audio-audio-out name)))

(defhook nnaudio-open-default-out "_ZN2nn5audio19OpenDefaultAudioOutEPNS0_8AudioOutERKNS0_17AudioOutParameterE"
  :family nn-audio-out :ret :u32 :args ((out :addr) (params :addr))
  :layouts ((nn-audio-audio-out 0))
  (nao-open-out out 0 0 params
                (field nn-audio-audio-out sample-rate)
                (field nn-audio-audio-out channel-count)
                (field nn-audio-audio-out sample-format)
                (field nn-audio-audio-out state)
                (field nn-audio-audio-out name)))

(defhook nnaudio-open-default-out-event "_ZN2nn5audio19OpenDefaultAudioOutEPNS0_8AudioOutEPNS_2os11SystemEventERKNS0_17AudioOutParameterE"
  :family nn-audio-out :ret :u32 :args ((out :addr) (event :addr) (params :addr))
  :layouts ((nn-audio-audio-out 0))
  (nao-open-out out event 0 params
                (field nn-audio-audio-out sample-rate)
                (field nn-audio-audio-out channel-count)
                (field nn-audio-audio-out sample-format)
                (field nn-audio-audio-out state)
                (field nn-audio-audio-out name)))

(defhook nnaudio-close-out "_ZN2nn5audio13CloseAudioOutEPNS0_8AudioOutE"
  :family nn-audio-out :ret :void :args ((out :addr))
  :layouts ((nn-audio-audio-out 0))
  (let ((s (nao-find-advance out)))
    (declare (type (unsigned-byte 32) s))
    (when (< s +nao-max+)
      (let ((ev (aref *nao-ev* s)))
        (declare (type (unsigned-byte 32) ev))
        (setf (aref *nao-guest* s) 0
              (aref *nao-used* s) 0
              (aref *nao-started* s) 0
              (aref *nao-nrel* s) 0
              (aref *nao-nqueued* s) 0
              (aref *nao-head-played* s) 0
              (aref *nao-ev* s) event-max)
        (ww32 (+ out (field nn-audio-audio-out state)) +nao-stopped+)
        (when (/= ev event-max) (event-unref ev)))))
  nil)

(defhook nnaudio-list-outs "_ZN2nn5audio13ListAudioOutsEPNS0_12AudioOutInfoEi"
  :family nn-audio-out :ret :i32 :args ((infos :addr) (count :i32))
  :a32 1
  (if (or (= infos 0) (< count 1))
      0
      (progn (nao-put-device-out infos) 1)))

(defhook nnaudio-get-out-state "_ZN2nn5audio16GetAudioOutStateEPKNS0_8AudioOutE"
  :family nn-audio-out :ret :u32 :args ((out :addr))
  :layouts ((nn-audio-audio-out 0))
  (let ((s (nao-find-advance out)))
    (declare (type (unsigned-byte 32) s))
    (if (< s +nao-max+)
        (if (= (aref *nao-started* s) 1) +nao-started+ +nao-stopped+)
        (if (/= out 0) (wr32 (+ out (field nn-audio-audio-out state))) +nao-stopped+))))

(defhook nnaudio-start-out "_ZN2nn5audio13StartAudioOutEPNS0_8AudioOutE"
  :family nn-audio-out :ret :u32 :args ((out :addr))
  :a32 1
  (let ((s (nao-find-advance out)))
    (declare (type (unsigned-byte 32) s))
    (if (or (= s +nao-max+) (= (aref *nao-started* s) 1))
        +nao-rc-operation-failed+
        (progn
          (setf (aref *nao-started* s) 1
                (aref *nao-t0* s) (clock-now)
                (aref *nao-t0-frames* s) 0)
          0))))

(defhook nnaudio-stop-out "_ZN2nn5audio12StopAudioOutEPNS0_8AudioOutE"
  :family nn-audio-out :ret :void :args ((out :addr))
  :a32 1
  (let ((s (nao-find-advance out)))
    (declare (type (unsigned-byte 32) s))
    (when (and (< s +nao-max+) (= (aref *nao-started* s) 1))
      (setf (aref *nao-started* s) 0)
      (nao-release-all s)
      (when (/= (aref *nao-ev* s) event-max)
        (event-signal (aref *nao-ev* s)))))
  nil)

(defhook nnaudio-register-buffer-event "_ZN2nn5audio19RegisterBufferEventEPNS0_8AudioOutEPNS_2os11SystemEventE"
  :family nn-audio-out :ret :void :args ((out :addr) (event :addr))
  :a32 1
  (nao-register-event out event)
  nil)

(defun nao-append-buffer (out buffer)
  (declare (type (unsigned-byte 64) out buffer))
  (when (or (= buffer 0) (not (vm-mapped buffer +nao-buf-size+)))
    (return-from nao-append-buffer 0))
  (let ((s (nao-find-advance out)))
    (declare (type (unsigned-byte 32) s))
    (when (or (= s +nao-max+) (>= (+ (aref *nao-nrel* s) (aref *nao-nqueued* s)) +nao-buffers+))
      (return-from nao-append-buffer 0))
    (let* ((now (clock-now))
           (samples (wr64 (+ buffer 8)))
           (cap (wr64 (+ buffer 16)))
           (dsize (wr64 (+ buffer 24)))
           (ch (aref *nao-channels* s))
           (dsize32 (if (< dsize #xFFFFFFFF) dsize #xFFFFFFFF))
           (frames (floor dsize32 (* ch 2)))
           (idx (+ (* s +nao-buffers+) (mod (+ (aref *nao-first* s) (aref *nao-nrel* s) (aref *nao-nqueued* s))
                                            +nao-buffers+)))
           (pcm-bytes (* frames ch 2))
           (pcm 0))
      (declare (type (unsigned-byte 64) now samples cap dsize dsize32 pcm)
               (type (unsigned-byte 32) ch frames idx pcm-bytes))
      (when (and (= (aref *nao-started* s) 1) (= (aref *nao-nqueued* s) 0))
        (setf (aref *nao-t0* s) now (aref *nao-t0-frames* s) 0))
      (when (and (/= samples 0) (> frames 0) (<= dsize #xFFFFFFFF) (<= dsize cap) (vm-mapped samples pcm-bytes))
        (setq pcm samples))
      (setf (aref *nao-tag* idx) buffer
            (aref *nao-frames* idx) frames
            (aref *nao-pcm* idx) pcm
            (aref *nao-nqueued* s) (+ (aref *nao-nqueued* s) 1))
      (when (= (aref *nao-started* s) 1) (nao-advance s now))
      1)))

(defhook nnaudio-append-out-buffer "_ZN2nn5audio20AppendAudioOutBufferEPNS0_8AudioOutEPNS0_14AudioOutBufferE"
  :family nn-audio-out :ret :bool :args ((out :addr) (buffer :addr))
  :a32 1
  (nao-append-buffer out buffer))

(defhook nnaudio-get-released-out-buffer "_ZN2nn5audio25GetReleasedAudioOutBufferEPNS0_8AudioOutE"
  :family nn-audio-out :ret :addr :args ((out :addr))
  :a32 1
  (let ((s (nao-find-advance out)))
    (declare (type (unsigned-byte 32) s))
    (if (and (< s +nao-max+) (> (aref *nao-nrel* s) 0))
        (let ((buf (aref *nao-tag* (+ (* s +nao-buffers+) (aref *nao-first* s)))))
          (declare (type (unsigned-byte 64) buf))
          (setf (aref *nao-first* s) (mod (+ (aref *nao-first* s) 1) +nao-buffers+)
                (aref *nao-nrel* s) (- (aref *nao-nrel* s) 1))
          buf)
        0)))

(defhook nnaudio-contains-out-buffer "_ZN2nn5audio22ContainsAudioOutBufferEPKNS0_8AudioOutEPKNS0_14AudioOutBufferE"
  :family nn-audio-out :ret :bool :args ((out :addr) (buffer :addr))
  :a32 1
  (let ((s (nao-find-advance out))
        (found 0))
    (declare (type (unsigned-byte 32) s found))
    (when (< s +nao-max+)
      (let ((total (+ (aref *nao-nrel* s) (aref *nao-nqueued* s)))
            (base (* s +nao-buffers+)))
        (declare (type (unsigned-byte 32) total base))
        (dotimes (i total)
          (when (= (aref *nao-tag* (+ base (mod (+ (aref *nao-first* s) i) +nao-buffers+))) buffer)
            (setq found 1)))))
    found))

(defhook nnaudio-get-out-buffer-count "_ZN2nn5audio22GetAudioOutBufferCountEPKNS0_8AudioOutE"
  :family nn-audio-out :ret :i32 :args ((out :addr))
  :a32 1
  (let ((s (nao-find-advance out)))
    (declare (type (unsigned-byte 32) s))
    (if (< s +nao-max+) (aref *nao-nqueued* s) 0)))

(defhook nnaudio-get-out-played-sample-count "_ZN2nn5audio28GetAudioOutPlayedSampleCountEPKNS0_8AudioOutE"
  :family nn-audio-out :ret :i64 :args ((out :addr))
  :a32 1
  (let ((s (nao-find-advance out)))
    (declare (type (unsigned-byte 32) s))
    (if (< s +nao-max+) (aref *nao-played* s) 0)))

(defhook nnaudio-flush-out-buffers "_ZN2nn5audio20FlushAudioOutBuffersEPNS0_8AudioOutE"
  :family nn-audio-out :ret :bool :args ((out :addr))
  :a32 1
  (let ((s (nao-find-advance out)))
    (declare (type (unsigned-byte 32) s))
    (if (and (< s +nao-max+) (= (aref *nao-started* s) 1))
        (progn
          (when (and (/= (nao-release-all s) 0) (/= (aref *nao-ev* s) event-max))
            (event-signal (aref *nao-ev* s)))
          (setf (aref *nao-t0* s) (clock-now) (aref *nao-t0-frames* s) 0)
          1)
        0)))

(defhook nnaudio-set-out-volume "_ZN2nn5audio17SetAudioOutVolumeEPNS0_8AudioOutEf"
  :family nn-audio-out :ret :void :args ((out :addr) (volume :f32))
  :a32 1
  (let ((s (nao-find-advance out)))
    (declare (type (unsigned-byte 32) s))
    (when (< s +nao-max+)
      (setf (aref *nao-volume* s) volume)))
  nil)

(defhook nnaudio-get-out-volume "_ZN2nn5audio17GetAudioOutVolumeEPKNS0_8AudioOutE"
  :family nn-audio-out :ret :f32 :args ((out :addr))
  :a32 1
  (let ((s (nao-find-advance out)))
    (declare (type (unsigned-byte 32) s))
    (if (< s +nao-max+) (aref *nao-volume* s) +nao-vol-one+)))

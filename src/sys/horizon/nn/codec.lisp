;;;; codec.lisp - nn::codec's hwacod HardwareOpusDecoderManager and decoders.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/nn/codec.c (hwacod) and its codec.hook ([SCARLETNX]).
;;;;
;;;; Switch 2 SDKs run HardwareOpusDecoderManager tasks asynchronously on the
;;;; DSP. Each packet is decoded here through lib.opus when enqueued and held
;;;; in a fixed decoder request ring; Execute completes all waiting requests
;;;; of the manager's decoders and signals its attached SystemEventType;
;;;; Dequeue copies the oldest completed request's interleaved PCM. Decoders
;;;; not initialized through hwacod fall back to their own code on reset and
;;;; finalize. UNVERIFIED.

(in-package :sys.horizon.nn)

(defconstant +codec-managers+ 8)
(defconstant +codec-decoders+ 128)
(defconstant +codec-opus-pool+ 32)
(defconstant +codec-opus-none+ #xFFFFFFFF)
(defconstant +codec-requests+ 64)
(defconstant +codec-dec-requests+ 8192)                ; (* +codec-decoders+ +codec-requests+)
(defconstant +codec-max-samples+ 5760)                 ; 120 ms at 48 kHz
(defconstant +codec-pcm-stride+ 11520)                 ; (* +codec-max-samples+ 2) stereo i16 words
(defconstant +codec-pcm-buffers+ 256)
(defconstant +codec-pcm-pool-words+ 2949120)           ; (* +codec-pcm-buffers+ +codec-pcm-stride+)
(defconstant +codec-pcm-none+ #xFFFFFFFF)
(defconstant +codec-free-buffers+ 256)
(defconstant +codec-failed+ #x1EE6F)                   ; 111-123: codec's error on refused hwacod calls
(defconstant +codec-pcm-scratch+ (+ +hook-base+ #x10000)) ; unused gap past 64 KiB hook trampolines, below +shm-base+

(declaim (type (simple-array (unsigned-byte 64) (8)) *cod-mgr-guest*)
         (type (simple-array (unsigned-byte 32) (8)) *cod-mgr-ev*)
         (type (simple-array opus-dec (32)) *cod-opus*)
         (type (simple-array (unsigned-byte 8) (32)) *cod-opus-used*)
         (type (simple-array (unsigned-byte 64) (128)) *cod-guest* *cod-mgr*)
         (type (simple-array (unsigned-byte 32) (128)) *cod-opus-slot* *cod-rate* *cod-channels* *cod-frame*
               *cod-head* *cod-completed* *cod-waiting*)
         (type (simple-array (unsigned-byte 8) (128)) *cod-used* *cod-reset* *cod-tried*)
         (type (simple-array (unsigned-byte 32) (8192)) *cod-req-samples* *cod-req-pcm*)
         (type (simple-array (unsigned-byte 16) (2949120)) *cod-pcm-pool*)
         (type (simple-array (unsigned-byte 8) (256)) *cod-pcm-used*)
         (type (unsigned-byte 8) *cod-refused-said* *cod-full-said*))

(defparameter *cod-mgr-guest* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *cod-mgr-ev* (make-array 8 :element-type '(unsigned-byte 32) :initial-element event-max))
(defparameter *cod-opus*
  (let ((v (make-array 32))) (dotimes (i 32 v) (setf (aref v i) (make-opus-dec)))))
(defparameter *cod-opus-used* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *cod-guest* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *cod-mgr* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *cod-opus-slot* (make-array 128 :element-type '(unsigned-byte 32) :initial-element +codec-opus-none+))
(defparameter *cod-rate* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cod-channels* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cod-frame* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cod-head* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cod-completed* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cod-waiting* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cod-used* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *cod-reset* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *cod-tried* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *cod-req-samples* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *cod-req-pcm* (make-array 8192 :element-type '(unsigned-byte 32) :initial-element +codec-pcm-none+))
(defparameter *cod-pcm-pool* (make-array 2949120 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *cod-pcm-used* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *cod-refused-said* 0)
(defparameter *cod-full-said* 0)

(defun cod-drop-requests (slot)
  "free all waiting and completed decode requests for decoder SLOT"
  (declare (type (unsigned-byte 32) slot))
  (let ((base (* slot +codec-requests+)))
    (declare (type (unsigned-byte 32) base))
    (dotimes (i +codec-requests+)
      (let* ((ri (+ base i))
             (pb (aref *cod-req-pcm* ri)))
        (declare (type (unsigned-byte 32) ri pb))
        (when (< pb +codec-pcm-buffers+)
          (setf (aref *cod-pcm-used* pb) 0))
        (setf (aref *cod-req-pcm* ri) +codec-pcm-none+
              (aref *cod-req-samples* ri) 0)))
    (setf (aref *cod-head* slot) 0
          (aref *cod-completed* slot) 0
          (aref *cod-waiting* slot) 0))
  nil)

(defun cod-free-decoder (slot)
  "release decoder SLOT and return its opus decoder and request buffers to the pool"
  (declare (type (unsigned-byte 32) slot))
  (when (= (aref *cod-used* slot) 1)
    (let ((oi (aref *cod-opus-slot* slot)))
      (declare (type (unsigned-byte 32) oi))
      (when (< oi +codec-opus-pool+)
        (setf (aref *cod-opus-used* oi) 0)))
    (cod-drop-requests slot)
    (setf (aref *cod-used* slot) 0
          (aref *cod-guest* slot) 0
          (aref *cod-mgr* slot) 0
          (aref *cod-opus-slot* slot) +codec-opus-none+
          (aref *cod-tried* slot) 0
          (aref *cod-reset* slot) 0))
  nil)

(defun codec-reset ()
  "reset all nn::codec hwacod managers, decoders, and request buffers"
  (dotimes (i +codec-managers+)
    (let ((e (aref *cod-mgr-ev* i)))
      (declare (type (unsigned-byte 32) e))
      (when (/= e event-max) (event-unref e))
      (setf (aref *cod-mgr-guest* i) 0 (aref *cod-mgr-ev* i) event-max)))
  (dotimes (i +codec-decoders+) (cod-free-decoder i))
  (dotimes (i +codec-opus-pool+) (setf (aref *cod-opus-used* i) 0))
  (dotimes (i +codec-pcm-buffers+) (setf (aref *cod-pcm-used* i) 0))
  (setq *cod-refused-said* 0 *cod-full-said* 0)
  nil)

(defun cod-mgr-find (guest)
  (declare (type (unsigned-byte 64) guest))
  (dotimes (i +codec-managers+ +codec-managers+)
    (when (= (aref *cod-mgr-guest* i) guest) (return i))))

(defun cod-decoder-find (guest)
  (declare (type (unsigned-byte 64) guest))
  (dotimes (i +codec-decoders+ +codec-decoders+)
    (when (and (= (aref *cod-used* i) 1) (= (aref *cod-guest* i) guest)) (return i))))

(defun cod-pcm-alloc ()
  (dotimes (i +codec-pcm-buffers+ +codec-pcm-buffers+)
    (when (= (aref *cod-pcm-used* i) 0)
      (setf (aref *cod-pcm-used* i) 1)
      (return i))))

(defun cod-opus-alloc (rate channels)
  (declare (type (unsigned-byte 32) rate channels))
  (dotimes (i +codec-opus-pool+ +codec-opus-none+)
    (when (= (aref *cod-opus-used* i) 0)
      (if (= (opus-init (aref *cod-opus* i) rate channels) opus-ok)
          (progn (setf (aref *cod-opus-used* i) 1) (return i))
          (return +codec-opus-none+)))))

(defun cod-mgr-init (manager event decoders buffers)
  "initialize hwacod manager slot for MANAGER and attach kernel event to EVENT -> result (UNVERIFIED)"
  (declare (type (unsigned-byte 64) manager event) (type (signed-byte 32) decoders buffers))
  (declare (ignorable decoders buffers))
  (when (= manager 0) (return-from cod-mgr-init +codec-failed+))
  (let ((mi (cod-mgr-find manager)))
    (declare (type (unsigned-byte 32) mi))
    (when (= mi +codec-managers+) (setq mi (cod-mgr-find 0)))
    (when (= mi +codec-managers+)
      (say 1 "codec: no room for another hardware Opus decoder manager")
      (return-from cod-mgr-init +codec-failed+))
    (when (/= (aref *cod-mgr-ev* mi) event-max)
      (event-unref (aref *cod-mgr-ev* mi))
      (setf (aref *cod-mgr-ev* mi) event-max))
    (setf (aref *cod-mgr-guest* mi) manager)
    (let ((e (hook-attach-event event)))
      (declare (type (unsigned-byte 32) e))
      (when (= e event-max)
        (say 1 "codec: SDK exports no AttachReadableHandleToSystemEvent for hwopus manager")
        (setf (aref *cod-mgr-guest* mi) 0)
        (return-from cod-mgr-init +codec-failed+))
      (setf (aref *cod-mgr-ev* mi) e))
    0))

(defun cod-dec-init (decoder rate channels frame manager)
  "initialize hwacod decoder DECODER under MANAGER -> result (UNVERIFIED)"
  (declare (type (unsigned-byte 64) decoder manager)
           (type (signed-byte 32) rate channels)
           (type (signed-byte 64) frame))
  (when (or (= decoder 0) (<= rate 0) (< channels 1) (> channels 2))
    (return-from cod-dec-init +codec-failed+))
  (let ((slot (cod-decoder-find decoder)))
    (declare (type (unsigned-byte 32) slot))
    (when (< slot +codec-decoders+) (cod-free-decoder slot))
    (when (= slot +codec-decoders+)
      (dotimes (i +codec-decoders+)
        (when (and (= slot +codec-decoders+) (= (aref *cod-used* i) 0)) (setq slot i))))
    (when (= slot +codec-decoders+)
      (when (< *cod-full-said* 4)
        (setq *cod-full-said* (+ *cod-full-said* 1))
        (say 1 "codec: more than " (udec +codec-decoders+) " hardware Opus decoders"))
      (return-from cod-dec-init +codec-failed+))
    (let* ((ur rate)
           (f (if (> frame 0)
                  (let ((uf frame))
                    (declare (type (unsigned-byte 64) uf))
                    (floor (* ur uf) 1000000000))
                  (floor ur 50)))
           (frame-samples (if (or (= f 0) (> f +codec-max-samples+)) (floor ur 50) f)))
      (declare (type (unsigned-byte 64) ur f) (type (unsigned-byte 32) frame-samples))
      (setf (aref *cod-used* slot) 1
            (aref *cod-guest* slot) decoder
            (aref *cod-mgr* slot) manager
            (aref *cod-opus-slot* slot) +codec-opus-none+
            (aref *cod-rate* slot) ur
            (aref *cod-channels* slot) channels
            (aref *cod-frame* slot) frame-samples
            (aref *cod-head* slot) 0
            (aref *cod-completed* slot) 0
            (aref *cod-waiting* slot) 0
            (aref *cod-reset* slot) 0
            (aref *cod-tried* slot) 0))
    0))

(defun cod-dec-enqueue (decoder consumed data size)
  "decode one packet (with 8-byte BE header) into DECODER's waiting queue -> result (UNVERIFIED)"
  (declare (type (unsigned-byte 64) decoder consumed data size))
  (let ((slot (cod-decoder-find decoder)))
    (declare (type (unsigned-byte 32) slot))
    (when (= slot +codec-decoders+) (return-from cod-dec-enqueue +codec-failed+))
    (let ((used-reqs (+ (aref *cod-completed* slot) (aref *cod-waiting* slot))))
      (declare (type (unsigned-byte 32) used-reqs))
      (when (>= used-reqs +codec-requests+) (return-from cod-dec-enqueue +codec-failed+))
      (when (= (aref *cod-tried* slot) 0)
        (setf (aref *cod-tried* slot) 1
              (aref *cod-opus-slot* slot) (cod-opus-alloc (aref *cod-rate* slot) (aref *cod-channels* slot))))
      (let ((oi (aref *cod-opus-slot* slot))
            (rate (aref *cod-rate* slot))
            (channels (aref *cod-channels* slot))
            (samples 0))
        (declare (type (unsigned-byte 32) oi rate channels samples))
        (when (and (< oi +codec-opus-pool+) (/= data 0) (>= size 8))
          (let ((pkt-size (logior (ash (wr8 data) 24) (ash (wr8 (+ data 1)) 16)
                                  (ash (wr8 (+ data 2)) 8) (wr8 (+ data 3))))
                (pkt (+ data 8)))
            (declare (type (unsigned-byte 32) pkt-size) (type (unsigned-byte 64) pkt))
            (when (and (> pkt-size 0) (<= pkt-size (- size 8)))
              (let ((want (opus-samples pkt pkt-size rate)))
                (declare (type (unsigned-byte 32) want))
                (when (and (> want 0) (<= want +codec-max-samples+))
                  (let ((dec (aref *cod-opus* oi)))
                    (when (/= (aref *cod-reset* slot) 0) (opus-reset dec))
                    (let ((got (opus-decode dec pkt pkt-size +codec-pcm-scratch+ want)))
                      (declare (type (signed-byte 32) got))
                      (when (> got 0) (setq samples got)))))))))
        (setf (aref *cod-reset* slot) 0)
        (let* ((q (mod (+ (aref *cod-head* slot) used-reqs) +codec-requests+))
               (ri (+ (* slot +codec-requests+) q)))
          (declare (type (unsigned-byte 32) q ri))
          (if (= samples 0)
              (progn
                (setq samples (aref *cod-frame* slot))
                (setf (aref *cod-req-pcm* ri) +codec-pcm-none+)
                (when (< *cod-refused-said* 8)
                  (setq *cod-refused-said* (+ *cod-refused-said* 1))
                  (say 1 "codec: refused packet of " (udec size) " bytes -> " (udec samples) " samples of silence")))
              (let ((pb (cod-pcm-alloc)))
                (declare (type (unsigned-byte 32) pb))
                (when (>= pb +codec-pcm-buffers+) (return-from cod-dec-enqueue +codec-failed+))
                (let ((words (* samples channels))
                      (base (* pb +codec-pcm-stride+)))
                  (declare (type (unsigned-byte 32) words base))
                  (dotimes (i words)
                    (setf (aref *cod-pcm-pool* (+ base i)) (wr16 (+ +codec-pcm-scratch+ (* i 2))))))
                (setf (aref *cod-req-pcm* ri) pb)))
          (setf (aref *cod-req-samples* ri) samples
                (aref *cod-waiting* slot) (+ (aref *cod-waiting* slot) 1))))
      (when (/= consumed 0) (ww64 consumed size))
      0)))

(defun cod-dec-dequeue (decoder samples-out out size)
  "copy the oldest completed request's interleaved PCM from DECODER -> result (UNVERIFIED)"
  (declare (type (unsigned-byte 64) decoder samples-out out size))
  (let ((slot (cod-decoder-find decoder)))
    (declare (type (unsigned-byte 32) slot))
    (when (= slot +codec-decoders+)
      (when (/= samples-out 0) (ww32 samples-out 0))
      (return-from cod-dec-dequeue +codec-failed+))
    (let ((n 0))
      (declare (type (unsigned-byte 32) n))
      (when (> (aref *cod-completed* slot) 0)
        (let* ((head (aref *cod-head* slot))
               (ri (+ (* slot +codec-requests+) head))
               (channels (aref *cod-channels* slot))
               (pb (aref *cod-req-pcm* ri))
               (max-samples (floor size (* channels 2))))
          (declare (type (unsigned-byte 32) head ri channels pb) (type (unsigned-byte 64) max-samples))
          (setq n (aref *cod-req-samples* ri))
          (when (> n max-samples) (setq n max-samples))
          (let ((words (* n channels)))
            (declare (type (unsigned-byte 32) words))
            (when (/= out 0)
              (if (< pb +codec-pcm-buffers+)
                  (let ((base (* pb +codec-pcm-stride+)))
                    (declare (type (unsigned-byte 32) base))
                    (dotimes (i words)
                      (ww16 (+ out (* i 2)) (aref *cod-pcm-pool* (+ base i)))))
                  (dotimes (i words)
                    (ww16 (+ out (* i 2)) 0)))))
          (when (< pb +codec-pcm-buffers+)
            (setf (aref *cod-pcm-used* pb) 0))
          (setf (aref *cod-req-pcm* ri) +codec-pcm-none+
                (aref *cod-req-samples* ri) 0
                (aref *cod-head* slot) (mod (+ head 1) +codec-requests+)
                (aref *cod-completed* slot) (- (aref *cod-completed* slot) 1))))
      (when (/= samples-out 0) (ww32 samples-out n))
      0)))

;; rounded up to a 4 KiB page as every Horizon SDK does ([SCARLETNX] nn/codec.c, WORK_PAGE)
(defhook codec-manager-work-size "_ZN2nn5codec43GetHardwareOpusDecoderManagerWorkBufferSizeEiiNS_8TimeSpanEii"
  :family codec :ret :u64 :args ((rate :i32) (channels :i32) (frame :i64) (decoders :i32) (buffers :i32))
  (let* ((nd (if (> decoders 0) decoders 1))
         (nb (if (> buffers 0) buffers 1))
         (raw (+ #x10000 (* nd #x1000) (* nb #x100))))
    (declare (type (unsigned-byte 64) nd nb raw))
    (logand (+ raw #xFFF) (lognot #xFFF))))

(defhook codec-manager-init "_ZN2nn5codec36InitializeHardwareOpusDecoderManagerEPNS0_30HardwareOpusDecoderManagerTypeEPNS_2os15SystemEventTypeEiiNS_8TimeSpanEiiPvm"
  :family codec :ret :u32
  :args ((manager :addr) (event :addr) (rate :i32) (channels :i32) (frame :i64) (decoders :i32) (buffers :i32) (work :addr))
  (cod-mgr-init manager event decoders buffers))

(defhook codec-manager-finalize "_ZN2nn5codec34FinalizeHardwareOpusDecoderManagerEPNS0_30HardwareOpusDecoderManagerTypeE"
  :family codec :ret :void :args ((manager :addr))
  (let ((mi (cod-mgr-find manager)))
    (declare (type (unsigned-byte 32) mi))
    (when (< mi +codec-managers+)
      (let ((e (aref *cod-mgr-ev* mi)))
        (declare (type (unsigned-byte 32) e))
        (when (/= e event-max) (event-unref e)))
      (setf (aref *cod-mgr-guest* mi) 0 (aref *cod-mgr-ev* mi) event-max))))

(defhook codec-manager-execute "_ZN2nn5codec34ExecuteHardwareOpusDecoderDecodingEPNS0_30HardwareOpusDecoderManagerTypeE"
  :family codec :ret :u32 :args ((manager :addr))
  (dotimes (i +codec-decoders+)
    (when (and (= (aref *cod-used* i) 1) (= (aref *cod-mgr* i) manager))
      (setf (aref *cod-completed* i) (+ (aref *cod-completed* i) (aref *cod-waiting* i))
            (aref *cod-waiting* i) 0)))
  (let ((mi (cod-mgr-find manager)))
    (declare (type (unsigned-byte 32) mi))
    (when (< mi +codec-managers+)
      (let ((e (aref *cod-mgr-ev* mi)))
        (declare (type (unsigned-byte 32) e))
        (when (/= e event-max) (event-signal e)))))
  0)

(defhook codec-manager-free-buffers "_ZN2nn5codec46GetHardwareOpusDecoderManagerFreeIoBufferCountEPKNS0_30HardwareOpusDecoderManagerTypeE"
  :family codec :ret :i32 :args ((manager :addr))
  +codec-free-buffers+)

(defhook codec-decoder-init "_ZN2nn5codec29InitializeHardwareOpusDecoderEPNS0_23HardwareOpusDecoderTypeEiiNS_8TimeSpanEPNS0_30HardwareOpusDecoderManagerTypeE"
  :family codec :ret :u32 :args ((decoder :addr) (rate :i32) (channels :i32) (frame :i64) (manager :addr))
  (cod-dec-init decoder rate channels frame manager))

(defhook codec-decoder-finalize "_ZN2nn5codec27FinalizeHardwareOpusDecoderEPNS0_23HardwareOpusDecoderTypeE"
  :family codec :ret :void :args ((decoder :addr))
  :a32 1
  (let ((slot (cod-decoder-find decoder)))
    (declare (type (unsigned-byte 32) slot))
    (if (< slot +codec-decoders+)
        (cod-free-decoder slot)
        (hook-original cpu))))

(defhook codec-decoder-reset "_ZN2nn5codec24ResetHardwareOpusDecoderEPNS0_23HardwareOpusDecoderTypeE"
  :family codec :ret :void :args ((decoder :addr))
  :a32 1
  (let ((slot (cod-decoder-find decoder)))
    (declare (type (unsigned-byte 32) slot))
    (if (< slot +codec-decoders+)
        (progn (cod-drop-requests slot) (setf (aref *cod-reset* slot) 1))
        (hook-original cpu))))

(defhook codec-decoder-enqueue "_ZN2nn5codec36EnqueueOpusDataToHardwareOpusDecoderEPNS0_23HardwareOpusDecoderTypeEPmPKvm"
  :family codec :ret :u32 :args ((decoder :addr) (consumed :addr) (data :addr) (size :u64))
  (cod-dec-enqueue decoder consumed data size))

(defhook codec-decoder-dequeue "_ZN2nn5codec48DequeuePcmInterleavedDataFromHardwareOpusDecoderEPNS0_23HardwareOpusDecoderTypeEPiPsm"
  :family codec :ret :u32 :args ((decoder :addr) (samples :addr) (out :addr) (size :u64))
  (cod-dec-dequeue decoder samples out size))

(defhook codec-decoder-waiting "_ZN2nn5codec47GetHardwareOpusDecoderWaitingDecodeRequestCountEPKNS0_23HardwareOpusDecoderTypeE"
  :family codec :ret :i32 :args ((decoder :addr))
  (let ((slot (cod-decoder-find decoder)))
    (declare (type (unsigned-byte 32) slot))
    (if (< slot +codec-decoders+) (aref *cod-waiting* slot) 0)))

(defhook codec-decoder-executing "_ZN2nn5codec49GetHardwareOpusDecoderExecutingDecodeRequestCountEPKNS0_23HardwareOpusDecoderTypeE"
  :family codec :ret :i32 :args ((decoder :addr))
  0)

(defhook codec-decoder-completed "_ZN2nn5codec49GetHardwareOpusDecoderCompletedDecodeRequestCountEPKNS0_23HardwareOpusDecoderTypeE"
  :family codec :ret :i32 :args ((decoder :addr))
  (let ((slot (cod-decoder-find decoder)))
    (declare (type (unsigned-byte 32) slot))
    (if (< slot +codec-decoders+) (aref *cod-completed* slot) 0)))

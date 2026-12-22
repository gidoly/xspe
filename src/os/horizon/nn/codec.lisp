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

(in-package :os.horizon.nn)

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

(defconstant +opus-broken-data+ 4)                      ; nn::codec::OpusResult
(defconstant +opus-short-input+ 6)
(defconstant +opus-short-output+ 7)
(defconstant +opus-out-of-resource+ 8)
(defconstant +opus-header+ 8)
(defconstant +opus-work-page+ #x1000)
(defconstant +opus-class-type+ 8)                       ; struct offset inside class from SDK 5

(declaim (type (simple-array (unsigned-byte 64) (24)) *hwopus-nn-guest*)
         (type (simple-array (unsigned-byte 8) (24)) *hwopus-nn-reset-off* *hwopus-nn-reset-pend*)
         (type (unsigned-byte 8) *hwopus-nn-said*))
(defparameter *hwopus-nn-guest* (make-array 24 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *hwopus-nn-reset-off* (make-array 24 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *hwopus-nn-reset-pend* (make-array 24 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *hwopus-nn-said* 0)

(defun hwopus-nn-find (guest)
  "hwopus pool slot for guest object GUEST, or HWOPUS-MAX-DECODERS when not open"
  (declare (type (unsigned-byte 64) guest))
  (if (= guest 0)
      hwopus-max-decoders
      (dotimes (i hwopus-max-decoders hwopus-max-decoders)
        (when (= (aref *hwopus-nn-guest* i) guest) (return i)))))

(defun hwopus-nn-word-put (word addr value)
  (declare (type (unsigned-byte 32) word) (type (unsigned-byte 64) addr value))
  (if (= word 4)
      (ww32 addr (ldb (byte 32 0) value))
      (ww64 addr value))
  nil)

(defun hwopus-nn-open (guest rate channels streams stereo-streams map-ea multi
                       obj-off flag rate-off ch-off streams-off stereo-off time-off reset-off word)
  "open a hwopus pool decoder for GUEST and populate its SDK struct fields -> OpusResult (UNVERIFIED)"
  (declare (type (unsigned-byte 64) guest map-ea)
           (type (signed-byte 32) rate channels streams stereo-streams)
           (type (unsigned-byte 32) multi obj-off flag rate-off ch-off streams-off stereo-off time-off reset-off word))
  (let ((old (hwopus-nn-find guest)))
    (declare (type (unsigned-byte 32) old))
    (when (< old hwopus-max-decoders)
      (hwopus-free old)
      (setf (aref *hwopus-nn-guest* old) 0
            (aref *hwopus-nn-reset-off* old) 0
            (aref *hwopus-nn-reset-pend* old) 0)))
  (when (or (= guest 0) (<= rate 0) (< channels 1) (> channels 255) (< streams 1) (< stereo-streams 0))
    (return-from hwopus-nn-open +opus-out-of-resource+))
  (let ((slot (hwopus-open rate channels streams stereo-streams map-ea multi)))
    (declare (type (unsigned-byte 32) slot))
    (when (= slot hwopus-max-decoders)
      (when (< *hwopus-nn-said* 4)
        (setq *hwopus-nn-said* (+ *hwopus-nn-said* 1))
        (say 1 "hwopus: can't open decoder for " (udec channels) " ch at " (udec rate) " Hz -> out of resource"))
      (return-from hwopus-nn-open +opus-out-of-resource+))
    (setf (aref *hwopus-nn-guest* slot) guest
          (aref *hwopus-nn-reset-off* slot) reset-off
          (aref *hwopus-nn-reset-pend* slot) 0)
    (ww32 (+ guest rate-off) rate)
    (ww32 (+ guest ch-off) channels)
    (when (> streams-off 0)
      (ww32 (+ guest streams-off) streams)
      (ww32 (+ guest stereo-off) stereo-streams))
    (when (> time-off 0)
      (ww64 (+ guest time-off) 0)
      (ww8 (+ guest reset-off) 0))
    (if (= flag 1)
        (ww8 (+ guest obj-off) 1)
        (hwopus-nn-word-put word (+ guest obj-off) (+ slot 1)))
    0))

(defun hwopus-nn-open-multi (guest rate channels streams stereo-streams map-ea
                             obj-off flag rate-off ch-off streams-off stereo-off time-off reset-off word)
  "validate multistream channel count and mapping address before HWOPUS-NN-OPEN (UNVERIFIED)"
  (declare (type (unsigned-byte 64) guest map-ea)
           (type (signed-byte 32) rate channels streams stereo-streams)
           (type (unsigned-byte 32) obj-off flag rate-off ch-off streams-off stereo-off time-off reset-off word))
  (if (or (< channels 1) (> channels 255) (= map-ea 0))
      +opus-out-of-resource+
      (hwopus-nn-open guest rate channels streams stereo-streams map-ea 1
                      obj-off flag rate-off ch-off streams-off stereo-off time-off reset-off word)))

(defun hwopus-nn-close (guest obj-off flag streams-off head)
  "close hwopus pool decoder for GUEST and clear its SDK struct header (UNVERIFIED)"
  (declare (type (unsigned-byte 64) guest) (type (unsigned-byte 32) obj-off flag streams-off head))
  (let ((slot (hwopus-nn-find guest)))
    (declare (type (unsigned-byte 32) slot))
    (when (< slot hwopus-max-decoders)
      (hwopus-free slot)
      (setf (aref *hwopus-nn-guest* slot) 0
            (aref *hwopus-nn-reset-off* slot) 0
            (aref *hwopus-nn-reset-pend* slot) 0)
      (if (= flag 1)
          (ww8 (+ guest obj-off) 0)
          (progn
            (dotimes (i head) (ww8 (+ guest i) 0))
            (when (> streams-off 0) (ww64 (+ guest streams-off) 0))))))
  nil)

(defun hwopus-nn-decode (guest consumed samples out out-size in in-size room time-off reset-off word)
  "decode one Opus packet behind its 8-byte header into OUT for GUEST -> OpusResult (UNVERIFIED)"
  (declare (type (unsigned-byte 64) guest consumed samples out out-size in in-size)
           (type (unsigned-byte 32) room time-off reset-off word))
  (when (or (< in-size +opus-header+) (= in 0))
    (return-from hwopus-nn-decode +opus-short-input+))
  (let ((pkt-size (logior (ash (wr8 in) 24) (ash (wr8 (+ in 1)) 16)
                          (ash (wr8 (+ in 2)) 8) (wr8 (+ in 3)))))
    (declare (type (unsigned-byte 32) pkt-size))
    (when (> (+ pkt-size +opus-header+) in-size)
      (return-from hwopus-nn-decode +opus-short-input+))
    (let ((slot (hwopus-nn-find guest)))
      (declare (type (unsigned-byte 32) slot))
      (when (= slot hwopus-max-decoders)
        (return-from hwopus-nn-decode +opus-broken-data+))
      (let ((want (hwopus-packet-samples-slot slot (+ in +opus-header+) pkt-size))
            (channels (hwopus-slot-channels slot)))
        (declare (type (unsigned-byte 32) want channels))
        (when (= want 0)
          (return-from hwopus-nn-decode +opus-broken-data+))
        (when (> (* want channels 2) out-size)
          (return-from hwopus-nn-decode (if (= room 1) +opus-short-output+ +opus-broken-data+)))
        (when (= out 0)
          (return-from hwopus-nn-decode +opus-broken-data+))
        (let ((reset (if (/= (aref *hwopus-nn-reset-pend* slot) 0) 1 0)))
          (declare (type (unsigned-byte 32) reset))
          (setf (aref *hwopus-nn-reset-pend* slot) 0)
          (when (> reset-off 0)
            (when (/= (wr8 (+ guest reset-off)) 0) (setq reset 1))
            (ww8 (+ guest reset-off) 0))
          (when (/= (hwopus-decode-slot slot reset in in-size out out-size) 0)
            (return-from hwopus-nn-decode +opus-broken-data+))
          (when (/= consumed 0)
            (hwopus-nn-word-put word consumed *hwopus-consumed*))
          (when (/= samples 0)
            (ww32 samples *hwopus-samples*))
          (when (> time-off 0)
            (ww64 (+ guest time-off) 0))
          0)))))

(defun hwopus-nn-work-size (rate channels streams stereo-streams multi option dsp)
  "page-aligned hwopus work buffer size, or 0 when parameters are invalid (UNVERIFIED)"
  (declare (type (signed-byte 32) rate channels streams stereo-streams option)
           (type (unsigned-byte 32) multi dsp))
  (if (or (<= rate 0) (< channels 1) (> channels 255) (< streams 1) (< stereo-streams 0))
      0
      (progn
        (opus-work-size rate channels streams stereo-streams multi (logand option #xFFFFFFFF) dsp)
        (if (= *opus-size* 0)
            0
            (logand (+ *opus-size* (- +opus-work-page+ 1)) (lognot (- +opus-work-page+ 1)))))))

(defun codec-reset ()
  "reset all nn::codec hwacod managers, decoders, request buffers, and native hwopus slots"
  (dotimes (i +codec-managers+)
    (let ((e (aref *cod-mgr-ev* i)))
      (declare (type (unsigned-byte 32) e))
      (when (/= e event-max) (event-unref e))
      (setf (aref *cod-mgr-guest* i) 0 (aref *cod-mgr-ev* i) event-max)))
  (dotimes (i +codec-decoders+) (cod-free-decoder i))
  (dotimes (i +codec-opus-pool+) (setf (aref *cod-opus-used* i) 0))
  (dotimes (i +codec-pcm-buffers+) (setf (aref *cod-pcm-used* i) 0))
  (dotimes (i hwopus-max-decoders)
    (when (/= (aref *hwopus-nn-guest* i) 0)
      (hwopus-free i)
      (setf (aref *hwopus-nn-guest* i) 0
            (aref *hwopus-nn-reset-off* i) 0
            (aref *hwopus-nn-reset-pend* i) 0)))
  (setq *cod-refused-said* 0 *cod-full-said* 0 *hwopus-nn-said* 0)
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
    (cond ((< slot +codec-decoders+)
           (cod-free-decoder slot))
          ((< (hwopus-nn-find decoder) hwopus-max-decoders)
           (hwopus-nn-close decoder 0 0 0 #x20))
          (t (hook-original cpu)))))

(defhook codec-decoder-reset "_ZN2nn5codec24ResetHardwareOpusDecoderEPNS0_23HardwareOpusDecoderTypeE"
  :family codec :ret :void :args ((decoder :addr))
  :a32 1
  (let ((slot (cod-decoder-find decoder))
        (hslot (hwopus-nn-find decoder)))
    (declare (type (unsigned-byte 32) slot hslot))
    (cond ((< slot +codec-decoders+)
           (cod-drop-requests slot)
           (setf (aref *cod-reset* slot) 1))
          ((< hslot hwopus-max-decoders)
           (let ((roff (aref *hwopus-nn-reset-off* hslot)))
             (declare (type (unsigned-byte 8) roff))
             (if (> roff 0)
                 (ww8 (+ decoder roff) 1)
                 (setf (aref *hwopus-nn-reset-pend* hslot) 1))))
          (t (hook-original cpu)))))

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

;;; ---- nn::codec hwopus (SDK 0 to 22, ScarletNX codec.hook) -----------------------------------------------
;;; UNVERIFIED: live hardware paths; backed by os.horizon.service's hwopus pool and src/lib/opus.

(defhook hwopus-class-init "_ZN2nn5codec19HardwareOpusDecoder10InitializeEiiPvm"
  :family codec :ret :u32 :key :sdk :lo #x000000 :hi #x020000
  :args ((self :addr) (rate :i32) (channels :i32) (work :addr) (size :u64))
  (declare (ignorable work size))
  (hwopus-nn-open self rate channels 1 (- channels 1) 0 0 8 1 #xC #x10 0 0 0 0 8))

(defhook hwopus-class-init "_ZN2nn5codec19HardwareOpusDecoder10InitializeEiiPvm"
  :family codec :ret :u32 :key :sdk :lo #x030000 :hi #x050000
  :args ((self :addr) (rate :i32) (channels :i32) (work :addr) (size :u64)))

(defhook hwopus-class-set-context "_ZN2nn5codec19HardwareOpusDecoder10SetContextEPKvm"
  :family codec :ret :u32 :key :sdk :lo #x000000 :hi #x020000
  :args ((self :addr) (context :addr) (size :u64))
  (declare (ignorable self context size))
  0)

(defhook hwopus-class-set-context "_ZN2nn5codec19HardwareOpusDecoder10SetContextEPKvm"
  :family codec :ret :u32 :key :sdk :lo #x030000 :hi #x050000
  :args ((self :addr) (context :addr) (size :u64)))

(defhook hwopus-class-finalize "_ZN2nn5codec19HardwareOpusDecoder8FinalizeEv"
  :family codec :ret :void :key :sdk :lo #x000000 :hi #x020000
  :args ((self :addr))
  (hwopus-nn-close self 8 1 0 0))

(defhook hwopus-class-finalize "_ZN2nn5codec19HardwareOpusDecoder8FinalizeEv"
  :family codec :ret :void :key :sdk :lo #x030000 :hi #x050000
  :args ((self :addr)))

(defhook hwopus-type-class-finalize "_ZN2nn5codec19HardwareOpusDecoder8FinalizeEv"
  :family codec :ret :void :key :sdk :lo #x050000 :hi #x0F0000 :a32 1
  :args ((self :addr))
  (hwopus-nn-close (+ self +opus-class-type+) 0 0 0 #x20))

(defhook hwopus-class-work-size "_ZNK2nn5codec19HardwareOpusDecoder17GetWorkBufferSizeEii"
  :family codec :ret :u64 :key :sdk :lo #x000000 :hi #x020000
  :args ((self :addr) (rate :i32) (channels :i32))
  (declare (ignorable self))
  (hwopus-nn-work-size rate channels 1 0 0 0 0))

(defhook hwopus-class-work-size "_ZNK2nn5codec19HardwareOpusDecoder17GetWorkBufferSizeEii"
  :family codec :ret :u64 :key :sdk :lo #x030000 :hi #x050000
  :args ((self :addr) (rate :i32) (channels :i32)))

(defhook hwopus-class-work-size "_ZNK2nn5codec19HardwareOpusDecoder17GetWorkBufferSizeEii"
  :family codec :ret :u64 :key :sdk :lo #x050000 :hi #x060000
  :args ((self :addr) (rate :i32) (channels :i32)))

(defhook hwopus-class-decode-first "_ZN2nn5codec19HardwareOpusDecoder17DecodeInterleavedEPmPiPsmPKvm"
  :family codec :ret :u32 :key :sdk :lo #x000000 :hi #x010000
  :args ((self :addr) (consumed :addr) (samples :addr) (out :addr) (out-size :u64) (in :addr) (in-size :u64))
  (hwopus-nn-decode self consumed samples out out-size in in-size 0 0 0 8))

(defhook hwopus-class-decode "_ZN2nn5codec19HardwareOpusDecoder17DecodeInterleavedEPmPiPsmPKvm"
  :family codec :ret :u32 :key :sdk :lo #x010000 :hi #x020000
  :args ((self :addr) (consumed :addr) (samples :addr) (out :addr) (out-size :u64) (in :addr) (in-size :u64))
  (hwopus-nn-decode self consumed samples out out-size in in-size 1 0 0 8))

(defhook hwopus-class-decode "_ZN2nn5codec19HardwareOpusDecoder17DecodeInterleavedEPmPiPsmPKvm"
  :family codec :ret :u32 :key :sdk :lo #x030000 :hi #x050000
  :args ((self :addr) (consumed :addr) (samples :addr) (out :addr) (out-size :u64) (in :addr) (in-size :u64)))

(defhook hwopus-class-multi-init "_ZN2nn5codec30HardwareOpusMultiStreamDecoder10InitializeEiiiiPKhPvm"
  :family codec :ret :u32 :key :sdk :lo #x030000 :hi #x050000
  :args ((self :addr) (rate :i32) (channels :i32) (streams :i32) (stereo-streams :i32) (mapping :addr)
         (work :addr) (size :u64))
  (declare (ignorable work size))
  (hwopus-nn-open-multi self rate channels streams stereo-streams mapping 8 1 #xC #x10 #x14 #x18 0 0 8))

(defhook hwopus-class-set-context "_ZN2nn5codec30HardwareOpusMultiStreamDecoder10SetContextEPKvm"
  :family codec :ret :u32 :key :sdk :lo #x030000 :hi #x050000
  :args ((self :addr) (context :addr) (size :u64)))

(defhook hwopus-class-multi-decode "_ZN2nn5codec30HardwareOpusMultiStreamDecoder17DecodeInterleavedEPmPiPsmPKvm"
  :family codec :ret :u32 :key :sdk :lo #x030000 :hi #x050000
  :args ((self :addr) (consumed :addr) (samples :addr) (out :addr) (out-size :u64) (in :addr) (in-size :u64))
  (hwopus-nn-decode self consumed samples out out-size in in-size 1 0 0 8))

(defhook hwopus-class-multi-finalize "_ZN2nn5codec30HardwareOpusMultiStreamDecoder8FinalizeEv"
  :family codec :ret :void :key :sdk :lo #x030000 :hi #x050000
  :args ((self :addr))
  (hwopus-nn-close self 8 1 #x14 0))

(defhook hwopus-type-class-multi-finalize "_ZN2nn5codec30HardwareOpusMultiStreamDecoder8FinalizeEv"
  :family codec :ret :void :key :sdk :lo #x050000 :hi #x0F0000 :a32 1
  :args ((self :addr))
  (hwopus-nn-close (+ self +opus-class-type+) 0 0 #x20 #x20))

(defhook hwopus-class-multi-work-size "_ZNK2nn5codec30HardwareOpusMultiStreamDecoder17GetWorkBufferSizeEiiii"
  :family codec :ret :u64 :key :sdk :lo #x030000 :hi #x0C0000 :a32 1
  :args ((self :addr) (rate :i32) (channels :i32) (streams :i32) (stereo-streams :i32))
  (declare (ignorable self))
  (hwopus-nn-work-size rate channels streams stereo-streams 1 0 0))

(defhook hwopus-class-multi-work-size-option "_ZNK2nn5codec30HardwareOpusMultiStreamDecoder17GetWorkBufferSizeEiiii"
  :family codec :ret :u64 :key :sdk :lo #x0C0000 :hi #x0F0000
  :args ((self :addr) (rate :i32) (channels :i32) (streams :i32) (stereo-streams :i32))
  (hwopus-nn-work-size rate channels streams stereo-streams 1 (wr32 (+ self #x40)) 0))

(defhook hwopus-init "_ZN2nn5codec29InitializeHardwareOpusDecoderEPNS0_23HardwareOpusDecoderTypeEiiPvmi"
  :family codec :ret :u32 :key :sdk :lo #x050000 :hi #x060000
  :args ((decoder :addr) (rate :i32) (channels :i32) (work :addr) (size :u64) (option :i32))
  (declare (ignorable work size option))
  (hwopus-nn-open decoder rate channels 1 (- channels 1) 0 0 0 0 #x18 #x1C 0 0 0 0 8))

(defhook hwopus-init-timed "_ZN2nn5codec29InitializeHardwareOpusDecoderEPNS0_23HardwareOpusDecoderTypeEiiPvmi"
  :family codec :ret :u32 :key :sdk :lo #x060000 :hi #x170000
  :args ((decoder :addr) (rate :i32) (channels :i32) (work :addr) (size :u64) (option :i32))
  (declare (ignorable work size option))
  (hwopus-nn-open decoder rate channels 1 (- channels 1) 0 0 0 0 #x18 #x1C 0 0 #x20 #x28 8))

(defhook hwopus-init-timed32 "_ZN2nn5codec29InitializeHardwareOpusDecoderEPNS0_23HardwareOpusDecoderTypeEiiPvji"
  :family codec :ret :u32 :key :sdk :lo #x060000 :hi #x0B0000 :a32 1
  :args ((decoder :addr) (rate :i32) (channels :i32) (work :addr) (size :u64) (option :i32))
  (declare (ignorable work size option))
  (hwopus-nn-open decoder rate channels 1 (- channels 1) 0 0 0 0 #xC #x10 0 0 #x18 #x20 4))

(defhook hwopus-decode "_ZN2nn5codec33DecodeOpusInterleavedWithHardwareEPNS0_23HardwareOpusDecoderTypeEPmPiPsmPKvm"
  :family codec :ret :u32 :key :sdk :lo #x050000 :hi #x060000
  :args ((decoder :addr) (consumed :addr) (samples :addr) (out :addr) (out-size :u64) (in :addr) (in-size :u64))
  (hwopus-nn-decode decoder consumed samples out out-size in in-size 1 0 0 8))

(defhook hwopus-decode-timed "_ZN2nn5codec33DecodeOpusInterleavedWithHardwareEPNS0_23HardwareOpusDecoderTypeEPmPiPsmPKvm"
  :family codec :ret :u32 :key :sdk :lo #x060000 :hi #x170000
  :args ((decoder :addr) (consumed :addr) (samples :addr) (out :addr) (out-size :u64) (in :addr) (in-size :u64))
  (hwopus-nn-decode decoder consumed samples out out-size in in-size 1 #x20 #x28 8))

(defhook hwopus-decode-timed32 "_ZN2nn5codec33DecodeOpusInterleavedWithHardwareEPNS0_23HardwareOpusDecoderTypeEPjPiPsjPKvj"
  :family codec :ret :u32 :key :sdk :lo #x060000 :hi #x0B0000 :a32 1
  :args ((decoder :addr) (consumed :addr) (samples :addr) (out :addr) (out-size :u64) (in :addr) (in-size :u64))
  (hwopus-nn-decode decoder consumed samples out out-size in in-size 1 #x18 #x20 4))

(defhook hwopus-multi-init "_ZN2nn5codec40InitializeHardwareOpusMultiStreamDecoderEPNS0_34HardwareOpusMultiStreamDecoderTypeEiiiiPKhPvmi"
  :family codec :ret :u32 :key :sdk :lo #x050000 :hi #x060000
  :args ((decoder :addr) (rate :i32) (channels :i32) (streams :i32) (stereo-streams :i32) (mapping :addr)
         (work :addr) (size :u64))
  (declare (ignorable work size))
  (hwopus-nn-open-multi decoder rate channels streams stereo-streams mapping 0 0 #x18 #x1C #x20 #x24 0 0 8))

(defhook hwopus-multi-init-timed "_ZN2nn5codec40InitializeHardwareOpusMultiStreamDecoderEPNS0_34HardwareOpusMultiStreamDecoderTypeEiiiiPKhPvmi"
  :family codec :ret :u32 :key :sdk :lo #x060000 :hi #x170000
  :args ((decoder :addr) (rate :i32) (channels :i32) (streams :i32) (stereo-streams :i32) (mapping :addr)
         (work :addr) (size :u64))
  (declare (ignorable work size))
  (hwopus-nn-open-multi decoder rate channels streams stereo-streams mapping 0 0 #x18 #x1C #x20 #x24 #x28 #x30 8))

(defhook hwopus-multi-init-timed32 "_ZN2nn5codec40InitializeHardwareOpusMultiStreamDecoderEPNS0_34HardwareOpusMultiStreamDecoderTypeEiiiiPKhPvji"
  :family codec :ret :u32 :key :sdk :lo #x060000 :hi #x0B0000 :a32 1
  :args ((decoder :addr) (rate :i32) (channels :i32) (streams :i32) (stereo-streams :i32) (mapping :addr)
         (work :addr) (size :u64))
  (declare (ignorable work size))
  (hwopus-nn-open-multi decoder rate channels streams stereo-streams mapping 0 0 #xC #x10 #x14 #x18 #x20 #x28 4))

(defhook hwopus-multi-decode "_ZN2nn5codec44DecodeOpusMultiStreamInterleavedWithHardwareEPNS0_34HardwareOpusMultiStreamDecoderTypeEPmPiPsmPKvm"
  :family codec :ret :u32 :key :sdk :lo #x050000 :hi #x060000
  :args ((decoder :addr) (consumed :addr) (samples :addr) (out :addr) (out-size :u64) (in :addr) (in-size :u64))
  (hwopus-nn-decode decoder consumed samples out out-size in in-size 1 0 0 8))

(defhook hwopus-multi-decode-timed "_ZN2nn5codec44DecodeOpusMultiStreamInterleavedWithHardwareEPNS0_34HardwareOpusMultiStreamDecoderTypeEPmPiPsmPKvm"
  :family codec :ret :u32 :key :sdk :lo #x060000 :hi #x170000
  :args ((decoder :addr) (consumed :addr) (samples :addr) (out :addr) (out-size :u64) (in :addr) (in-size :u64))
  (hwopus-nn-decode decoder consumed samples out out-size in in-size 1 #x28 #x30 8))

(defhook hwopus-multi-decode-timed32 "_ZN2nn5codec44DecodeOpusMultiStreamInterleavedWithHardwareEPNS0_34HardwareOpusMultiStreamDecoderTypeEPjPiPsjPKvj"
  :family codec :ret :u32 :key :sdk :lo #x060000 :hi #x0B0000 :a32 1
  :args ((decoder :addr) (consumed :addr) (samples :addr) (out :addr) (out-size :u64) (in :addr) (in-size :u64))
  (hwopus-nn-decode decoder consumed samples out out-size in in-size 1 #x20 #x28 4))

(defhook hwopus-multi-finalize "_ZN2nn5codec38FinalizeHardwareOpusMultiStreamDecoderEPNS0_34HardwareOpusMultiStreamDecoderTypeE"
  :family codec :ret :void :key :sdk :lo #x050000 :hi #x170000 :a32 1
  :args ((decoder :addr))
  (hwopus-nn-close decoder 0 0 #x20 #x20))

(defhook hwopus-work-size "_ZN2nn5codec36GetHardwareOpusDecoderWorkBufferSizeEii"
  :family codec :ret :u64 :key :sdk :lo #x050000 :hi #x0C0000 :a32 1
  :args ((rate :i32) (channels :i32))
  (hwopus-nn-work-size rate channels 1 0 0 0 0))

(defhook hwopus-work-size-option "_ZN2nn5codec36GetHardwareOpusDecoderWorkBufferSizeEiii"
  :family codec :ret :u64 :key :sdk :lo #x0C0000 :hi #x100000
  :args ((rate :i32) (channels :i32) (option :i32))
  (hwopus-nn-work-size rate channels 1 0 0 option 0))

(defhook hwopus-work-size-dsp "_ZN2nn5codec36GetHardwareOpusDecoderWorkBufferSizeEiii"
  :family codec :ret :u64 :key :sdk :lo #x100000 :hi #x170000
  :args ((rate :i32) (channels :i32) (option :i32))
  (hwopus-nn-work-size rate channels 1 0 0 option 1))

(defhook hwopus-multi-work-size "_ZN2nn5codec47GetHardwareOpusMultiStreamDecoderWorkBufferSizeEiiii"
  :family codec :ret :u64 :key :sdk :lo #x050000 :hi #x100000 :a32 1
  :args ((rate :i32) (channels :i32) (streams :i32) (stereo-streams :i32))
  (hwopus-nn-work-size rate channels streams stereo-streams 1 0 0))

(defhook hwopus-multi-work-size-dsp "_ZN2nn5codec47GetHardwareOpusMultiStreamDecoderWorkBufferSizeEiiii"
  :family codec :ret :u64 :key :sdk :lo #x100000 :hi #x170000
  :args ((rate :i32) (channels :i32) (streams :i32) (stereo-streams :i32))
  (hwopus-nn-work-size rate channels streams stereo-streams 1 0 1))

(defhook hwopus-multi-work-size-option "_ZN2nn5codec47GetHardwareOpusMultiStreamDecoderWorkBufferSizeEiiiii"
  :family codec :ret :u64 :key :sdk :lo #x0C0000 :hi #x100000
  :args ((rate :i32) (channels :i32) (streams :i32) (stereo-streams :i32) (option :i32))
  (hwopus-nn-work-size rate channels streams stereo-streams 1 option 0))

(defhook hwopus-multi-work-size-option-dsp "_ZN2nn5codec47GetHardwareOpusMultiStreamDecoderWorkBufferSizeEiiiii"
  :family codec :ret :u64 :key :sdk :lo #x100000 :hi #x170000
  :args ((rate :i32) (channels :i32) (streams :i32) (stereo-streams :i32) (option :i32))
  (hwopus-nn-work-size rate channels streams stereo-streams 1 option 1))

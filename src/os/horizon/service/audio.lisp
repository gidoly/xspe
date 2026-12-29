;;;; audio.lisp - audout:u, audren:u's work buffer, renderers and audio device; aud:u; hwopus: the Opus decoders of src/lib/opus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/audio.c, audren.c and
;;;; audren_dsp.c ([SCARLETNX]; as commit 370c8620 has them, before ScarletNX
;;;; answered audout:u, the audio device, the renderer and the hardware Opus
;;;; decoder natively), which are ported from Eden
;;;; (src/core/hle/service/audio/audio_device.cpp, audio_renderer.cpp,
;;;; hardware_opus_decoder_manager.cpp, audio_renderer_manager.cpp, errors.h;
;;;; src/audio_core/renderer/system.cpp, system_manager.cpp,
;;;; behavior/info_updater.cpp, common/feature_support.h) and Ryujinx (the
;;;; Opus work buffer sizes, MIT):
;;;; SPDX-FileCopyrightText: Copyright 2025-2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018-2024 yuzu Emulator Project (GPL-2.0-or-later)
;;;; SPDX-FileCopyrightText: Copyright 2019-2022 yuzu Emulator Project (GPL-2.0-or-later)
;;;; SPDX-FileCopyrightText: Copyright Ryujinx Team and Contributors (MIT)
;;;;
;;;; The interfaces are declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's audio.swipc first declared them (src/os/horizon/ipc/ifaces.lisp).
;;;;
;;;;   * audren:u's GetAudioDeviceService and
;;;;     GetAudioDeviceServiceWithRevisionInfo give an IAudioDevice.
;;;;   * audren:u's OpenAudioRenderer and OpenAudioRendererForManualExecution
;;;;     give an IAudioRenderer, as ScarletNX's open_renderer does: a revision
;;;;     past 16 is InvalidRevision, no process handle InvalidHandle, and
;;;;     counts that ScarletNX's DSP refuses (audren_state_new: a rate or a
;;;;     frame of 0, a frame past 1024 samples, more than 0x400 mix buffers,
;;;;     0x100 submixes, 0x400 voices, 0x40 sinks or 0x100 effects)
;;;;     OperationFailed. The renderer keeps its parameters, the work
;;;;     buffer's handle and size, and its own system event. It is stopped
;;;;     at first, its rendering time limit 100 and its voice drop parameter
;;;;     1.0. A renderer for manual execution has no event (NotSupported).
;;;;   * RequestUpdate (and its Auto form) is ScarletNX's audren_update and
;;;;     audren_state_update: it checks the input's sections against the
;;;;     opened counts as they do, and writes the output: the header, each
;;;;     memory pool's state (RequestAttach is Attached, RequestDetach
;;;;     Detached), each voice's (audrdsp.lisp: the samples played and the
;;;;     wave buffers consumed), each effect's (Used while enabled, else
;;;;     Removed) and, from revision 5, the rendering info with the frames
;;;;     rendered. Each sink's out is its circular buffer's last position
;;;;     but one (audrdsp.lisp).
;;;;   * The audio frame is 5 ms of the virtual clock (services-tick): each
;;;;     frame renders one frame of each started renderer (audrdsp.lisp: its
;;;;     voices decoded, resampled and mixed, its mixes' effects, then its
;;;;     sinks), gives the
;;;;     device sinks' sum to the host at 48 kHz, and signals each event,
;;;;     as ScarletNX's audio clock does with its one event. Behind by more
;;;;     than 10 frames, the clock starts again from now. A renderer takes
;;;;     one of 8 slots for its voices; a ninth open is OperationFailed.
;;;;   * audren:u's GetWorkBufferSize: the work buffer that the program
;;;;     gives OpenAudioRenderer, in the shape of the console's (Eden's
;;;;     System::GetWorkBufferSize), as ScarletNX sizes it. The sizes of
;;;;     the console's structures are generous estimates there. The
;;;;     splitters count from revision 2, their destinations' bitsets from
;;;;     5 and the effects' result states from 9. A revision past 16 (REV@,
;;;;     the Switch 2's newest) is InvalidRevision.
;;;;   * The device is the TV output, "AudioTvOutput", with two channels.
;;;;     A list of names (ListAudioDeviceName, the Auto form and
;;;;     ListAudioOutputDeviceName) names it in the first 0x100 bytes when
;;;;     they fit, else lists none. The active name is it, zero-padded to
;;;;     the buffer's end (0x100 bytes at most). The device keeps the volume
;;;;     set for its own name, 1.0 at first; another name reads 1.0 and its
;;;;     set changes nothing. The auto-tune flag is kept.
;;;;   * Each device has five events: the system, input and output events,
;;;;     signaled when the device is made, and the input and output device
;;;;     notifications, which nothing signals. QueryAudioDeviceSystemEvent
;;;;     signals the system event again, as Eden does.
;;;;   * hwopus: the work buffer sizes of the console, as ScarletNX gives them
;;;;     (Ryujinx's: libopus's decoder state, then the stream and frame
;;;;     buffers; the ExEx forms with no decoder state). A channel count
;;;;     other than 1 or 2 (1 to 255 for a multistream decoder):
;;;;     InvalidOpusChannelCount; a rate other than 8, 12, 16, 24 or 48 kHz,
;;;;     or a bad stream count: InvalidOpusSampleRate; multistream parameters
;;;;     too short to read: OutOfOpusDecoders.
;;;;   * hwopus keeps 24 decoders (SNX_HWOPUS_MAX_DECODERS) and refuses the
;;;;     25th open with OutOfOpusDecoders, which sends the SDK to its own
;;;;     decoder; a close gives the slot back. The decoder is src/lib/opus
;;;;     ([RFC6716]), bit-identical to the reference. The slots share one
;;;;     pool of 64 stream decoders (one is 87 KB, and a multistream open
;;;;     with 255 streams in each slot would need 532 MB): an open takes one
;;;;     for each stream and the close gives them back, and an open with too
;;;;     few left is refused in the same way. So is an open of counts that
;;;;     the decoder refuses (ScarletNX refuses them when its decoder cannot
;;;;     be made), and an open of multistream parameters too short to read.
;;;;   * A decode reads the 8-byte header (the packet's size and the
;;;;     encoder's final range, both big-endian) and refuses with
;;;;     LibOpusInvalidPacket a buffer shorter than it, a size of 0 or past
;;;;     the buffer, a packet with no length, or an output too small for the
;;;;     packet's samples, before the stream changes. With the reset flag the
;;;;     stream starts again. The packet goes from guest memory to guest
;;;;     memory (the wide space), with no queue: the samples are exactly the
;;;;     packet's duration at the decoder's rate. The header's final range is
;;;;     not checked (a program can leave 0 there); a difference is said once.
;;;;     The time of a decode (perf_us) is 0: the kit's time is the guest's.
;;;;
;;;; Results: Switchbrew "Error codes", codec 111, audio 153.

(in-package :os.horizon.service)

(defconstant rc-codec-out-of-opus-decoders #x3026F)       ; 111-385 OutOfOpusDecoders
(defconstant rc-codec-invalid-opus-sample-rate #x7D26F)   ; 111-1001 InvalidOpusSampleRate
(defconstant rc-codec-invalid-opus-channel-count #x7D46F) ; 111-1002 InvalidOpusChannelCount
(defconstant rc-audio-not-found #x299)                   ; 153-1 NotFound
(defconstant rc-audio-invalid-revision #xC0299)         ; 153-1537 InvalidRevision
(defconstant rc-audio-operation-failed #x499)           ; 153-2 OperationFailed
(defconstant rc-audio-insufficient-buffer #x899)        ; 153-4 InsufficientBuffer
(defconstant rc-audio-too-many-open #xA99)               ; 153-5 TooManyOpen
(defconstant rc-audio-buffer-ring-full #x1099)           ; 153-8 BufferRingFull
(defconstant rc-audio-invalid-update-info #x5299)       ; 153-41 InvalidUpdateInfo
(defconstant rc-audio-not-supported #x40299)            ; 153-513 NotSupported
(defconstant rc-audio-invalid-handle #xC0099)           ; 153-1536 InvalidHandle
(defconstant audio-revision 16)                         ; the newest renderer revision understood
(defconstant audio-name-size #x100)                     ; an AudioDeviceName / AudioOutName
(defconstant audio-volume-one #x3F800000)               ; 1.0f
(defconstant audio-device-events 5)
(defconstant audout-rate 48000)                         ; 48 kHz PCM output
;; AudioOutParameter, and AudioOutBuffer: the samples' address, the room there and the bytes to play ([SWITCHBREW])
(deflayout audout-params 8 (rate 0) (channels 4))
(deflayout audout-buffer #x28 (samples 8) (capacity 16) (data-size 24))
(defconstant audout-pcm-int16 2)                        ; nn::audio::SampleFormat::PcmInt16
(defconstant audout-buffers 64)                         ; queued + released buffers per IAudioOut
(defconstant audout-max 32)                             ; max open IAudioOut sessions
(defconstant audout-buffer-size #x28)                   ; sizeof nn::audio::AudioOutBuffer
(defconstant audin-max 16)                              ; max open IAudioIn sessions
(defconstant audin-buffers 64)                          ; queued + released buffers per IAudioIn

(declaim (type (unsigned-byte 32) *audio-volume*) (type (unsigned-byte 8) *audio-auto-tune*)
         (type (simple-array (unsigned-byte 32) (640)) *audio-device-ev*))
(defparameter *audio-volume* audio-volume-one)
(defparameter *audio-auto-tune* 0)
;; each device object's five events: system, input, output, input notification, output notification
(defparameter *audio-device-ev* (make-array 640 :element-type '(unsigned-byte 32) :initial-element 0))

(defconstant rc-codec-lib-opus-invalid-packet #x226F)     ; 111-17 LibOpusInvalidPacket
(defconstant hwopus-max-decoders 24)    ; SNX_HWOPUS_MAX_DECODERS: the 25th open is refused
(defconstant hwopus-pool 64)            ; the stream decoders that all of them share (the header)

(declaim (type (simple-array opus-dec (64)) *hwopus-dec*)
         (type (simple-array (unsigned-byte 8) (64)) *hwopus-dec-used*)
         (type (simple-array opus-ms (24)) *hwopus-ms*)
         (type (simple-array (unsigned-byte 32) (24)) *hwopus-rate*)
         (type (simple-array (unsigned-byte 8) (24)) *hwopus-used* *hwopus-said*))
;; the pool: each decoder, and whether a slot holds it
(defparameter *hwopus-dec* (let ((v (make-array 64))) (dotimes (i 64 v) (setf (aref v i) (make-opus-dec)))))
(defparameter *hwopus-dec-used* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
;; each slot: its layout and the indexes of its decoders in the pool, its rate, whether an object holds it, and
;; whether a difference of final range was said
(defparameter *hwopus-ms* (let ((v (make-array 24))) (dotimes (i 24 v) (setf (aref v i) (make-opus-ms)))))
(defparameter *hwopus-rate* (make-array 24 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *hwopus-used* (make-array 24 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *hwopus-said* (make-array 24 :element-type '(unsigned-byte 8) :initial-element 0))
(declaim (type (simple-array (unsigned-byte 8) (24)) *hwopus-multi*))
(defparameter *hwopus-multi* (make-array 24 :element-type '(unsigned-byte 8) :initial-element 0))
;; the renderers: each IAudioRenderer object's parameters and state, by its object index
(defconstant audren-frame-us 5000)                      ; the DSP's frame, 5 ms
(defconstant audren-behind-max 10)                      ; frames behind before the clock starts again from now
(defconstant audren-busy-poll-us 1000)                  ; deadline poll cap while off-thread DSP is in flight
(defconstant audren-started 0)                          ; GetState's values (ScarletNX's SNX_AUDREN_STARTED)
(defconstant audren-stopped 1)
(defconstant +audren-unit+ 1)                           ; dedicated 5 ms audio DSP host thread: unit 1 of sched
(declaim (type (simple-array (unsigned-byte 8) (128)) *ar-open* *ar-state* *ar-manual* *ar-slot*)
         (type (simple-array (unsigned-byte 32) (128)) *ar-rate* *ar-samples* *ar-mix-buffers* *ar-voices*
               *ar-effects* *ar-sinks* *ar-limit* *ar-drop* *ar-ev* *ar-work*)
         (type (simple-array (unsigned-byte 64) (128)) *ar-work-size* *ar-frames*)
         (type (unsigned-byte 32) *ar-open-count* *ar-dsp-waiters* *ar-unit-n* *ar-unit-last-who*)
         (type (unsigned-byte 8) *ar-dsp-busy*)
         (type (simple-array (unsigned-byte 32) (8)) *ar-tick-o* *ar-tick-slot*)
         (type (unsigned-byte 64) *audren-next* *ar-unit-turns*))
(defparameter *ar-open* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ar-open-count* 0)
(defparameter *ar-dsp-busy* 0)
(defparameter *ar-dsp-waiters* 0)
(defparameter *ar-unit-n* 0)
(declaim (type single-float *ar-unit-gain*))
(defparameter *ar-unit-gain* 1.0)
(defparameter *ar-unit-last-who* 0)
(defparameter *ar-unit-turns* 0)
(declaim (type (simple-array (unsigned-byte 64) (6)) *ar-dsp-wait-mask*))
(defparameter *ar-dsp-wait-mask* (make-array 6 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ar-tick-o* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ar-tick-slot* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ar-state* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ar-manual* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ar-slot* (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))     ; audrdsp's slot
(defparameter *ar-rate* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ar-samples* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ar-mix-buffers* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ar-voices* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ar-effects* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ar-sinks* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ar-limit* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ar-drop* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))     ; a float's bits
(defparameter *ar-ev* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))       ; its system event
(defparameter *ar-work* (make-array 128 :element-type '(unsigned-byte 32) :initial-element 0))     ; the work buffer's handle
(defparameter *ar-work-size* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ar-frames* (make-array 128 :element-type '(unsigned-byte 64) :initial-element 0))   ; frames rendered
(defparameter *audren-next* audren-frame-us)            ; the virtual time of the next audio frame, microseconds

;; the audio outs: fixed pool of 32 slots, 64 buffer ring entries each (audout:u)
(declaim (type (simple-array (unsigned-byte 8) (32)) *ao-used* *ao-started*)
         (type (simple-array (unsigned-byte 32) (32)) *ao-channels* *ao-volume* *ao-ev*
               *ao-first* *ao-nrel* *ao-nqueued* *ao-head-played*)
         (type (simple-array (unsigned-byte 64) (32)) *ao-t0* *ao-t0-frames* *ao-played*)
         (type (simple-array (unsigned-byte 64) (2048)) *ao-tag* *ao-pcm*)
         (type (simple-array (unsigned-byte 32) (2048)) *ao-frames*))
(defparameter *ao-used* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ao-started* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ao-channels* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 2))
(defparameter *ao-volume* (make-array 32 :element-type '(unsigned-byte 32) :initial-element audio-volume-one))
(defparameter *ao-ev* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ao-first* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ao-nrel* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ao-nqueued* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ao-head-played* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ao-t0* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ao-t0-frames* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ao-played* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ao-tag* (make-array 2048 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ao-pcm* (make-array 2048 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ao-frames* (make-array 2048 :element-type '(unsigned-byte 32) :initial-element 0))

;; the audio ins: fixed pool of 16 slots, 64 buffer ring entries each (audin:u)
(declaim (type (simple-array (unsigned-byte 8) (16)) *ai-used* *ai-started*)
         (type (simple-array (unsigned-byte 32) (16)) *ai-channels* *ai-gain* *ai-ev*
               *ai-first* *ai-nrel* *ai-nqueued*)
         (type (simple-array (unsigned-byte 64) (1024)) *ai-tag*))
(defparameter *ai-used* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ai-started* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ai-channels* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 2))
(defparameter *ai-gain* (make-array 16 :element-type '(unsigned-byte 32) :initial-element audio-volume-one))
(defparameter *ai-ev* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ai-first* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ai-nrel* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ai-nqueued* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ai-tag* (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))

(defun audout-reset ()
  "reset all audio out slots"
  (dotimes (s audout-max)
    (setf (aref *ao-used* s) 0 (aref *ao-started* s) 0 (aref *ao-channels* s) 2
          (aref *ao-volume* s) audio-volume-one (aref *ao-ev* s) event-max
          (aref *ao-first* s) 0 (aref *ao-nrel* s) 0 (aref *ao-nqueued* s) 0
          (aref *ao-head-played* s) 0 (aref *ao-t0* s) 0 (aref *ao-t0-frames* s) 0
          (aref *ao-played* s) 0))
  nil)

(defun audout-free (s)
  "free audio out slot S and drop its buffer event"
  (declare (type (unsigned-byte 32) s))
  (when (and (< s audout-max) (= (aref *ao-used* s) 1))
    (let ((e (aref *ao-ev* s)))
      (declare (type (unsigned-byte 32) e))
      (setf (aref *ao-used* s) 0 (aref *ao-started* s) 0 (aref *ao-nrel* s) 0
            (aref *ao-nqueued* s) 0 (aref *ao-head-played* s) 0 (aref *ao-ev* s) event-max)
      (when (/= e event-max) (event-unref e))))
  nil)

(defun audin-reset ()
  "reset all audio in slots"
  (dotimes (s audin-max)
    (setf (aref *ai-used* s) 0 (aref *ai-started* s) 0 (aref *ai-channels* s) 2
          (aref *ai-gain* s) audio-volume-one (aref *ai-ev* s) event-max
          (aref *ai-first* s) 0 (aref *ai-nrel* s) 0 (aref *ai-nqueued* s) 0))
  nil)

(defun audin-free (s)
  "free audio in slot S and drop its buffer event"
  (declare (type (unsigned-byte 32) s))
  (when (and (< s audin-max) (= (aref *ai-used* s) 1))
    (let ((e (aref *ai-ev* s)))
      (declare (type (unsigned-byte 32) e))
      (setf (aref *ai-used* s) 0 (aref *ai-started* s) 0 (aref *ai-nrel* s) 0
            (aref *ai-nqueued* s) 0 (aref *ai-ev* s) event-max)
      (when (/= e event-max) (event-unref e))))
  nil)

(defun audren-wait-dsp ()
  "Under sched_lock: wait until any in-flight unlocked ard-frame or world-stop completes before mutating DSP state."
  (when (sched-host-mode-p)
    (let ((me (host-sched-self)))
      (declare (type (unsigned-byte 32) me))
      (when (or (/= *ar-dsp-busy* 0)
                (and (= *sched-world-stop* 1) (/= sched::*sched-world-who* me)))
        (let ((saved-cur *thr-current*)
              (kp *k-parked*) (kt *k-todo*) (ks *k-svc-switched*))
          (declare (type (unsigned-byte 32) saved-cur) (type (unsigned-byte 8) kp kt ks))
          (when (< me thread-max)
            (hook-suspend-save me)
            (ipc-suspend-save me))
          (setq *k-parked* 0 *k-todo* 0 *k-svc-switched* 0
                *ar-dsp-waiters* (+ *ar-dsp-waiters* 1))
          (sched-wmask-add *ar-dsp-wait-mask* me)
          (loop while (or (/= *ar-dsp-busy* 0)
                          (and (= *sched-world-stop* 1) (/= sched::*sched-world-who* me)))
                do (if (= *sched-world-stop* 1)
                       (sched-park-world-wait me +sched-lc-thread+)
                       (sched-lock-wait me 0 +sched-lc-thread+)))
          (sched-wmask-del *ar-dsp-wait-mask* me)
          (setq *ar-dsp-waiters* (- *ar-dsp-waiters* 1)
                *thr-current* saved-cur
                *k-parked* kp *k-todo* kt *k-svc-switched* ks)
          (when (< me thread-max)
            (ipc-suspend-restore me)
            (hook-suspend-restore me))
          (when (= *ar-dsp-waiters* 0) (sched-wmask-wake-all *ar-dsp-wait-mask*))))))
  nil)

(defun audren-reset ()
  "no renderer open, the audio clock from 0"
  (audren-wait-dsp)
  (dotimes (o 128) (setf (aref *ar-open* o) 0 (aref *ar-ev* o) event-max))
  (setq *ar-open-count* 0 *ar-dsp-busy* 0 *ar-dsp-waiters* 0
        *ar-unit-n* 0 *ar-unit-gain* 1.0 *ar-unit-last-who* 0 *ar-unit-turns* 0)
  (sched-wmask-clear *ar-dsp-wait-mask*)
  (ard-reset)
  (setq *audren-next* audren-frame-us)
  nil)

(defun audren-thread-active-p ()
  "T when audren 5 ms DSP frames run on the dedicated +AUDREN-UNIT+ host thread
   (:threads-host active, not --deterministic, and >= 2 runnable host threads)."
  (and (sched-host-mode-p) (/= (sched-conc-units-default-p) 0)))

(defun audren-wake-if-threaded (o)
  "Under sched_lock: wake the dedicated audio unit when O is an open non-manual renderer in threaded host mode."
  (declare (type (unsigned-byte 32) o))
  (when (and (audren-thread-active-p) (< o obj-max) (= (aref *ar-open* o) 1) (= (aref *ar-manual* o) 0))
    (sched-unit-wake +audren-unit+))
  nil)

(defun audren-snapshot-started ()
  "Under sched_lock: snapshot started non-manual renderers into *AR-TICK-O*/*AR-TICK-SLOT* -> count."
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (when (> *ar-open-count* 0)
      (let ((seen 0))
        (declare (type (unsigned-byte 32) seen))
        (dotimes (o obj-max)
          (when (= (aref *ar-open* o) 1)
            (when (and (= (aref *ar-manual* o) 0) (= (aref *ar-state* o) audren-started) (< n ard-slots))
              (setf (aref *ar-tick-o* n) o
                    (aref *ar-tick-slot* n) (aref *ar-slot* o))
              (setq n (+ n 1)))
            (setq seen (+ seen 1))
            (when (>= seen *ar-open-count*) (return))))))
    n))

(defun audren-complete-frame (n now)
  "Under sched_lock (after DSP busy is released): count rendered frames, signal renderer events,
   and advance *AUDREN-NEXT* relative to NOW."
  (declare (type (unsigned-byte 32) n) (type (unsigned-byte 64) now))
  (dotimes (i n)
    (let ((o (aref *ar-tick-o* i)))
      (declare (type (unsigned-byte 32) o))
      (when (and (= (aref *ar-open* o) 1) (= (aref *ar-manual* o) 0) (= (aref *ar-state* o) audren-started))
        (setf (aref *ar-frames* o) (wrap 64 (+ (aref *ar-frames* o) 1))))))
  (when (> *ar-open-count* 0)
    (let ((seen 0))
      (declare (type (unsigned-byte 32) seen))
      (dotimes (o obj-max)
        (when (= (aref *ar-open* o) 1)
          (when (= (aref *ar-manual* o) 0)
            (event-signal (aref *ar-ev* o)))
          (setq seen (+ seen 1))
          (when (>= seen *ar-open-count*) (return))))))
  (setq *audren-next* (+ *audren-next* audren-frame-us))
  (when (> now (+ *audren-next* (* audren-behind-max audren-frame-us)))
    (setq *audren-next* (+ now audren-frame-us)))
  nil)

(defun audren-unit-ready-p ()
  "Under sched_lock: T when the dedicated audio unit has a 5 ms frame due and DSP is idle."
  (and (audren-thread-active-p)
       (> *ar-open-count* 0)
       (= *ar-dsp-busy* 0)
       (>= (clock-now) *audren-next*)))

(defun audren-unit-recheck ()
  "Under sched_lock: microseconds until the next 5 ms audio frame (0 when no renderer is open)."
  (if (and (audren-thread-active-p) (> *ar-open-count* 0))
      (let ((now (clock-now)))
        (declare (type (unsigned-byte 64) now))
        (if (>= now *audren-next*)
            1
            (min audren-frame-us (- *audren-next* now))))
      0))

(defun audren-unit-begin ()
  "Under sched_lock: snapshot started non-manual renderers and claim DSP busy for off-thread execution."
  (let ((n (audren-snapshot-started)))
    (declare (type (unsigned-byte 32) n))
    (when (> n 0) (aout-reserve-stage))
    (setq *ar-unit-n* n
          *ar-unit-gain* (bits-f32 *audio-volume*)
          *ar-dsp-busy* 1))
  nil)

(defun audren-unit-run ()
  "Off-thread (no sched_lock): run one 5 ms DSP frame and push host audio for all snapshotted renderers."
  (without-lock (machine)
    (let ((n *ar-unit-n*)
          (gain *ar-unit-gain*))
      (declare (type (unsigned-byte 32) n) (type single-float gain))
      (when (> n 0)
        (ard-host-begin)
        (dotimes (i n)
          (let ((slot (aref *ar-tick-slot* i)))
            (declare (type (unsigned-byte 32) slot))
            (ard-frame slot)
            (ard-host-add slot)))
        (ard-host-end gain))))
  0)

(defun audren-unit-end ()
  "Under sched_lock: finish the off-thread 5 ms DSP frame, release DSP busy before signaling
   renderer events (zero lock inversion with guest IPC), and advance *AUDREN-NEXT*."
  (let ((n *ar-unit-n*)
        (now (clock-now)))
    (declare (type (unsigned-byte 32) n) (type (unsigned-byte 64) now))
    (setq *ar-unit-n* 0)
    (when (> n 0)
      (ard-flush-warnings))
    (setq *ar-dsp-busy* 0
          *ar-unit-last-who* (host-sched-self)
          *ar-unit-turns* (wrap 64 (+ *ar-unit-turns* 1)))
    (sched-wmask-wake-all *ar-dsp-wait-mask*)
    (audren-complete-frame n now))
  nil)

;; audio's part of SERVICES-RESET (hooks.lisp)
(defun audio-reset ()
  (setq *audio-volume* audio-volume-one *audio-auto-tune* 0)
  (dotimes (i hwopus-max-decoders) (setf (aref *hwopus-used* i) 0))
  (dotimes (i hwopus-pool) (setf (aref *hwopus-dec-used* i) 0))
  (audren-reset)
  (audout-reset)
  (audin-reset)
  nil)

;; audio's part of OBJ-FREED (hooks.lisp): a device's events go with it
(defun audio-obj-freed (o)
  (declare (type (unsigned-byte 32) o))
  (when (= (aref *obj-iface* o) (iface-of "nn::audio::detail::IAudioDevice"))
    (dotimes (i audio-device-events) (event-unref (aref *audio-device-ev* (+ (* o audio-device-events) i)))))
  (when (= (aref *obj-iface* o) (iface-of "nn::audio::detail::IAudioOut"))
    (audout-free (aref *obj-data* o)))
  (when (= (aref *obj-iface* o) (iface-of "nn::audio::detail::IAudioIn"))
    (audin-free (aref *obj-data* o)))
  ;; a decoder's slot and its stream decoders go back to the pool
  (when (= (aref *obj-iface* o) (iface-of "nn::codec::detail::IHardwareOpusDecoder"))
    (hwopus-free (aref *obj-data* o)))
  (when (= (aref *ar-open* o) 1)
    (audren-wait-dsp)
    (when (= (aref *ar-open* o) 1)
      (event-unref (aref *ar-ev* o))
      (ard-close (aref *ar-slot* o))
      (setf (aref *ar-open* o) 0 (aref *ar-ev* o) event-max)
      (when (> *ar-open-count* 0) (setq *ar-open-count* (- *ar-open-count* 1)))))
  nil)

;;; ---- the device ---------------------------------------------------------------------------------

;; the bytes of STR and its NUL at A
(defmacro audio-put-cstr (a str)
  `(progn ,@(loop for c across str for i from 0 collect `(ww8 (+ ,a ,i) ,(char-code c)))
          (ww8 (+ ,a ,(length str)) 0)
          nil))

;; whether the bytes at A (SIZE bytes cap) match STR as a C string
(defmacro audio-cstr-p (a size str)
  (let ((n (gensym "N")))
    `(let ((,n (min ,size audio-name-size)))
       (declare (type (unsigned-byte 64) ,n))
       (and (/= ,a 0) (>= ,n ,(length str))
            ,@(loop for c across str for i from 0 collect `(= (wr8 (+ ,a ,i)) ,(char-code c)))
            (or (= ,n ,(length str)) (= (wr8 (+ ,a ,(length str))) 0))))))

(defmacro audio-write-cstr (a size str)
  (let ((n (gensym "N")))
    `(let ((,n (min ,size audio-name-size)))
       (declare (type (unsigned-byte 64) ,n))
       (when (and (/= ,a 0) (>= ,n ,(+ (length str) 1)))
         (dotimes (i ,n) (ww8 (+ ,a i) 0))
         (audio-put-cstr ,a ,str))
       nil)))

(defun audio-write-name (a size)
  "the device's name at A, zero-padded to SIZE bytes (0x100 at most)"
  (declare (type (unsigned-byte 64) a size))
  (audio-write-cstr a size "AudioTvOutput"))

(defun audout-write-name (a size)
  "the audio out device name at A, zero-padded to SIZE bytes (0x100 at most)"
  (declare (type (unsigned-byte 64) a size))
  (audio-write-cstr a size "DeviceOut"))

(defun audin-write-name (a size)
  "the audio in device name at A, zero-padded to SIZE bytes (0x100 at most)"
  (declare (type (unsigned-byte 64) a size))
  (audio-write-cstr a size "DeviceIn"))

(defun audio-list-names (a size)
  "the device's name into a list of names at A of SIZE bytes -> the names written"
  (declare (type (unsigned-byte 64) a size))
  (if (or (= a 0) (< size audio-name-size))
      0
      (progn (audio-write-name a size) 1)))

(defun audout-list-names (a size)
  "the audio out's device name into a list at A of SIZE bytes -> count"
  (declare (type (unsigned-byte 64) a size))
  (if (or (= a 0) (< size audio-name-size))
      0
      (progn (audout-write-name a size) 1)))

(defun audio-device-p (a size)
  "whether the name at A of SIZE bytes is the device's"
  (declare (type (unsigned-byte 64) a size))
  (and (audio-cstr-p a size "AudioTvOutput") (>= (min size audio-name-size) 14)))

(defun audout-name-ok-p (a size)
  "whether the requested device name at A (SIZE bytes) is empty or DeviceOut"
  (declare (type (unsigned-byte 64) a size))
  (or (= a 0) (= size 0) (= (wr8 a) 0) (audio-cstr-p a size "DeviceOut")))

(defun audin-list-names (a size)
  "list available audio in devices into A of SIZE bytes -> count (+AUDIO-IN-MICROPHONE+)"
  (declare (type (unsigned-byte 64) a size))
  (if (or (= +audio-in-microphone+ 0) (= a 0) (< size audio-name-size))
      0
      (progn (audin-write-name a size) 1)))

(defun audin-name-ok-p (a size)
  "whether the requested input device name at A (SIZE bytes) is empty, DeviceIn or VirtualAudioIn"
  (declare (type (unsigned-byte 64) a size))
  (or (= a 0) (= size 0) (= (wr8 a) 0)
      (audio-cstr-p a size "DeviceIn")
      (audio-cstr-p a size "VirtualAudioIn")))

(declaim (type (unsigned-byte 32) *ai-made* *ai-ch-made*))
(defparameter *ai-made* 0)
(defparameter *ai-ch-made* 2)

(defun audin-open (svc-name params name name-size name-out name-out-size)
  "open a silent IAudioIn slot for PARAMS -> result, populating *AI-MADE* and *AI-CH-MADE*"
  (declare (type (unsigned-byte 64) svc-name params name name-size name-out name-out-size))
  (setq *ai-made* 0 *ai-ch-made* 2)
  (when (not (audin-name-ok-p name name-size))
    (return-from audin-open rc-audio-not-found))
  (let ((slot audin-max))
    (declare (type (unsigned-byte 32) slot))
    (dotimes (i audin-max)
      (when (and (= slot audin-max) (= (aref *ai-used* i) 0)) (setq slot i)))
    (when (= slot audin-max)
      (return-from audin-open rc-audio-too-many-open))
    (let ((e (event-new 0)))
      (declare (type (unsigned-byte 32) e))
      (when (= e event-max)
        (return-from audin-open rc-out-of-handles))
      (let ((o (obj-new (iface-of "nn::audio::detail::IAudioIn") svc-name)))
        (declare (type (unsigned-byte 32) o))
        (when (= o obj-max)
          (event-unref e)
          (return-from audin-open rc-out-of-handles))
        (let* ((req-ch (audio-r16 (+ params 4)))
               (ch (case req-ch ((1 2) req-ch) (otherwise 2))))
          (declare (type (unsigned-byte 32) req-ch ch))
          (setf (aref *obj-data* o) slot
                (aref *ai-used* slot) 1
                (aref *ai-started* slot) 0
                (aref *ai-channels* slot) ch
                (aref *ai-gain* slot) audio-volume-one
                (aref *ai-ev* slot) e
                (aref *ai-first* slot) 0
                (aref *ai-nrel* slot) 0
                (aref *ai-nqueued* slot) 0)
          (audin-write-name name-out name-out-size)
          (setq *ai-made* (+ o 1) *ai-ch-made* ch)
          rc-ok)))))

(defun audin-release-all (s)
  "move all queued audio in buffers on slot S to released -> count moved"
  (declare (type (unsigned-byte 32) s))
  (let ((n (aref *ai-nqueued* s)))
    (declare (type (unsigned-byte 32) n))
    (setf (aref *ai-nrel* s) (+ (aref *ai-nrel* s) n)
          (aref *ai-nqueued* s) 0)
    n))

(defun audin-append (s tag buf buf-size)
  "append an AudioInBuffer at BUF with TAG to slot S, filling mapped PCM with silence"
  (declare (type (unsigned-byte 32) s) (type (unsigned-byte 64) tag buf buf-size))
  (when (or (= buf 0) (and (/= buf-size 0) (not (vm-mapped buf (min buf-size #x28)))))
    (return-from audin-append rc-audio-operation-failed))
  (when (>= (+ (aref *ai-nrel* s) (aref *ai-nqueued* s)) audin-buffers)
    (return-from audin-append rc-audio-buffer-ring-full))
  (let ((samples 0) (cap 0) (dsize 0) (doff 0))
    (declare (type (unsigned-byte 64) samples cap dsize doff))
    (when (>= buf-size #x20)
      (setq samples (wr64 (+ buf 8))
            cap (wr64 (+ buf 16))
            dsize (wr64 (+ buf 24)))
      (when (>= buf-size audout-buffer-size)
        (setq doff (wr64 (+ buf 32)))))
    (let* ((idx (+ (* s audin-buffers)
                   (mod (+ (aref *ai-first* s) (aref *ai-nrel* s) (aref *ai-nqueued* s)) audin-buffers)))
           (off (if (> doff cap) 0 doff))
           (nbytes (if (< dsize #x100000) dsize #x100000)))
      (declare (type (unsigned-byte 32) idx) (type (unsigned-byte 64) off nbytes))
      (when (and (/= samples 0) (> nbytes 0) (<= off cap) (<= dsize (- cap off))
                 (<= off (- #xFFFFFFFFFFFFFFFF samples)) (vm-mapped (+ samples off) nbytes))
        (dotimes (i nbytes) (ww8 (+ samples off i) 0)))
      (setf (aref *ai-tag* idx) tag
            (aref *ai-nqueued* s) (+ (aref *ai-nqueued* s) 1))
      (when (= (aref *ai-started* s) 1)
        (audin-release-all s)
        (when (/= (aref *ai-ev* s) event-max) (event-signal (aref *ai-ev* s))))
      rc-ok)))

(defun audin-released (s tags tags-size)
  "pop released audio in buffer tags into TAGS (TAGS-SIZE bytes) -> count popped"
  (declare (type (unsigned-byte 32) s) (type (unsigned-byte 64) tags tags-size))
  (when (= (aref *ai-started* s) 1) (audin-release-all s))
  (when (= tags 0) (return-from audin-released 0))
  (let* ((slots (floor tags-size 8))
         (max-out (if (< slots audin-buffers) slots audin-buffers))
         (base (* s audin-buffers))
         (n 0))
    (declare (type (unsigned-byte 64) slots max-out) (type (unsigned-byte 32) base n))
    (dotimes (k slots) (ww64 (+ tags (* k 8)) 0))
    (loop while (and (> (aref *ai-nrel* s) 0) (< n max-out)) do
      (ww64 (+ tags (* n 8)) (aref *ai-tag* (+ base (aref *ai-first* s))))
      (setf (aref *ai-first* s) (mod (+ (aref *ai-first* s) 1) audin-buffers)
            (aref *ai-nrel* s) (- (aref *ai-nrel* s) 1))
      (setq n (+ n 1)))
    n))

(defmacro audio-give-iface (var iface)
  (let ((o (gensym "OBJ")))
    `(let ((,o (obj-new (iface-of ,iface) (aref *obj-name* self))))
       (declare (type (unsigned-byte 32) ,o))
       (if (= ,o obj-max)
           rc-out-of-handles
           (progn (setq ,var (+ ,o 1)) rc-ok)))))

;; an IAudioDevice out into VAR, its events made -> the result
(defmacro audio-give-device (var)
  (let ((o (gensym "OBJ")))
    `(let ((,o (obj-new (iface-of "nn::audio::detail::IAudioDevice") (aref *obj-name* self))))
       (declare (type (unsigned-byte 32) ,o))
       (if (= ,o obj-max)
           rc-out-of-handles
           (progn
             (dotimes (i audio-device-events)
               (setf (aref *audio-device-ev* (+ (* ,o audio-device-events) i)) (event-new (if (< i 3) 1 0))))
             (setq ,var (+ ,o 1))
             rc-ok)))))

(defun audio-event (self i)
  "a handle to event I of device SELF -> the handle, or 0"
  (declare (type (unsigned-byte 32) self i))
  (let ((e (aref *audio-device-ev* (+ (* self audio-device-events) i))))
    (declare (type (unsigned-byte 32) e))
    (if (>= e event-max) 0 (event-new-handle e))))

(defmacro audio-event-out (var self i)
  `(progn (setq ,var (audio-event ,self ,i)) (if (= ,var 0) rc-out-of-handles rc-ok)))

;;; ---- the renderer's work buffer --------------------------------------------------------------------

(defun audren-revision (rev)
  "the revision's number: 'REV' and its digit, or a bare number, as Eden's GetRevisionNum reads it"
  (declare (type (unsigned-byte 32) rev))
  (if (>= rev #x100) (ash (wrap 32 (- rev #x30564552)) -24) rev))

(defun audren-align (v a)
  (declare (type (unsigned-byte 64) v a))
  (logand (wrap 64 (+ v (- a 1))) (wrap 64 (lognot (- a 1)))))

(defmacro audren-add (var v) `(setq ,var (wrap 64 (+ ,var ,v))))

(defun audren-work-size (p)
  "the work buffer's size for the AudioRendererParameterInternal at P (ScarletNX's work_buffer_size)"
  (declare (type (unsigned-byte 64) p))
  (let* ((samples (wr32 (+ p 4))) (mix-buffers (wr32 (+ p 8))) (sub-mixes (wr32 (+ p 12)))
         (voices (wr32 (+ p 16))) (sinks (wr32 (+ p 20))) (effects (wr32 (+ p 24))) (perf (wr32 (+ p 28)))
         (splitters (wr32 (+ p 36))) (dests (wr32 (+ p 40))) (rev (audren-revision (wr32 (+ p 48))))
         (mixes (+ sub-mixes 1)) (size 0))
    (declare (type (unsigned-byte 64) samples mix-buffers sub-mixes voices sinks effects perf splitters dests mixes
                   size)
             (type (unsigned-byte 32) rev))
    (audren-add size (audren-align (* mix-buffers 4) #x40))
    (audren-add size (* sub-mixes 256 4))                   ; the submixes' effect order
    (audren-add size (* mixes #x940))                       ; MixInfo
    (audren-add size (* voices (+ #x220 #x70 #x100)))       ; VoiceInfo, VoiceChannelResource, VoiceState
    (audren-add size (+ (audren-align (* mixes 8) #x10) (audren-align (* voices 8) #x10)))
    (audren-add size (audren-align (wrap 64 (* (+ (* (+ sinks sub-mixes) 240 4) (* samples 4)) (+ mix-buffers 6)))
                                   #x40))
    (when (>= rev 2)                                        ; the mix graph's nodes and edges, then the splitters
      (audren-add size (audren-align (wrap 64 (+ (* mixes 16)
                                                 (audren-align (+ (floor (wrap 64 (* mixes mixes)) 8) 1) #x10)))
                                     #x10))
      (audren-add size (+ (* dests #xE0) (* splitters #x20)))
      (when (>= rev 5) (audren-add size (audren-align (* dests 4) #x10))))
    (audren-add size (* (+ effects (* voices 4)) #x20))     ; MemoryPoolInfo
    (when (>= rev 9) (audren-add size (* effects #x80)))    ; EffectResultState
    (setq size (audren-align (wrap 64 (+ size #x50)) #x40))
    (audren-add size (* (+ sinks sub-mixes) #x280))         ; UpsamplerInfo
    (audren-add size (* effects #x1B0))                     ; EffectInfoBase
    (audren-add size (audren-align (* voices #x100) #x40))
    (audren-add size (* sinks #x170))
    (when (>= rev 9) (audren-add size (* effects #x80)))
    (when (/= perf 0)
      (audren-add size (audren-align (wrap 64 (+ (* (+ #x18 (* (+ voices effects sinks mixes 1) #x18) (* 100 #x18))
                                                    (+ perf 1))
                                                 #xC0))
                                     #x100)))
    (audren-add size (+ #x18000 (* (- #x40 1) 2)))          ; the command buffer
    (audren-align size #x1000)))

;;; ---- the renderers -----------------------------------------------------------------------------------

(declaim (type (unsigned-byte 32) *ar-made*))
(defparameter *ar-made* 0)                              ; the renderer AUDREN-OPEN made: its object index + 1

(defun audren-open (name params process work work-size manual)
  "a renderer of the AudioRendererParameterInternal at PARAMS into *AR-MADE* -> the result (ScarletNX's
   open_renderer, the counts audren_state_new takes)"
  (declare (type (unsigned-byte 64) name params work-size) (type (unsigned-byte 32) process work manual))
  (setq *ar-made* 0)
  (let ((rate (wr32 params)) (frame (wr32 (+ params 4))) (buffers (wr32 (+ params 8)))
        (submixes (wr32 (+ params 12))) (voices (wr32 (+ params 16))) (sinks (wr32 (+ params 20)))
        (effects (wr32 (+ params 24))))
    (declare (type (unsigned-byte 32) rate frame buffers submixes voices sinks effects))
    (cond ((> (audren-revision (wr32 (+ params 48))) audio-revision) rc-audio-invalid-revision)
          ((= process 0) rc-audio-invalid-handle)
          ((or (= rate 0) (= frame 0) (> frame 1024) (> buffers #x400) (> submixes #x100) (> voices #x400)
               (> sinks #x40) (> effects #x100))
           (ipc-say 1 "audren: cannot open a renderer of " (udec voices) " voices, " (udec submixes) " submixes, "
                    (udec effects) " effects, " (udec sinks) " sinks at " (udec rate) " Hz")
           rc-audio-operation-failed)
          (t
           (let ((o (obj-new (iface-of "nn::audio::detail::IAudioRenderer") name)))
             (declare (type (unsigned-byte 32) o))
             (if (= o obj-max)
                 rc-out-of-handles
                 (let* ((splitters (wr32 (+ params 36)))
                        (dests (wr32 (+ params 40)))
                        (e (if (= manual 1) event-max (event-new 0)))
                        (k (progn (audren-wait-dsp)
                                  (ard-open rate frame buffers submixes voices sinks effects splitters dests))))
                   (declare (type (unsigned-byte 32) splitters dests e k))
                   (setf (aref *ar-slot* o) k)
                   (cond
                     ((= k ard-slots)
                      (ipc-say 1 "audren: cannot open a renderer: " (udec ard-slots) " are open")
                      (when (/= e event-max) (event-unref e))
                      (obj-unref o)
                      rc-audio-operation-failed)
                     ((and (= manual 0) (= e event-max))
                      (ard-close k)
                      (obj-unref o)
                      rc-out-of-handles)
                     (t
                      (setf (aref *ar-open* o) 1 (aref *ar-ev* o) e (aref *ar-state* o) audren-stopped
                            (aref *ar-manual* o) manual (aref *ar-rate* o) rate (aref *ar-samples* o) frame
                            (aref *ar-mix-buffers* o) buffers (aref *ar-voices* o) voices
                            (aref *ar-effects* o) effects (aref *ar-sinks* o) sinks (aref *ar-limit* o) 100
                            (aref *ar-drop* o) audio-volume-one (aref *ar-work* o) work
                            (aref *ar-work-size* o) work-size (aref *ar-frames* o) 0)
                      (setq *ar-open-count* (+ *ar-open-count* 1)
                            *ar-made* (+ o 1))
                      (when (and (audren-thread-active-p) (= manual 0))
                        (let ((now (clock-now)))
                          (declare (type (unsigned-byte 64) now))
                          (when (and (= *ar-open-count* 1)
                                     (> now (+ *audren-next* (* audren-behind-max audren-frame-us))))
                            (setq *audren-next* (+ now audren-frame-us))))
                        (sched-unit-wake +audren-unit+))
                      rc-ok)))))))))

(defun audren-close (o)
  "close renderer object O (for native nn::audio renderer hooks)"
  (declare (type (unsigned-byte 32) o))
  (when (and (< o obj-max) (= (aref *ar-open* o) 1)) (obj-unref o))
  nil)

(defun audren-rev-digit (rev)
  "the number in a revision, 'REV' and '0' + n, 0 below '0' (ScarletNX's rev_number)"
  (declare (type (unsigned-byte 32) rev))
  (let ((c (ldb (byte 8 24) rev))) (declare (type (unsigned-byte 32) c)) (if (< c #x30) 0 (- c #x30))))

(defun audren-update (o in in-size out out-size)
  "RequestUpdate of renderer O: the input at IN checked, the output at OUT written -> the result (ScarletNX's
   audren_update and audren_state_update, with no DSP)"
  (declare (type (unsigned-byte 32) o) (type (unsigned-byte 64) in in-size out out-size))
  (audren-wait-dsp)
  (when (or (>= o 128) (= (aref *ar-open* o) 0))
    (return-from audren-update rc-audio-invalid-handle))
  (if (or (= in 0) (= out 0) (< in-size #x40))
      rc-audio-invalid-update-info                      ; not even an update's header
      (let* ((rev (wr32 in)) (revn (audren-rev-digit rev))
             (h1 (wr32 (+ in 4))) (h2 (wr32 (+ in 8))) (h3 (wr32 (+ in 12))) (h4 (wr32 (+ in 16)))
             (h5 (wr32 (+ in 20))) (h6 (wr32 (+ in 24))) (h7 (wr32 (+ in 28))) (h8 (wr32 (+ in 32)))
             (h9 (wr32 (+ in 36)))
             (need (+ #x40 h1 h2 h3 h4 h5 h6 h7 h8 h9))
             (voices (aref *ar-voices* o)) (effects (aref *ar-effects* o)) (sinks (aref *ar-sinks* o))
             (npools (+ effects (* voices 4)))
             (voice-size (if (>= revn 15) #x188 #x170))
             (eff-out (if (>= revn 9) #x90 #x10))
             (o-mp (* npools #x10)) (o-vo (* voices #x10)) (o-ef (* effects eff-out)) (o-sk (* sinks #x20))
             (o-ri (if (>= revn 5) #x10 0))
             (total (+ #x40 o-mp o-vo o-ef o-sk #x10 #xB0 o-ri))
             (pools (+ in #x40 h1)) (effs (+ pools h2 h4 h3)) (mixes (+ effs h5 h9)))
        (declare (type (unsigned-byte 32) rev revn h1 h2 h3 h4 h5 h6 h7 h8 h9 voices effects sinks npools voice-size
                       eff-out o-mp o-vo o-ef o-sk o-ri)
                 (type (unsigned-byte 64) need total pools effs mixes))
        (cond ((> need in-size) rc-audio-invalid-update-info)
              ;; the opened renderer's counts fix the sections' sizes
              ((or (/= h2 (* npools #x20)) (/= h3 (* voices voice-size)) (/= h4 (* voices #x70))
                   (/= h5 (* effects #xC0)) (/= h7 (* sinks #x140)))
               rc-audio-invalid-update-info)
              ((> total out-size) rc-audio-insufficient-buffer)
              ;; the revision and the splitters are taken before the mixes are checked, as ScarletNX does
              ((progn (ard-begin (aref *ar-slot* o) rev (+ effs h5) h9) nil) rc-ok)
              ;; from revision 7 the mixes have a header of 32 bytes with their count
              ((and (>= revn 7)
                    (or (< h6 #x20) (/= h6 (+ #x20 (* (wr32 (+ mixes 4)) #x930)))))
               rc-audio-invalid-update-info)
              (t
               (let ((nq (ash total -3)))
                 (declare (type (unsigned-byte 64) nq))
                 (dotimes (i (wrap 32 nq)) (ww64 (+ out (* 8 i)) 0))
                 (when (/= (logand total 4) 0)
                   (ww32 (+ out (* 8 nq)) 0)))
               (ww32 out rev)
               (ww32 (+ out 4) #xB0)
               (ww32 (+ out 8) o-mp)
               (ww32 (+ out 12) o-vo)
               (ww32 (+ out 20) o-ef)
               (ww32 (+ out 28) o-sk)
               (ww32 (+ out 32) #x10)
               (ww32 (+ out 40) o-ri)
               (ww32 (+ out 60) total)
               ;; the pools: RequestAttach (4) is Attached (5), RequestDetach (2) Detached (3)
               (dotimes (i npools)
                 (let ((st (wr32 (+ pools (* i #x20) #x10))))
                   (declare (type (unsigned-byte 32) st))
                   (ww32 (+ out #x40 (* i #x10)) (cond ((= st 4) 5) ((= st 2) 3) (t st)))))
               ;; the voice channel resources, then the voices (audrdsp.lisp), each with its out: the samples
               ;; played and the wave buffers consumed
               (let ((k (aref *ar-slot* o)) (vin (+ pools h2 h4)) (v2 (if (>= revn 15) 1 0)))
                 (declare (type (unsigned-byte 32) k v2) (type (unsigned-byte 64) vin))
                 (dotimes (i voices) (ard-res-update k i (+ pools h2 (* i #x70))))
                 (dotimes (i voices)
                   (ard-voice-update k i (+ vin (* i voice-size)) (+ out #x40 o-mp (* i #x10)) v2))
                 ;; the effects, each with its out: Used (3) while enabled, else Removed (4)
                 (dotimes (i effects)
                   (ard-effect-update k i (+ effs (* i #xC0)) revn)
                   (ww8 (+ out #x40 o-mp o-vo (* i eff-out)) (if (/= (wr8 (+ effs (* i #xC0) 2)) 0) 3 4)))
                 (ard-mixes-update k mixes h6 revn)
                 ;; the sinks, each with its out: a circular buffer's write offset two frames before
                 (dotimes (i sinks)
                   (ard-sink-update k i (+ mixes h6 (* i #x140)) (+ out #x40 o-mp o-vo o-ef (* i #x20)))))
               ;; the rendering info: the frames rendered
               (when (/= o-ri 0) (ww64 (+ out (- total o-ri)) (aref *ar-frames* o)))
               rc-ok)))))

;; audio's part of SERVICES-TICK (hooks.lisp): each audio frame due at virtual time NOW counts a frame of each
;; started renderer and signals each renderer's event (ScarletNX's audio_clock)
(defun audren-tick (now)
  (declare (type (unsigned-byte 64) now))
  (dotimes (k (+ audren-behind-max 1))
    (when (>= now *audren-next*)
      (audren-wait-dsp)
      (when (>= now *audren-next*)
        (let ((n (audren-snapshot-started))
              (gain (bits-f32 *audio-volume*)))
          (declare (type (unsigned-byte 32) n) (type single-float gain))
          (when (> n 0)
            (aout-reserve-stage)
            (if (sched-host-mode-p)
                (let ((me (host-sched-self))
                      (saved-cur *thr-current*)
                      (kp *k-parked*) (kt *k-todo*) (ks *k-svc-switched*))
                  (declare (type (unsigned-byte 32) me saved-cur) (type (unsigned-byte 8) kp kt ks))
                  (when (< me thread-max)
                    (hook-suspend-save me)
                    (ipc-suspend-save me))
                  (setq *k-parked* 0 *k-todo* 0 *k-svc-switched* 0
                        *ar-dsp-busy* 1)
                  (sched-host-unlock-step)
                  (without-lock (machine)
                    (ard-host-begin)
                    (dotimes (i n)
                      (let ((slot (aref *ar-tick-slot* i)))
                        (declare (type (unsigned-byte 32) slot))
                        (ard-frame slot)
                        (ard-host-add slot)))
                    (ard-host-end gain))
                  (sched-host-relock-step saved-cur)
                  (loop while (and (= *sched-world-stop* 1) (/= sched::*sched-world-who* me))
                        do (sched-park-world-wait me +sched-lc-step+))
                  (setq *thr-current* saved-cur
                        *k-parked* kp *k-todo* kt *k-svc-switched* ks)
                  (when (< me thread-max)
                    (ipc-suspend-restore me)
                    (hook-suspend-restore me))
                  (ard-flush-warnings)
                  (setq *ar-dsp-busy* 0)
                  (sched-wmask-wake-all *ar-dsp-wait-mask*))
                (progn
                  (without-lock (machine)
                    (ard-host-begin)
                    (dotimes (i n)
                      (let ((slot (aref *ar-tick-slot* i)))
                        (declare (type (unsigned-byte 32) slot))
                        (ard-frame slot)
                        (ard-host-add slot)))
                    (ard-host-end gain))
                  (ard-flush-warnings))))
          (audren-complete-frame n now)))))
  nil)

(defun audren-next-deadline ()
  "when a waiting thread waits on an open renderer's event, the next audio frame's time; else NO-DEADLINE"
  (when (= *ar-open-count* 0) (return-from audren-next-deadline no-deadline))
  (let ((found 0) (seen 0))
    (declare (type (unsigned-byte 8) found) (type (unsigned-byte 32) seen))
    (dotimes (o 128)
      (when (= (aref *ar-open* o) 1)
        (when (sync-waiting-event-p (aref *ar-ev* o))
          (setq found 1)
          (return))
        (setq seen (+ seen 1))
        (when (>= seen *ar-open-count*) (return))))
    (if (= found 1)
        (if (and (audren-thread-active-p) (/= *ar-dsp-busy* 0))
            (+ (clock-now) audren-busy-poll-us)
            *audren-next*)
        no-deadline)))

;;; ---- audout:u (IAudioOutManager, IAudioOut) -------------------------------------------------------

(defun audout-frames-in (us)
  "48 kHz frames elapsed in US microseconds without 64-bit overflow"
  (declare (type (unsigned-byte 64) us))
  (+ (* (floor us 1000) 48) (floor (* (mod us 1000) 48) 1000)))

(defun audio-r16 (a)
  "read unsigned 16-bit little-endian integer at guest address A"
  (declare (type (unsigned-byte 64) a))
  (wr16 a))

(defun audout-mix-pcm (pcm ch vol-bits frame-start n)
  "emit N 48 kHz frames starting at FRAME-START from guest PCM (CH channels, VOL-BITS f32) to AUDIO-PUT"
  (declare (type (unsigned-byte 64) pcm) (type (unsigned-byte 32) ch vol-bits frame-start n))
  (when (and (/= pcm 0) (> n 0))
    (let ((gain (* (bits-f32 vol-bits) (bits-f32 *audio-volume*)))
          (stride (* ch 2))
          (inv32768 #.(/ 1.0 32768.0)))
      (declare (type single-float gain inv32768) (type (unsigned-byte 32) stride))
      (if (= ch 2)
          (let ((base (+ pcm (* frame-start 4))))
            (declare (type (unsigned-byte 64) base))
            (dotimes (j n)
              (let* ((w (wr32 (+ base (* j 4))))
                     (fl (* (float (sext 16 (ldb (byte 16 0) w)) 1.0) inv32768))
                     (fr (* (float (sext 16 (ldb (byte 16 16) w)) 1.0) inv32768))
                     (sl (* gain fl))
                     (sr (* gain fr)))
                (declare (type (unsigned-byte 32) w) (type single-float fl fr sl sr))
                (audio-put (max -1.0 (min 1.0 sl)) (max -1.0 (min 1.0 sr))))))
          (dotimes (j n)
            (let* ((base (+ pcm (* (+ frame-start j) stride)))
                   (fl (* (float (sext 16 (audio-r16 base)) 1.0) inv32768))
                   (fr (if (= ch 1) fl (* (float (sext 16 (audio-r16 (+ base 2))) 1.0) inv32768)))
                   (l fl)
                   (r fr))
              (declare (type (unsigned-byte 64) base) (type single-float fl fr l r))
              ;; UNVERIFIED: derived from ScarletNX audio_downmix.h — 4ch/5.1ch surround downmix to stereo
              (cond ((= ch 4)
                     (let ((rl (* (float (sext 16 (audio-r16 (+ base 4))) 1.0) inv32768))
                           (rr (* (float (sext 16 (audio-r16 (+ base 6))) 1.0) inv32768)))
                       (declare (type single-float rl rr))
                       (setq l (+ fl (* 0.707 rl)) r (+ fr (* 0.707 rr)))))
                    ((>= ch 6)
                     (let ((fc (* (float (sext 16 (audio-r16 (+ base 4))) 1.0) inv32768))
                           (lfe (* (float (sext 16 (audio-r16 (+ base 6))) 1.0) inv32768))
                           (rl (* (float (sext 16 (audio-r16 (+ base 8))) 1.0) inv32768))
                           (rr (* (float (sext 16 (audio-r16 (+ base 10))) 1.0) inv32768)))
                       (declare (type single-float fc lfe rl rr))
                       (let ((mid (+ (* 0.707 fc) (* 0.251 lfe))))
                         (declare (type single-float mid))
                         (setq l (+ fl mid (* 0.707 rl)) r (+ fr mid (* 0.707 rr)))))))
              (let ((sl (* gain l)) (sr (* gain r)))
                (declare (type single-float sl sr))
                (audio-put (max -1.0 (min 1.0 sl)) (max -1.0 (min 1.0 sr)))))))))
  nil)

(defun audout-advance (s now)
  "advance audio out slot S to virtual time NOW (us), releasing finished buffers and signaling its event -> count"
  (declare (type (unsigned-byte 32) s) (type (unsigned-byte 64) now))
  (when (or (= (aref *ao-started* s) 0) (= (aref *ao-nqueued* s) 0) (< now (aref *ao-t0* s)))
    (return-from audout-advance 0))
  (when (/= *ar-dsp-busy* 0)
    (audren-wait-dsp)
    (when (or (= (aref *ao-started* s) 0) (= (aref *ao-nqueued* s) 0) (< now (aref *ao-t0* s)))
      (return-from audout-advance 0)))
  (let* ((elapsed (audout-frames-in (- now (aref *ao-t0* s))))
         (done (aref *ao-t0-frames* s))
         (avail (if (> elapsed done) (- elapsed done) 0))
         (released 0)
         (base (* s audout-buffers)))
    (declare (type (unsigned-byte 64) elapsed avail) (type (unsigned-byte 32) done released base))
    (loop while (> (aref *ao-nqueued* s) 0) do
      (let* ((idx (+ base (mod (+ (aref *ao-first* s) (aref *ao-nrel* s)) audout-buffers)))
             (hp (aref *ao-head-played* s))
             (tot (aref *ao-frames* idx))
             (left (if (< hp tot) (- tot hp) 0))
             (n (if (< avail left) avail left)))
        (declare (type (unsigned-byte 32) idx hp tot left n))
        (audout-mix-pcm (aref *ao-pcm* idx) (aref *ao-channels* s) (aref *ao-volume* s)
                        (aref *ao-head-played* s) n)
        (setf (aref *ao-head-played* s) (+ (aref *ao-head-played* s) n)
              (aref *ao-t0-frames* s) (+ (aref *ao-t0-frames* s) n)
              (aref *ao-played* s) (+ (aref *ao-played* s) n))
        (setq avail (- avail n))
        (when (< (aref *ao-head-played* s) (aref *ao-frames* idx)) (return))
        (setf (aref *ao-head-played* s) 0
              (aref *ao-nrel* s) (+ (aref *ao-nrel* s) 1)
              (aref *ao-nqueued* s) (- (aref *ao-nqueued* s) 1))
        (setq released (+ released 1))))
    (when (= (aref *ao-nqueued* s) 0)
      (setf (aref *ao-t0* s) now (aref *ao-t0-frames* s) 0))
    (when (and (> released 0) (/= (aref *ao-ev* s) event-max))
      (event-signal (aref *ao-ev* s)))
    released))

(defun audout-release-all (s)
  "move all queued buffers on slot S to released -> count moved"
  (declare (type (unsigned-byte 32) s))
  (let ((n (aref *ao-nqueued* s)))
    (declare (type (unsigned-byte 32) n))
    (setf (aref *ao-nrel* s) (+ (aref *ao-nrel* s) n)
          (aref *ao-nqueued* s) 0
          (aref *ao-head-played* s) 0)
    n))

(defun audout-tick (now)
  "advance every open audio out up to NOW (us)"
  (declare (type (unsigned-byte 64) now))
  (dotimes (s audout-max)
    (when (= (aref *ao-used* s) 1)
      (audout-advance s now)))
  nil)

(defun audout-next-deadline ()
  "earliest completion time of a started audio out buffer whose event is waited on, else NO-DEADLINE"
  (let ((best no-deadline)
        (now (clock-now)))
    (declare (type (unsigned-byte 64) best now))
    (dotimes (s audout-max)
      (when (and (= (aref *ao-used* s) 1) (= (aref *ao-started* s) 1) (> (aref *ao-nqueued* s) 0)
                 (/= (aref *ao-ev* s) event-max) (sync-waiting-event-p (aref *ao-ev* s)))
        (let* ((idx (+ (* s audout-buffers) (mod (+ (aref *ao-first* s) (aref *ao-nrel* s)) audout-buffers)))
               (hp (aref *ao-head-played* s))
               (tot (aref *ao-frames* idx))
               (left (if (< hp tot) (- tot hp) 0))
               (need (+ (aref *ao-t0-frames* s) left))
               (dl (+ (aref *ao-t0* s) (ceiling (* need 1000) 48))))
          (declare (type (unsigned-byte 32) idx hp tot left) (type (unsigned-byte 64) need dl))
          (when (< dl now) (setq dl now))
          (when (< dl best) (setq best dl)))))
    best))

(declaim (type (unsigned-byte 32) *ao-made* *ao-ch-made*))
(defparameter *ao-made* 0)
(defparameter *ao-ch-made* 2)

(defun audout-open (svc-name params name name-size name-out name-out-size)
  "open an IAudioOut slot for PARAMS -> result, populating *AO-MADE* and *AO-CH-MADE*"
  (declare (type (unsigned-byte 64) svc-name params name name-size name-out name-out-size))
  (setq *ao-made* 0 *ao-ch-made* 2)
  (when (not (audout-name-ok-p name name-size))
    (return-from audout-open rc-audio-not-found))
  (let ((slot audout-max))
    (declare (type (unsigned-byte 32) slot))
    (dotimes (i audout-max)
      (when (and (= slot audout-max) (= (aref *ao-used* i) 0)) (setq slot i)))
    (when (= slot audout-max)
      (return-from audout-open rc-audio-too-many-open))
    (let ((e (event-new 0)))
      (declare (type (unsigned-byte 32) e))
      (when (= e event-max)
        (return-from audout-open rc-out-of-handles))
      (let ((o (obj-new (iface-of "nn::audio::detail::IAudioOut") svc-name)))
        (declare (type (unsigned-byte 32) o))
        (when (= o obj-max)
          (event-unref e)
          (return-from audout-open rc-out-of-handles))
        (let* ((req-ch (audio-r16 (+ params audout-params-channels-at)))
               (ch (case req-ch ((1 2 4 6) req-ch) (otherwise 2))))
          (declare (type (unsigned-byte 32) req-ch ch))
          (setf (aref *obj-data* o) slot
                (aref *ao-used* slot) 1
                (aref *ao-started* slot) 0
                (aref *ao-channels* slot) ch
                (aref *ao-volume* slot) audio-volume-one
                (aref *ao-ev* slot) e
                (aref *ao-first* slot) 0
                (aref *ao-nrel* slot) 0
                (aref *ao-nqueued* slot) 0
                (aref *ao-head-played* slot) 0
                (aref *ao-t0* slot) 0
                (aref *ao-t0-frames* slot) 0
                (aref *ao-played* slot) 0)
          (audout-write-name name-out name-out-size)
          (setq *ao-made* (+ o 1) *ao-ch-made* ch)
          rc-ok)))))

(defun audout-append (s tag buf buf-size)
  "append an AudioOutBuffer at BUF (BUF-SIZE bytes) with TAG to slot S -> result"
  (declare (type (unsigned-byte 32) s) (type (unsigned-byte 64) tag buf buf-size))
  (audout-advance s (clock-now))
  (when (or (= buf 0) (and (/= buf-size 0) (not (vm-mapped buf (min buf-size #x28)))))
    (return-from audout-append rc-audio-operation-failed))
  (when (>= (+ (aref *ao-nrel* s) (aref *ao-nqueued* s)) audout-buffers)
    (return-from audout-append rc-audio-buffer-ring-full))
  (let ((samples 0) (cap 0) (dsize 0))
    (declare (type (unsigned-byte 64) samples cap dsize))
    (when (>= buf-size #x20)
      (setq samples (wr64 (+ buf audout-buffer-samples-at))
            cap (wr64 (+ buf audout-buffer-capacity-at))
            dsize (wr64 (+ buf audout-buffer-data-size-at))))
    ;; AudioOutBuffer's data_offset at +0x20 is left uninitialized by SetAudioOutBufferInfo: always play from samples
    (let* ((now (clock-now))
           (ch (aref *ao-channels* s))
           (dsize32 (if (< dsize #xFFFFFFFF) dsize #xFFFFFFFF))
           (frames (floor dsize32 (* ch 2)))
           (idx (+ (* s audout-buffers) (mod (+ (aref *ao-first* s) (aref *ao-nrel* s) (aref *ao-nqueued* s))
                                             audout-buffers)))
           (pcm-bytes (* frames ch 2))
           (pcm 0))
      (declare (type (unsigned-byte 64) now dsize32 pcm) (type (unsigned-byte 32) ch frames idx pcm-bytes))
      (when (and (= (aref *ao-started* s) 1) (= (aref *ao-nqueued* s) 0))
        (setf (aref *ao-t0* s) now (aref *ao-t0-frames* s) 0))
      (when (and (/= samples 0) (> frames 0) (<= dsize #xFFFFFFFF) (<= dsize cap) (vm-mapped samples pcm-bytes))
        (setq pcm samples))
      (setf (aref *ao-tag* idx) tag
            (aref *ao-frames* idx) frames
            (aref *ao-pcm* idx) pcm
            (aref *ao-nqueued* s) (+ (aref *ao-nqueued* s) 1))
      (when (= (aref *ao-started* s) 1) (audout-advance s now))
      rc-ok)))

(defun audout-released (s tags tags-size)
  "pop released buffer tags into TAGS (TAGS-SIZE bytes) -> count popped"
  (declare (type (unsigned-byte 32) s) (type (unsigned-byte 64) tags tags-size))
  (audout-advance s (clock-now))
  (when (= tags 0) (return-from audout-released 0))
  (let* ((slots (floor tags-size 8))
         (max-out (if (< slots audout-buffers) slots audout-buffers))
         (base (* s audout-buffers))
         (n 0))
    (declare (type (unsigned-byte 64) slots max-out) (type (unsigned-byte 32) base n))
    (dotimes (k slots) (ww64 (+ tags (* k 8)) 0))
    (loop while (and (> (aref *ao-nrel* s) 0) (< n max-out)) do
      (ww64 (+ tags (* n 8)) (aref *ao-tag* (+ base (aref *ao-first* s))))
      (setf (aref *ao-first* s) (mod (+ (aref *ao-first* s) 1) audout-buffers)
            (aref *ao-nrel* s) (- (aref *ao-nrel* s) 1))
      (setq n (+ n 1)))
    n))

(defipc-command "nn::audio::detail::INativeAudioManager" 0 "GetAudioInManager"
  :out-objects ((manager "nn::audio::detail::IAudioInManager"))
  (audio-give-iface manager "nn::audio::detail::IAudioInManager"))

(defipc-command "nn::audio::detail::INativeAudioManager" 1 "GetAudioOutManager"
  :out-objects ((manager "nn::audio::detail::IAudioOutManager"))
  (audio-give-iface manager "nn::audio::detail::IAudioOutManager"))

(defipc-command "nn::audio::detail::INativeAudioManager" 2 "GetAudioRendererManager"
  :out-objects ((manager "nn::audio::detail::IAudioRendererManager"))
  (audio-give-iface manager "nn::audio::detail::IAudioRendererManager"))

(defipc-command "nn::audio::detail::IAudioOutManager" 0 "ListAudioOuts"
  :buffers ((names #x6 (bytes #x100)))
  :outs ((count u32))
  (setq count (audout-list-names names names-size)) rc-ok)

(defipc-command "nn::audio::detail::IAudioOutManager" 1 "OpenAudioOut"
  :args ((params "nn::audio::AudioOutParameter") (aruid aruid))
  :buffers ((name #x5 (bytes #x100)) (name-out #x6 (bytes #x100)))
  :handles ((process copy))
  :outs ((sample-rate u32) (channel-count u32) (sample-format u32) (state u32))
  :out-objects ((out "nn::audio::detail::IAudioOut"))
  (let ((r (audout-open (aref *obj-name* self) params name name-size name-out name-out-size)))
    (declare (type (unsigned-byte 32) r))
    (setq sample-rate audout-rate channel-count *ao-ch-made* sample-format audout-pcm-int16
          state audren-stopped out *ao-made*)
    r))

(defipc-command "nn::audio::detail::IAudioOutManager" 2 "ListAudioOutsAuto"
  :buffers ((names #x22 (bytes #x100)))
  :outs ((count u32))
  (setq count (audout-list-names names names-size)) rc-ok)

(defipc-command "nn::audio::detail::IAudioOutManager" 3 "OpenAudioOutAuto"
  :args ((params "nn::audio::AudioOutParameter") (aruid aruid))
  :buffers ((name #x21 (bytes #x100)) (name-out #x22 (bytes #x100)))
  :handles ((process copy))
  :outs ((sample-rate u32) (channel-count u32) (sample-format u32) (state u32))
  :out-objects ((out "nn::audio::detail::IAudioOut"))
  (let ((r (audout-open (aref *obj-name* self) params name name-size name-out name-out-size)))
    (declare (type (unsigned-byte 32) r))
    (setq sample-rate audout-rate channel-count *ao-ch-made* sample-format audout-pcm-int16
          state audren-stopped out *ao-made*)
    r))

(defipc-command "nn::audio::detail::IAudioOut" 0 "GetAudioOutState"
  :outs ((state u32))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (audout-advance s (clock-now))
    (setq state (if (= (aref *ao-started* s) 1) audren-started audren-stopped))
    rc-ok))

(defipc-command "nn::audio::detail::IAudioOut" 1 "Start"
  (let ((s (aref *obj-data* self))
        (now (clock-now)))
    (declare (type (unsigned-byte 32) s) (type (unsigned-byte 64) now))
    (audout-advance s now)
    (if (= (aref *ao-started* s) 1)
        rc-audio-operation-failed
        (progn
          (setf (aref *ao-started* s) 1 (aref *ao-t0* s) now (aref *ao-t0-frames* s) 0)
          (audout-advance s now)
          rc-ok))))

(defipc-command "nn::audio::detail::IAudioOut" 2 "Stop"
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (audout-advance s (clock-now))
    (when (= (aref *ao-started* s) 1)
      (setf (aref *ao-started* s) 0)
      (audout-release-all s)
      (when (/= (aref *ao-ev* s) event-max) (event-signal (aref *ao-ev* s))))
    rc-ok))

(defipc-command "nn::audio::detail::IAudioOut" 3 "AppendAudioOutBuffer"
  :args ((tag u64))
  :buffers ((buffer #x5 (bytes #x28)))
  (audout-append (aref *obj-data* self) tag buffer buffer-size))

(defipc-command "nn::audio::detail::IAudioOut" 4 "RegisterBufferEvent"
  :out-handles ((event copy))
  (let ((e (aref *ao-ev* (aref *obj-data* self))))
    (declare (type (unsigned-byte 32) e))
    (setq event (if (>= e event-max) 0 (event-new-handle e)))
    (if (= event 0) rc-out-of-handles rc-ok)))

(defipc-command "nn::audio::detail::IAudioOut" 5 "GetReleasedAudioOutBuffers"
  :buffers ((tags #x6 (bytes 8)))
  :outs ((count u32))
  (setq count (audout-released (aref *obj-data* self) tags tags-size))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioOut" 6 "ContainsAudioOutBuffer"
  :args ((tag u64))
  :outs ((contains b8))
  (let* ((s (aref *obj-data* self))
         (total (+ (aref *ao-nrel* s) (aref *ao-nqueued* s)))
         (base (* s audout-buffers))
         (found 0))
    (declare (type (unsigned-byte 32) s total base found))
    (audout-advance s (clock-now))
    (setq total (+ (aref *ao-nrel* s) (aref *ao-nqueued* s)))
    (dotimes (i total)
      (when (= (aref *ao-tag* (+ base (mod (+ (aref *ao-first* s) i) audout-buffers))) tag)
        (setq found 1)))
    (setq contains found)
    rc-ok))

(defipc-command "nn::audio::detail::IAudioOut" 7 "AppendAudioOutBufferAuto"
  :args ((tag u64))
  :buffers ((buffer #x21 (bytes #x28)))
  (audout-append (aref *obj-data* self) tag buffer buffer-size))

(defipc-command "nn::audio::detail::IAudioOut" 8 "GetReleasedAudioOutBuffersAuto"
  :buffers ((tags #x22 (bytes 8)))
  :outs ((count u32))
  (setq count (audout-released (aref *obj-data* self) tags tags-size))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioOut" 9 "GetAudioOutBufferCount"
  :outs ((count u32))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (audout-advance s (clock-now))
    (setq count (aref *ao-nqueued* s))
    rc-ok))

(defipc-command "nn::audio::detail::IAudioOut" 10 "GetAudioOutPlayedSampleCount"
  :outs ((count u64))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (audout-advance s (clock-now))
    (setq count (aref *ao-played* s))
    rc-ok))

(defipc-command "nn::audio::detail::IAudioOut" 11 "FlushAudioOutBuffers"
  :outs ((released b8))
  (let ((s (aref *obj-data* self))
        (now (clock-now)))
    (declare (type (unsigned-byte 32) s) (type (unsigned-byte 64) now))
    (audout-advance s now)
    (let ((started (aref *ao-started* s))
          (flushed 0))
      (declare (type (unsigned-byte 8) started) (type (unsigned-byte 32) flushed))
      (when (= started 1)
        (setq flushed (audout-release-all s))
        (when (and (/= flushed 0) (/= (aref *ao-ev* s) event-max))
          (event-signal (aref *ao-ev* s)))
        (setf (aref *ao-t0* s) now (aref *ao-t0-frames* s) 0))
      (setq released (if (/= flushed 0) 1 0))
      rc-ok)))

(defipc-command "nn::audio::detail::IAudioOut" 12 "SetAudioOutVolume"
  :args ((volume f32))
  (setf (aref *ao-volume* (aref *obj-data* self)) volume)
  rc-ok)

(defipc-command "nn::audio::detail::IAudioOut" 13 "GetAudioOutVolume"
  :outs ((volume f32))
  (setq volume (aref *ao-volume* (aref *obj-data* self)))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioRendererManager" 0 "OpenAudioRenderer"
  :args ((params "nn::audio::detail::AudioRendererParameterInternal") (work-buffer-size u64) (aruid aruid))
  :handles ((work-buffer copy) (process copy))
  :out-objects ((renderer "nn::audio::detail::IAudioRenderer"))
  (let ((r (audren-open (aref *obj-name* self) params process work-buffer work-buffer-size 0)))
    (declare (type (unsigned-byte 32) r))
    (setq renderer *ar-made*) r))

(defipc-command "nn::audio::detail::IAudioRendererManager" 1 "GetWorkBufferSize"
  :args ((params "nn::audio::detail::AudioRendererParameterInternal"))
  :outs ((size u64))
  (if (> (audren-revision (wr32 (+ params 48))) audio-revision)
      rc-audio-invalid-revision
      (progn (setq size (audren-work-size params)) rc-ok)))

(defipc-command "nn::audio::detail::IAudioRendererManager" 2 "GetAudioDeviceService"
  :args ((aruid "nn::applet::AppletResourceUserId"))
  :out-objects ((device "nn::audio::detail::IAudioDevice"))
  (audio-give-device device))

(defipc-command "nn::audio::detail::IAudioRendererManager" 3 "OpenAudioRendererForManualExecution"
  :args ((params "nn::audio::detail::AudioRendererParameterInternal") (work-buffer-address u64) (work-buffer-size u64)
         (aruid aruid))
  :handles ((process copy))
  :out-objects ((renderer "nn::audio::detail::IAudioRenderer"))
  (let ((r (audren-open (aref *obj-name* self) params process 0 work-buffer-size 1)))
    (declare (type (unsigned-byte 32) r))
    (setq renderer *ar-made*) r))

(defipc-command "nn::audio::detail::IAudioRendererManager" 4 "GetAudioDeviceServiceWithRevisionInfo"
  :args ((aruid "nn::applet::AppletResourceUserId") (revision u32))
  :out-objects ((device "nn::audio::detail::IAudioDevice"))
  (audio-give-device device))

(defipc-command "nn::audio::detail::IAudioRenderer" 0 "GetSampleRate"
  :outs ((sample-rate u32))
  (setq sample-rate (aref *ar-rate* self)) rc-ok)

(defipc-command "nn::audio::detail::IAudioRenderer" 1 "GetSampleCount"
  :outs ((sample-count u32))
  (setq sample-count (aref *ar-samples* self)) rc-ok)

(defipc-command "nn::audio::detail::IAudioRenderer" 2 "GetMixBufferCount"
  :outs ((mix-buffer-count u32))
  (setq mix-buffer-count (aref *ar-mix-buffers* self)) rc-ok)

(defipc-command "nn::audio::detail::IAudioRenderer" 3 "GetState"
  :outs ((state u32))
  (setq state (aref *ar-state* self)) rc-ok)

;; no performance metrics are kept
(defipc-command "nn::audio::detail::IAudioRenderer" 4 "RequestUpdate"
  :buffers ((input #x5) (output #x6) (performance #x6))
  (audren-update self input input-size output output-size))

(defipc-command "nn::audio::detail::IAudioRenderer" 5 "Start"
  (setf (aref *ar-state* self) audren-started)
  (audren-wake-if-threaded self)
  rc-ok)

(defipc-command "nn::audio::detail::IAudioRenderer" 6 "Stop"
  (setf (aref *ar-state* self) audren-stopped) rc-ok)

;; the event each audio frame signals; a renderer for manual execution has none
(defipc-command "nn::audio::detail::IAudioRenderer" 7 "QuerySystemEvent"
  :out-handles ((event copy))
  (if (= (aref *ar-manual* self) 1)
      rc-audio-not-supported
      (progn (setq event (event-new-handle (aref *ar-ev* self))) (if (= event 0) rc-out-of-handles rc-ok))))

(defipc-command "nn::audio::detail::IAudioRenderer" 8 "SetRenderingTimeLimit"
  :args ((percent u32))
  (setf (aref *ar-limit* self) percent) rc-ok)

(defipc-command "nn::audio::detail::IAudioRenderer" 9 "GetRenderingTimeLimit"
  :outs ((percent u32))
  (setq percent (aref *ar-limit* self)) rc-ok)

(defipc-command "nn::audio::detail::IAudioRenderer" 10 "RequestUpdateAuto"
  :buffers ((input #x21) (output #x22) (performance #x22))
  (audren-update self input input-size output output-size))

(defun audren-exec-rendering (self)
  "Execute one manual rendering pass for renderer object SELF (called by ExecuteAudioRendererRendering)."
  (declare (type (unsigned-byte 32) self))
  (audren-wait-dsp)
  (when (and (= (aref *ar-open* self) 1) (= (aref *ar-state* self) audren-started))
    (let ((slot (aref *ar-slot* self))
          (gain (bits-f32 *audio-volume*)))
      (declare (type (unsigned-byte 32) slot) (type single-float gain))
      (aout-reserve-stage)
      (if (sched-host-mode-p)
          (let ((me (host-sched-self))
                (saved-cur *thr-current*)
                (kp *k-parked*) (kt *k-todo*) (ks *k-svc-switched*))
            (declare (type (unsigned-byte 32) me saved-cur) (type (unsigned-byte 8) kp kt ks))
            (when (< me thread-max)
              (hook-suspend-save me)
              (ipc-suspend-save me))
            (setq *k-parked* 0 *k-todo* 0 *k-svc-switched* 0
                  *ar-dsp-busy* 1)
            (sched-host-unlock-step)
            (without-lock (machine)
              (ard-host-begin)
              (ard-frame slot)
              (ard-host-add slot)
              (ard-host-end gain))
            (sched-host-relock-step saved-cur)
            (loop while (and (= *sched-world-stop* 1) (/= sched::*sched-world-who* me))
                  do (sched-park-world-wait me +sched-lc-step+))
            (setq *thr-current* saved-cur
                  *k-parked* kp *k-todo* kt *k-svc-switched* ks)
            (when (< me thread-max)
              (ipc-suspend-restore me)
              (hook-suspend-restore me))
            (ard-flush-warnings)
            (setq *ar-dsp-busy* 0)
            (sched-wmask-wake-all *ar-dsp-wait-mask*))
          (progn
            (without-lock (machine)
              (ard-host-begin)
              (ard-frame slot)
              (ard-host-add slot)
              (ard-host-end gain))
            (ard-flush-warnings))))
    (setf (aref *ar-frames* self) (wrap 64 (+ (aref *ar-frames* self) 1))))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioRenderer" 11 "ExecuteAudioRendererRendering"
  (audren-exec-rendering self))

(defipc-command "nn::audio::detail::IAudioRenderer" 12 "SetVoiceDropParameter"
  :args ((parameter f32))
  (setf (aref *ar-drop* self) parameter) rc-ok)

(defipc-command "nn::audio::detail::IAudioRenderer" 13 "GetVoiceDropParameter"
  :outs ((parameter f32))
  (setq parameter (aref *ar-drop* self)) rc-ok)

(defipc-command "nn::audio::detail::IAudioDevice" 0 "ListAudioDeviceName"
  :buffers ((names #x6 (bytes #x100)))
  :outs ((count i32))
  (setq count (audio-list-names names names-size)) rc-ok)

;; the device keeps the volume a program sets for its name; any other name has 1
(defipc-command "nn::audio::detail::IAudioDevice" 1 "SetAudioDeviceOutputVolume"
  :args ((volume f32))
  :buffers ((name #x5 (bytes #x100)))
  (when (audio-device-p name name-size) (setq *audio-volume* volume))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioDevice" 2 "GetAudioDeviceOutputVolume"
  :buffers ((name #x5 (bytes #x100)))
  :outs ((volume f32))
  (setq volume (if (audio-device-p name name-size) *audio-volume* audio-volume-one))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioDevice" 3 "GetActiveAudioDeviceName"
  :buffers ((name #x6 (bytes #x100)))
  (audio-write-name name name-size) rc-ok)

;; the system event is signaled again when it is asked for, as Eden does
(defipc-command "nn::audio::detail::IAudioDevice" 4 "QueryAudioDeviceSystemEvent"
  :out-handles ((event copy))
  (let ((e (aref *audio-device-ev* (* self audio-device-events))))
    (declare (type (unsigned-byte 32) e))
    (when (< e event-max) (event-signal e)))
  (audio-event-out event self 0))

(defipc-command "nn::audio::detail::IAudioDevice" 5 "GetActiveChannelCount"
  :outs ((count u32))
  (setq count 2) rc-ok)

(defipc-command "nn::audio::detail::IAudioDevice" 6 "ListAudioDeviceNameAuto"
  :buffers ((names #x22 (bytes #x100)))
  :outs ((count i32))
  (setq count (audio-list-names names names-size)) rc-ok)

(defipc-command "nn::audio::detail::IAudioDevice" 7 "SetAudioDeviceOutputVolumeAuto"
  :args ((volume f32))
  :buffers ((name #x21 (bytes #x100)))
  (when (audio-device-p name name-size) (setq *audio-volume* volume))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioDevice" 8 "GetAudioDeviceOutputVolumeAuto"
  :buffers ((name #x21 (bytes #x100)))
  :outs ((volume f32))
  (setq volume (if (audio-device-p name name-size) *audio-volume* audio-volume-one))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioDevice" 10 "GetActiveAudioDeviceNameAuto"
  :buffers ((name #x22 (bytes #x100)))
  (audio-write-name name name-size) rc-ok)

(defipc-command "nn::audio::detail::IAudioDevice" 11 "QueryAudioDeviceInputEvent"
  :out-handles ((event copy))
  (audio-event-out event self 1))

(defipc-command "nn::audio::detail::IAudioDevice" 12 "QueryAudioDeviceOutputEvent"
  :out-handles ((event copy))
  (audio-event-out event self 2))

(defipc-command "nn::audio::detail::IAudioDevice" 13 "GetActiveAudioOutputDeviceName"
  :buffers ((name #x6 (bytes #x100)))
  (audio-write-name name name-size) rc-ok)

(defipc-command "nn::audio::detail::IAudioDevice" 14 "ListAudioOutputDeviceName"
  :buffers ((names #x6 (bytes #x100)))
  :outs ((count i32))
  (setq count (audio-list-names names names-size)) rc-ok)

(defipc-command "nn::audio::detail::IAudioDevice" 15 "AcquireAudioInputDeviceNotification"
  :args ((id u64))
  :out-handles ((event copy))
  (audio-event-out event self 3))

(defipc-command "nn::audio::detail::IAudioDevice" 16 "ReleaseAudioInputDeviceNotification"
  :args ((id u64))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioDevice" 17 "AcquireAudioOutputDeviceNotification"
  :args ((id u64))
  :out-handles ((event copy))
  (audio-event-out event self 4))

(defipc-command "nn::audio::detail::IAudioDevice" 18 "ReleaseAudioOutputDeviceNotification"
  :args ((id u64))
  rc-ok)

;; the auto-tune mode only changes what the getter answers
(defipc-command "nn::audio::detail::IAudioDevice" 19 "SetAudioDeviceOutputVolumeAutoTuneEnabled"
  :args ((enabled b8))
  (setq *audio-auto-tune* (if (/= enabled 0) 1 0)) rc-ok)

(defipc-command "nn::audio::detail::IAudioDevice" 20 "IsAudioDeviceOutputVolumeAutoTuneEnabled"
  :outs ((enabled b8))
  (setq enabled *audio-auto-tune*) rc-ok)

;;; ---- hwopus: the work buffer sizes -----------------------------------------------------------------

(defun opus-rate-ok (rate)
  (declare (type (unsigned-byte 32) rate))
  (or (= rate 8000) (= rate 12000) (= rate 16000) (= rate 24000) (= rate 48000)))

(defun opus-align64 (v)
  (declare (type (unsigned-byte 32) v))
  (* 64 (ceiling v 64)))

(declaim (type (unsigned-byte 32) *opus-size*))
(defparameter *opus-size* 0)                            ; the last size OPUS-WORK-SIZE found

(defun opus-work-size (rate channels streams stereo multi flags dsp)
  "the work buffer's size into *OPUS-SIZE* -> the result. MULTI: a multistream decoder; FLAGS bit 0: frames of
   120 ms, not 40 ms; DSP: an ExEx command, with no decoder state"
  (declare (type (unsigned-byte 32) rate channels streams stereo multi flags dsp))
  (setq *opus-size* 0)
  (cond ((if (= multi 1) (or (= channels 0) (> channels 255)) (and (/= channels 1) (/= channels 2)))
         rc-codec-invalid-opus-channel-count)
        ((not (opus-rate-ok rate)) rc-codec-invalid-opus-sample-rate)
        ((and (= multi 1) (or (= streams 0) (> stereo streams) (> (+ streams stereo) channels)))
         rc-codec-invalid-opus-sample-rate)                ; Eden's answer for a bad stream count
        (t (let* ((frame (opus-align64 (floor (* channels (if (logbitp 0 flags) 5760 1920)) (floor 48000 rate))))
                  (state (if (= multi 1)
                             (+ (* #x4564 (- streams stereo)) (* #x6774 stereo) #xB920)
                             (if (= channels 2) #xBF74 #x9564))))
             (declare (type (unsigned-byte 32) frame state))
             (setq *opus-size* (+ (if (= dsp 1) 0 state) (if (= multi 1) (opus-align64 (* 1500 streams)) #x600) frame))
             rc-ok))))

(defun opus-multi-size (params params-size ex dsp)
  "the size for the multistream parameters at PARAMS -> the result"
  (declare (type (unsigned-byte 64) params params-size) (type (unsigned-byte 32) ex dsp))
  (if (or (= params 0) (< params-size (if (= ex 1) #x118 #x110)))
      (progn (setq *opus-size* 0) rc-codec-out-of-opus-decoders)
      (opus-work-size (wr32 params) (wr32 (+ params 4)) (wr32 (+ params 8)) (wr32 (+ params 12)) 1
                      (if (= ex 1) (wr32 (+ params 16)) 0) dsp)))

;;; ---- hwopus: the decoders -------------------------------------------------------------------------

(defun hwopus-free (slot)
  "slot SLOT and its decoders back to the pool"
  (declare (type (unsigned-byte 32) slot))
  (let ((ms (aref *hwopus-ms* slot)))
    (when (= (aref *hwopus-used* slot) 1)
      (dotimes (s (oms-streams ms)) (setf (aref *hwopus-dec-used* (aref (oms-dec ms) s)) 0))
      (setf (aref *hwopus-used* slot) 0)))
  nil)

(defun hwopus-open (rate channels streams coupled map-ea multi)
  "a slot with STREAMS decoders of the pool for RATE and CHANNELS (and for a multistream decoder, MULTI 1, its
   COUPLED stereo streams and the mapping at the guest's MAP-EA) -> the slot, or HWOPUS-MAX-DECODERS when no slot,
   too few decoders, or counts that the decoder refuses"
  (declare (type (unsigned-byte 32) rate channels streams coupled multi) (type (unsigned-byte 64) map-ea))
  (let ((slot hwopus-max-decoders) (free 0))
    (declare (type (unsigned-byte 32) slot free))
    (dotimes (i hwopus-max-decoders) (when (and (= slot hwopus-max-decoders) (= (aref *hwopus-used* i) 0)) (setq slot i)))
    (dotimes (i hwopus-pool) (when (= (aref *hwopus-dec-used* i) 0) (setq free (+ free 1))))
    (when (or (= slot hwopus-max-decoders) (< streams 1) (> streams free))
      (return-from hwopus-open hwopus-max-decoders))
    (let ((ms (aref *hwopus-ms* slot)) (s 0))
      (declare (type (unsigned-byte 32) s))
      (dotimes (i hwopus-pool)
        (when (and (< s streams) (= (aref *hwopus-dec-used* i) 0))
          (setf (aref *hwopus-dec-used* i) 1 (aref (oms-dec ms) s) i)
          (setq s (+ s 1))))
      (setf (oms-streams ms) streams (aref *hwopus-used* slot) 1)
      (unless (= (if (= multi 1)
                     (opus-ms-init ms *hwopus-dec* rate channels streams coupled map-ea)
                     (opus-init (aref *hwopus-dec* (aref (oms-dec ms) 0)) rate channels))
                 opus-ok)
        (hwopus-free slot)
        (return-from hwopus-open hwopus-max-decoders))
      (setf (aref *hwopus-rate* slot) rate (aref *hwopus-multi* slot) multi (aref *hwopus-said* slot) 0)
      (when (= multi 0) (setf (oms-channels ms) channels))
      slot)))

(declaim (type (unsigned-byte 32) *hwopus-consumed* *hwopus-samples*))
(defparameter *hwopus-consumed* 0)      ; the last decode's answers
(defparameter *hwopus-samples* 0)

(defun hwopus-slot-channels (slot)
  "channel count of active hwopus pool SLOT"
  (declare (type (unsigned-byte 32) slot))
  (oms-channels (aref *hwopus-ms* slot)))

(defun hwopus-packet-samples-slot (slot pkt size)
  "sample count in the Opus packet at PKT of SIZE bytes for hwopus pool SLOT"
  (declare (type (unsigned-byte 32) slot size) (type (unsigned-byte 64) pkt))
  (opus-samples pkt size (aref *hwopus-rate* slot)))

(defun hwopus-decode-slot (slot reset in in-size out out-size)
  "decoder pool SLOT: the packet behind the 8-byte header at IN (a big-endian size and the encoder's final range)
   into OUT, OUT-SIZE bytes; the stream first reset when RESET is not 0 -> the result, the answers in
   *HWOPUS-CONSUMED* and *HWOPUS-SAMPLES*"
  (declare (type (unsigned-byte 32) slot reset) (type (unsigned-byte 64) in in-size out out-size))
  (let* ((ms (aref *hwopus-ms* slot)) (multi (aref *hwopus-multi* slot))
         (dec (aref *hwopus-dec* (aref (oms-dec ms) 0))) (channels (oms-channels ms)))
    (declare (type (unsigned-byte 32) multi channels))
    (setq *hwopus-consumed* 0 *hwopus-samples* 0)
    (when (or (< in-size 8) (= in 0)) (return-from hwopus-decode-slot rc-codec-lib-opus-invalid-packet))
    (let* ((size (logior (ash (wr8 in) 24) (ash (wr8 (+ in 1)) 16) (ash (wr8 (+ in 2)) 8) (wr8 (+ in 3))))
           (rng (logior (ash (wr8 (+ in 4)) 24) (ash (wr8 (+ in 5)) 16) (ash (wr8 (+ in 6)) 8) (wr8 (+ in 7))))
           (pkt (ldb (byte +aspace-bits+ 0) (+ in 8)))
           (want 0) (n 0))
      (declare (type (unsigned-byte 32) size rng want) (type (signed-byte 32) n))
      (when (or (= size 0) (> size (- in-size 8))) (return-from hwopus-decode-slot rc-codec-lib-opus-invalid-packet))
      ;; the output must hold the packet's samples before the stream changes
      (setq want (opus-samples pkt size (aref *hwopus-rate* slot)))
      (when (or (= want 0) (> (* want channels 2) out-size))
        (return-from hwopus-decode-slot rc-codec-lib-opus-invalid-packet))
      (when (/= reset 0) (if (= multi 1) (opus-ms-reset ms *hwopus-dec*) (opus-reset dec)))
      (setq n (if (= multi 1)
                  (opus-ms-decode ms *hwopus-dec* pkt size (ldb (byte +aspace-bits+ 0) out) want)
                  (opus-decode dec pkt size (ldb (byte +aspace-bits+ 0) out) want)))
      (when (< n 0) (return-from hwopus-decode-slot rc-codec-lib-opus-invalid-packet))
      ;; the header's final range is not checked: a program can leave 0 there; a difference is said once
      (let ((got (if (= multi 1) (opus-ms-final-range ms *hwopus-dec*) (opus-final-range dec))))
        (declare (type (unsigned-byte 32) got))
        (when (and (/= rng 0) (/= got rng) (= (aref *hwopus-said* slot) 0))
          (setf (aref *hwopus-said* slot) 1)
          (ipc-say 1 "hwopus: a packet's final range is " (hex got 8) ", its header says " (hex rng 8))))
      (setq *hwopus-consumed* (+ 8 size) *hwopus-samples* n)
      rc-ok)))

(defun hwopus-decode (self reset in in-size out out-size)
  "decoder object SELF: decode one packet using HWOPUS-DECODE-SLOT"
  (declare (type (unsigned-byte 32) self reset) (type (unsigned-byte 64) in in-size out out-size))
  (hwopus-decode-slot (aref *obj-data* self) reset in in-size out out-size))

;; a decode command's body: the answers set from HWOPUS-DECODE, PERF (a variable or nil) 0
(defmacro hwopus-decode-command (reset &optional perf)
  `(let ((r (hwopus-decode self ,reset input input-size output output-size)))
     (declare (type (unsigned-byte 32) r))
     (setq consumed *hwopus-consumed* samples *hwopus-samples*)
     ,@(when perf `((setq ,perf 0)))
     r))

;; an IHardwareOpusDecoder for SLOT out into VAR -> the result
(defmacro hwopus-give (var slot)
  (let ((o (gensym "OBJ")) (s (gensym "SLOT")))
    `(let ((,s ,slot))
       (declare (type (unsigned-byte 32) ,s))
       (if (= ,s hwopus-max-decoders)
           rc-codec-out-of-opus-decoders
           (let ((,o (obj-new (iface-of "nn::codec::detail::IHardwareOpusDecoder") (aref *obj-name* self))))
             (declare (type (unsigned-byte 32) ,o))
             (if (= ,o obj-max)
                 (progn (hwopus-free ,s) rc-out-of-handles)
                 (progn (setf (aref *obj-data* ,o) ,s) (setq ,var (+ ,o 1)) rc-ok)))))))

(defun hwopus-open-multi (params params-size ex)
  "a slot for the multistream parameters at PARAMS -> the slot, or HWOPUS-MAX-DECODERS"
  (declare (type (unsigned-byte 64) params params-size) (type (unsigned-byte 32) ex))
  (if (or (= params 0) (< params-size (if (= ex 1) #x118 #x110)))
      hwopus-max-decoders
      (hwopus-open (wr32 params) (wr32 (+ params 4)) (wr32 (+ params 8)) (wr32 (+ params 12))
                   (ldb (byte +aspace-bits+ 0) (+ params (if (= ex 1) #x18 #x10))) 1)))

;; a single stream: COUPLED is CHANNELS - 1, as ScarletNX opens it
(defipc-command "nn::codec::detail::IHardwareOpusDecoderManager" 0 "OpenHardwareOpusDecoder"
  :args ((params "nn::codec::detail::HardwareOpusDecoderParameterInternal") (work-buffer-size u32))
  :handles ((work-buffer copy))
  :out-objects ((decoder "nn::codec::detail::IHardwareOpusDecoder"))
  (hwopus-give decoder (hwopus-open (wr32 params) (wr32 (+ params 4)) 1 0 0 0)))

(defipc-command "nn::codec::detail::IHardwareOpusDecoderManager" 1 "GetWorkBufferSize"
  :args ((params "nn::codec::detail::HardwareOpusDecoderParameterInternal"))
  :outs ((size u32))
  (let ((r (opus-work-size (wr32 params) (wr32 (+ params 4)) 1 0 0 0 0)))
    (declare (type (unsigned-byte 32) r))
    (setq size *opus-size*) r))

(defipc-command "nn::codec::detail::IHardwareOpusDecoderManager" 2 "OpenHardwareOpusDecoderForMultiStream"
  :args ((work-buffer-size u32))
  :buffers ((params #x19 (bytes #x110)))
  :handles ((work-buffer copy))
  :out-objects ((decoder "nn::codec::detail::IHardwareOpusDecoder"))
  (hwopus-give decoder (hwopus-open-multi params params-size 0)))

(defipc-command "nn::codec::detail::IHardwareOpusDecoderManager" 3 "GetWorkBufferSizeForMultiStream"
  :buffers ((params #x19 (bytes #x110)))
  :outs ((size u32))
  (let ((r (opus-multi-size params params-size 0 0))) (declare (type (unsigned-byte 32) r)) (setq size *opus-size*) r))

(defipc-command "nn::codec::detail::IHardwareOpusDecoderManager" 4 "OpenHardwareOpusDecoderEx"
  :args ((params "nn::codec::detail::HardwareOpusDecoderParameterInternalEx") (work-buffer-size u32))
  :handles ((work-buffer copy))
  :out-objects ((decoder "nn::codec::detail::IHardwareOpusDecoder"))
  (hwopus-give decoder (hwopus-open (wr32 params) (wr32 (+ params 4)) 1 0 0 0)))

(defipc-command "nn::codec::detail::IHardwareOpusDecoderManager" 5 "GetWorkBufferSizeEx"
  :args ((params "nn::codec::detail::HardwareOpusDecoderParameterInternalEx"))
  :outs ((size u32))
  (let ((r (opus-work-size (wr32 params) (wr32 (+ params 4)) 1 0 0 (wr32 (+ params 8)) 0)))
    (declare (type (unsigned-byte 32) r))
    (setq size *opus-size*) r))

(defipc-command "nn::codec::detail::IHardwareOpusDecoderManager" 6 "OpenHardwareOpusDecoderForMultiStreamEx"
  :args ((work-buffer-size u32))
  :buffers ((params #x19 (bytes #x118)))
  :handles ((work-buffer copy))
  :out-objects ((decoder "nn::codec::detail::IHardwareOpusDecoder"))
  (hwopus-give decoder (hwopus-open-multi params params-size 1)))

(defipc-command "nn::codec::detail::IHardwareOpusDecoderManager" 7 "GetWorkBufferSizeForMultiStreamEx"
  :buffers ((params #x19 (bytes #x118)))
  :outs ((size u32))
  (let ((r (opus-multi-size params params-size 1 0))) (declare (type (unsigned-byte 32) r)) (setq size *opus-size*) r))

(defipc-command "nn::codec::detail::IHardwareOpusDecoderManager" 8 "GetWorkBufferSizeExEx"
  :args ((params "nn::codec::detail::HardwareOpusDecoderParameterInternalEx"))
  :outs ((size u32))
  (let ((r (opus-work-size (wr32 params) (wr32 (+ params 4)) 1 0 0 (wr32 (+ params 8)) 1)))
    (declare (type (unsigned-byte 32) r))
    (setq size *opus-size*) r))

(defipc-command "nn::codec::detail::IHardwareOpusDecoderManager" 9 "GetWorkBufferSizeForMultiStreamExEx"
  :buffers ((params #x19 (bytes #x118)))
  :outs ((size u32))
  (let ((r (opus-multi-size params params-size 1 1))) (declare (type (unsigned-byte 32) r)) (setq size *opus-size*) r))

(defipc-command "nn::codec::detail::IHardwareOpusDecoder" 0 "DecodeInterleavedOld"
  :buffers ((input #x5) (output #x6 (bytes 2)))
  :outs ((consumed u32) (samples u32))
  (hwopus-decode-command 0))

;; UNVERIFIED: SetContext accepted no-op up to SDK 4 (ScarletNX codec.c)
(defipc-command "nn::codec::detail::IHardwareOpusDecoder" 1 "SetContext"
  :buffers ((context #x5))
  rc-ok)

(defipc-command "nn::codec::detail::IHardwareOpusDecoder" 2 "DecodeInterleavedForMultiStreamOld"
  :buffers ((input #x5) (output #x6 (bytes 2)))
  :outs ((consumed u32) (samples u32))
  (hwopus-decode-command 0))

;; UNVERIFIED: SetContextForMultiStream accepted no-op (ScarletNX codec.c)
(defipc-command "nn::codec::detail::IHardwareOpusDecoder" 3 "SetContextForMultiStream"
  :buffers ((context #x5))
  rc-ok)

(defipc-command "nn::codec::detail::IHardwareOpusDecoder" 4 "DecodeInterleavedWithPerfOld"
  :buffers ((input #x5) (output #x46 (bytes 2)))
  :outs ((consumed u32) (samples u32) (perf-us u64))
  (hwopus-decode-command 0 perf-us))

(defipc-command "nn::codec::detail::IHardwareOpusDecoder" 5 "DecodeInterleavedForMultiStreamWithPerfOld"
  :buffers ((input #x5) (output #x46 (bytes 2)))
  :outs ((consumed u32) (samples u32) (perf-us u64))
  (hwopus-decode-command 0 perf-us))

(defipc-command "nn::codec::detail::IHardwareOpusDecoder" 6 "DecodeInterleavedWithPerfAndResetOld"
  :args ((reset b8))
  :buffers ((input #x5) (output #x46 (bytes 2)))
  :outs ((consumed u32) (samples u32) (perf-us u64))
  (hwopus-decode-command reset perf-us))

(defipc-command "nn::codec::detail::IHardwareOpusDecoder" 7 "DecodeInterleavedForMultiStreamWithPerfAndResetOld"
  :args ((reset b8))
  :buffers ((input #x5) (output #x46 (bytes 2)))
  :outs ((consumed u32) (samples u32) (perf-us u64))
  (hwopus-decode-command reset perf-us))

(defipc-command "nn::codec::detail::IHardwareOpusDecoder" 8 "DecodeInterleaved"
  :args ((reset b8))
  :buffers ((input #x45) (output #x46 (bytes 2)))
  :outs ((consumed u32) (samples u32) (perf-us u64))
  (hwopus-decode-command reset perf-us))

(defipc-command "nn::codec::detail::IHardwareOpusDecoder" 9 "DecodeInterleavedForMultiStream"
  :args ((reset b8))
  :buffers ((input #x45) (output #x46 (bytes 2)))
  :outs ((consumed u32) (samples u32) (perf-us u64))
  (hwopus-decode-command reset perf-us))

;;; ---- audin:u (IAudioInManager, IAudioIn) -------------------------------------------------------

(defipc-command "nn::audio::detail::IAudioInManager" 0 "ListAudioIns"
  :buffers ((names #x6 (bytes #x100)))
  :outs ((count u32))
  (setq count (audin-list-names names names-size)) rc-ok)

(defipc-command "nn::audio::detail::IAudioInManager" 1 "OpenAudioIn"
  :args ((params "nn::audio::AudioInParameter") (aruid aruid))
  :buffers ((name #x5 (bytes #x100)) (name-out #x6 (bytes #x100)))
  :handles ((process copy))
  :outs ((sample-rate u32) (channel-count u32) (sample-format u32) (state u32))
  :out-objects ((in "nn::audio::detail::IAudioIn"))
  (let ((r (audin-open (aref *obj-name* self) params name name-size name-out name-out-size)))
    (declare (type (unsigned-byte 32) r))
    (setq sample-rate audout-rate channel-count *ai-ch-made* sample-format audout-pcm-int16
          state audren-stopped in *ai-made*)
    r))

(defipc-command "nn::audio::detail::IAudioInManager" 2 "ListAudioInsAuto"
  :buffers ((names #x22 (bytes #x100)))
  :outs ((count u32))
  (setq count (audin-list-names names names-size)) rc-ok)

(defipc-command "nn::audio::detail::IAudioInManager" 3 "OpenAudioInAuto"
  :args ((params "nn::audio::AudioInParameter") (aruid aruid))
  :buffers ((name #x21 (bytes #x100)) (name-out #x22 (bytes #x100)))
  :handles ((process copy))
  :outs ((sample-rate u32) (channel-count u32) (sample-format u32) (state u32))
  :out-objects ((in "nn::audio::detail::IAudioIn"))
  (let ((r (audin-open (aref *obj-name* self) params name name-size name-out name-out-size)))
    (declare (type (unsigned-byte 32) r))
    (setq sample-rate audout-rate channel-count *ai-ch-made* sample-format audout-pcm-int16
          state audren-stopped in *ai-made*)
    r))

(defipc-command "nn::audio::detail::IAudioInManager" 4 "ListAudioInsAutoFiltered"
  :buffers ((names #x22 (bytes #x100)))
  :outs ((count u32))
  (setq count (audin-list-names names names-size)) rc-ok)

(defipc-command "nn::audio::detail::IAudioInManager" 5 "OpenAudioInProtocolSpecified"
  :args ((protocol "nn::audio::AudioInProtocol") (params "nn::audio::AudioInParameter") (aruid aruid))
  :buffers ((name #x21 (bytes #x100)) (name-out #x22 (bytes #x100)))
  :handles ((process copy))
  :outs ((sample-rate u32) (channel-count u32) (sample-format u32) (state u32))
  :out-objects ((in "nn::audio::detail::IAudioIn"))
  (let ((r (audin-open (aref *obj-name* self) params name name-size name-out name-out-size)))
    (declare (type (unsigned-byte 32) r))
    (setq sample-rate audout-rate channel-count *ai-ch-made* sample-format audout-pcm-int16
          state audren-stopped in *ai-made*)
    r))

(defipc-command "nn::audio::detail::IAudioIn" 0 "GetAudioInState"
  :outs ((state u32))
  (setq state (if (= (aref *ai-started* (aref *obj-data* self)) 1) audren-started audren-stopped))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioIn" 1 "Start"
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (= (aref *ai-started* s) 1)
        rc-audio-operation-failed
        (progn
          (setf (aref *ai-started* s) 1)
          (when (and (/= (audin-release-all s) 0) (/= (aref *ai-ev* s) event-max))
            (event-signal (aref *ai-ev* s)))
          rc-ok))))

(defipc-command "nn::audio::detail::IAudioIn" 2 "Stop"
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (when (= (aref *ai-started* s) 1)
      (setf (aref *ai-started* s) 0)
      (audin-release-all s)
      (when (/= (aref *ai-ev* s) event-max) (event-signal (aref *ai-ev* s))))
    rc-ok))

(defipc-command "nn::audio::detail::IAudioIn" 3 "AppendAudioInBuffer"
  :args ((tag u64))
  :buffers ((buffer #x5 (bytes #x28)))
  (audin-append (aref *obj-data* self) tag buffer buffer-size))

(defipc-command "nn::audio::detail::IAudioIn" 4 "RegisterBufferEvent"
  :out-handles ((event copy))
  (let ((e (aref *ai-ev* (aref *obj-data* self))))
    (declare (type (unsigned-byte 32) e))
    (setq event (if (>= e event-max) 0 (event-new-handle e)))
    (if (= event 0) rc-out-of-handles rc-ok)))

(defipc-command "nn::audio::detail::IAudioIn" 5 "GetReleasedAudioInBuffers"
  :buffers ((tags #x6 (bytes 8)))
  :outs ((count u32))
  (setq count (audin-released (aref *obj-data* self) tags tags-size))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioIn" 6 "ContainsAudioInBuffer"
  :args ((tag u64))
  :outs ((contains b8))
  (let* ((s (aref *obj-data* self))
         (total (+ (aref *ai-nrel* s) (aref *ai-nqueued* s)))
         (base (* s audin-buffers))
         (found 0))
    (declare (type (unsigned-byte 32) s total base found))
    (dotimes (i total)
      (when (= (aref *ai-tag* (+ base (mod (+ (aref *ai-first* s) i) audin-buffers))) tag)
        (setq found 1)))
    (setq contains found)
    rc-ok))

(defipc-command "nn::audio::detail::IAudioIn" 7 "AppendUacInBuffer"
  :args ((tag u64))
  :buffers ((buffer #x5 (bytes #x28)))
  :handles ((event copy))
  (audin-append (aref *obj-data* self) tag buffer buffer-size))

(defipc-command "nn::audio::detail::IAudioIn" 8 "AppendAudioInBufferAuto"
  :args ((tag u64))
  :buffers ((buffer #x21 (bytes #x28)))
  (audin-append (aref *obj-data* self) tag buffer buffer-size))

(defipc-command "nn::audio::detail::IAudioIn" 9 "GetReleasedAudioInBuffersAuto"
  :buffers ((tags #x22 (bytes 8)))
  :outs ((count u32))
  (setq count (audin-released (aref *obj-data* self) tags tags-size))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioIn" 10 "AppendUacInBufferAuto"
  :args ((tag u64))
  :buffers ((buffer #x21 (bytes #x28)))
  :handles ((event copy))
  (audin-append (aref *obj-data* self) tag buffer buffer-size))

(defipc-command "nn::audio::detail::IAudioIn" 11 "GetAudioInBufferCount"
  :outs ((count u32))
  (setq count (aref *ai-nqueued* (aref *obj-data* self)))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioIn" 12 "SetDeviceGain"
  :args ((gain f32))
  (setf (aref *ai-gain* (aref *obj-data* self)) gain)
  rc-ok)

(defipc-command "nn::audio::detail::IAudioIn" 13 "GetDeviceGain"
  :outs ((gain f32))
  (setq gain (aref *ai-gain* (aref *obj-data* self)))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioIn" 14 "FlushAudioInBuffers"
  :outs ((flushed b8))
  (let* ((s (aref *obj-data* self))
         (started (aref *ai-started* s)))
    (declare (type (unsigned-byte 32) s) (type (unsigned-byte 8) started))
    (when (= started 1)
      (when (and (/= (audin-release-all s) 0) (/= (aref *ai-ev* s) event-max))
        (event-signal (aref *ai-ev* s))))
    (setq flushed started)
    rc-ok))

;;; ---- promoted audio family commands [UNVERIFIED] --------------------------------------------

(declaim
  (type (unsigned-byte 32) *audrec-state* *audsnoop-cnt*)
  (type (unsigned-byte 64) *audrec-last-tag*)
)

(defparameter *audrec-last-tag* 0)
(defparameter *audrec-state* 1)
(defparameter *audsnoop-cnt* 0)

(defun audio-extra-reset ()
  "reset audio batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *audrec-last-tag* 0 *audrec-state* 1 *audsnoop-cnt* 0)
  nil)

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 0 "RegisterAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 1 "UnregisterAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 2 "RequestSuspendAudio"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 3 "RequestResumeAudio"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 4 "GetAudioOutputProcessMasterVolume"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 #x3F800000) rc-ok)

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 5 "SetAudioOutputProcessMasterVolume"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 6 "GetAudioInputProcessMasterVolume"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 #x3F800000) rc-ok)

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 7 "SetAudioInputProcessMasterVolume"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 8 "GetAudioOutputProcessRecordVolume"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 #x3F800000) rc-ok)

(defipc-command "nn::audio::detail::IAudioSystemManagerForApplet" 9 "SetAudioOutputProcessRecordVolume"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioSystemManagerForDebugger" 0 "RequestSuspendAudioForDebug"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioSystemManagerForDebugger" 1 "RequestResumeAudioForDebug"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioSnoopManager" 0 "GetDspStatistics"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::audio::detail::IAudioSnoopManager" 1 "GetAppletStateSummaries"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::audio::detail::IAudioSnoopManager" 2 "SetDspStatisticsParameter"
  :buffers ((buf0 #x15))
  (setq *audsnoop-cnt* (+ *audsnoop-cnt* 1)) rc-ok)

(defipc-command "nn::audio::detail::IAudioSnoopManager" 3 "GetDspStatisticsParameter"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::audio::detail::IFinalOutputRecorderManager" 0 "OpenFinalOutputRecorder"
  :args ((in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  :outs ((out-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::audio::detail::IFinalOutputRecorder"))
  (setq *audrec-state* 1 *audrec-last-tag* 0)
  (out-put out-raw 4 48000)
  (out-put (+ out-raw 4) 4 2)
  (out-put (+ out-raw 8) 4 2)
  (out-put (+ out-raw 12) 4 *audrec-state*)
  (sysmisc-give out-obj0 "nn::audio::detail::IFinalOutputRecorder"))

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 0 "GetFinalOutputRecorderState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *audrec-state*) rc-ok)

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 1 "Start_3"
  (setq *audrec-state* 0) rc-ok)

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 2 "Stop_3"
  (setq *audrec-state* 1) rc-ok)

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 3 "AppendFinalOutputRecorderBuffer"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  (setq *audrec-last-tag* (wr64 in-raw)) rc-ok)

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 4 "RegisterBufferEvent_3"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 5 "GetReleasedFinalOutputRecorderBuffers"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (let ((n (if (and (/= *audrec-last-tag* 0) (/= buf0 0) (>= buf0-size 8))
               (progn (ww64 buf0 *audrec-last-tag*) (setq *audrec-last-tag* 0) 1)
               0)))
    (declare (type (unsigned-byte 32) n))
    (out-put out-raw 8 n) (out-put (+ out-raw 8) 8 0) rc-ok))

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 6 "ContainsFinalOutputRecorderBuffer"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 (if (= (wr64 in-raw) *audrec-last-tag*) 1 0)) rc-ok)

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 7 "GetFinalOutputRecorderBufferEndTime"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 0) rc-ok)

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 8 "AppendFinalOutputRecorderBufferAuto"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x21))
  (setq *audrec-last-tag* (wr64 in-raw)) rc-ok)

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 9 "GetReleasedFinalOutputRecorderBuffersAuto"
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x10 8)))
  (let ((n (if (and (/= *audrec-last-tag* 0) (/= buf0 0) (>= buf0-size 8))
               (progn (ww64 buf0 *audrec-last-tag*) (setq *audrec-last-tag* 0) 1)
               0)))
    (declare (type (unsigned-byte 32) n))
    (out-put out-raw 8 n) (out-put (+ out-raw 8) 8 0) rc-ok))

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 10 "FlushFinalOutputRecorderBuffers"
  :outs ((out-raw (bytes #x1 1)))
  (setq *audrec-last-tag* 0) (out-put out-raw 1 (if (= *audrec-state* 0) 1 0)) rc-ok)

(defipc-command "nn::audio::detail::IFinalOutputRecorder" 11 "AttachWorkBuffer"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::audio::detail::IAudioDevice" 21 "IsActiveOutputDeviceEstimatedLowLatency"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(lock-allow machine :audio-wait audout-mix-pcm :issue 5210)

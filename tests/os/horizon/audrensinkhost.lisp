;;;; audrensinkhost.lisp - compiled :threads-host test for unlocked ard-host-end with active device sink:
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; exercises unlocked audren-unit-run, audren-tick (n > 0 and n = 0), ExecuteAudioRendererRendering,
;;;; *audio-volume* gain snapshotting + audren-reset, *stage-top* safety, and concurrent audout-tick.
(in-package :os.horizon.service)

(defconstant +ash-base+ #x06000000)
(defconstant +ash-params+ #x06000000)
(defconstant +ash-in+ #x06001000)
(defconstant +ash-out+ #x06008000)
(defconstant +ash-pcm+ #x0600A000)
(defconstant +ash-ticks-target+ 4)

(declaim (type (unsigned-byte 32) *ash-o* *ash-ao-slot* *ash-updates-ok* *ash-stage-ok* *ash-done* *ash-in-size*))
(defparameter *ash-o* 0)
(defparameter *ash-ao-slot* 0)
(defparameter *ash-updates-ok* 0)
(defparameter *ash-stage-ok* 1)
(defparameter *ash-done* 0)
(defparameter *ash-in-size* 0)

(defun ash-say (label ok)
  (host-write-string label)
  (host-write-string (if ok ": ok" ": FAIL"))
  (host-newline)
  nil)

(defun ash-setup-buffers ()
  "Populate REV8 AudioRendererParameterInternal, RequestUpdate with active device sink, and audout PCM."
  (dotimes (i #x100) (ww8 (+ +ash-params+ i) 0))
  ;; rate=48000, samples=240, mix-buffers=4, submixes=0, voices=1, sinks=1, effects=0, rev=REV8
  (ww32 (+ +ash-params+ 0) 48000)
  (ww32 (+ +ash-params+ 4) 240)
  (ww32 (+ +ash-params+ 8) 4)
  (ww32 (+ +ash-params+ 12) 0)
  (ww32 (+ +ash-params+ 16) 1)
  (ww32 (+ +ash-params+ 20) 1)
  (ww32 (+ +ash-params+ 24) 0)
  (ww32 (+ +ash-params+ 48) #x38564552)
  ;; RequestUpdate REV8 with active final mix (2 buffers) + active device sink (stereo inputs 0, 1)
  (dotimes (i #x1000) (ww8 (+ +ash-in+ i) 0))
  (let* ((h1 #x10)
         (h2 (* 4 #x20))
         (h3 #x170)
         (h4 #x70)
         (h5 0)
         (h6 (+ #x20 #x930))
         (h7 #x140)
         (mixes (+ +ash-in+ #x40 h1 h2 h4 h3 h5))
         (mi (+ mixes #x20))
         (sinks (+ mixes h6)))
    (declare (type (unsigned-byte 32) h1 h2 h3 h4 h5 h6 h7)
             (type (unsigned-byte 64) mixes mi sinks))
    (ww32 (+ +ash-in+ 0) #x38564552)
    (ww32 (+ +ash-in+ 4) h1)
    (ww32 (+ +ash-in+ 8) h2)
    (ww32 (+ +ash-in+ 12) h3)
    (ww32 (+ +ash-in+ 16) h4)
    (ww32 (+ +ash-in+ 20) h5)
    (ww32 (+ +ash-in+ 24) h6)
    (ww32 (+ +ash-in+ 28) h7)
    (ww32 (+ mixes 4) 1)
    ;; Final mix 0: volume=1.0, buffers=2, in_use=1, dest=unused
    (ww32 (+ mi 0) #x3F800000)
    (ww32 (+ mi 8) 2)
    (ww8 (+ mi #xC) 1)
    (ww32 (+ mi #x924) #xFFFFFFFF)
    (ww32 (+ mi #x928) #xFFFFFFFF)
    ;; Device sink 0: type=1 (device), in_use=1, input_count=2, inputs={0, 1}
    (ww8 (+ sinks 0) ard-sink-device)
    (ww8 (+ sinks 1) 1)
    (ww32 (+ sinks #x120) 2)
    (ww8 (+ sinks #x124) 0)
    (ww8 (+ sinks #x125) 1)
    (setq *ash-in-size* (+ #x40 h1 h2 h3 h4 h5 h6 h7)))
  ;; Populate 480 stereo s16 frames for concurrent audout-tick
  (dotimes (i 480)
    (ww16 (+ +ash-pcm+ (* i 4)) 1024)
    (ww16 (+ +ash-pcm+ (* i 4) 2) (logand -1024 #xFFFF)))
  nil)

(defun ash-setup-audout ()
  "Configure an active started audout slot with a queued PCM buffer for concurrent audout-tick."
  (let ((s 0)
        (base 0))
    (declare (type (unsigned-byte 32) s base))
    (setf (aref *ao-used* s) 1
          (aref *ao-started* s) 1
          (aref *ao-channels* s) 2
          (aref *ao-volume* s) audio-volume-one
          (aref *ao-ev* s) event-max
          (aref *ao-first* s) 0
          (aref *ao-nrel* s) 0
          (aref *ao-nqueued* s) 1
          (aref *ao-head-played* s) 0
          (aref *ao-t0* s) (clock-now)
          (aref *ao-t0-frames* s) 0
          (aref *ao-played* s) 0
          (aref *ao-pcm* base) +ash-pcm+
          (aref *ao-frames* base) 480)
    (setq *ash-ao-slot* s))
  nil)

(defun sched:os-call-p (slot)
  (declare (type (unsigned-byte 32) slot))
  (and (= slot 0) (= *ash-done* 0)))

(defun sched:os-fault-p (slot)
  (declare (type (unsigned-byte 32) slot) (ignorable slot))
  nil)

(defun sched:os-step (slot max)
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) max) (ignorable slot max))
  1)

(defun sched:os-call (slot)
  (declare (type (unsigned-byte 32) slot))
  (when (= slot 0)
    ;; Exercise *stage-top* save/restore under machine lock concurrently with +AUDREN-UNIT+
    (let ((top *stage-top*))
      (declare (type (unsigned-byte 32) top))
      (stage-alloc 128)
      (when (and (/= lib::*aout-stage-ea* 0) (< top (+ lib::*aout-stage-ea* (* 4 lib::*aout-stage-frames*))))
        (setq *ash-stage-ok* 0))
      (setq *stage-top* top))
    ;; Exercise concurrent audout-tick under machine lock while +AUDREN-UNIT+ runs unlocked
    (when (= (aref *ao-nqueued* *ash-ao-slot*) 0)
      (setf (aref *ao-nrel* *ash-ao-slot*) 0
            (aref *ao-nqueued* *ash-ao-slot*) 1
            (aref *ao-head-played* *ash-ao-slot*) 0
            (aref *ao-t0* *ash-ao-slot*) (clock-now)
            (aref *ao-t0-frames* *ash-ao-slot*) 0))
    (audout-tick (+ (clock-now) 2000))
    ;; Exercise concurrent RequestUpdate with active device sink
    (let ((rc (audren-update *ash-o* +ash-in+ *ash-in-size* +ash-out+ #x400)))
      (declare (type (unsigned-byte 32) rc))
      (when (= rc rc-ok)
        (setq *ash-updates-ok* (+ *ash-updates-ok* 1))))
    (when (and (>= *ash-updates-ok* 8) (>= *ar-unit-turns* +ash-ticks-target+))
      (setq *ash-done* 1)
      (setf (aref *thr-state* 0) thread-zombie)))
  0)

(defun sched:os-exit-p ()
  (/= *ash-done* 0))

(define-entry main "main" ()
  (host-wmem-reserve +aspace-bits+)
  (kernel-reset)
  (os.horizon.kernel::vm-change +ash-base+ #x20000 7 os.horizon.kernel::ms-normal os.horizon.kernel::perm-rw 0 0)
  (services-reset)
  (ash-setup-buffers)
  (sched-host-set 1)
  ;; Set *audio-volume* to 0.5f so *ar-unit-gain* snapshotting is exercised
  (setq *audio-volume* #x3F000000)
  (let ((open-rc (audren-open 0 +ash-params+ 1 0 0 0)))
    (declare (type (unsigned-byte 32) open-rc))
    (let ((o (if (> *ar-made* 0) (- *ar-made* 1) 0)))
      (declare (type (unsigned-byte 32) o))
      (setq *ash-o* o)
      (audren-update o +ash-in+ *ash-in-size* +ash-out+ #x400)
      (setf (aref *ar-state* o) audren-started)
      (ash-setup-audout)
      (audren-wake-if-threaded o)
      (setf (aref *thr-state* 0) thread-ready
            (aref *thr-fresh* 0) 0
            (aref *thr-mask* 0) 1
            (aref *thr-core* 0) 0)
      (sched-ready-bit-set 0)
      (dotimes (try 40)
        (when (= *ash-done* 0)
          (horizon-run #xFFFFFFFFFFFFFFFF 5000000)))
      (sched-lock-enter +sched-lc-loop+)
      (let* ((unit-ok (and (= open-rc rc-ok)
                           (>= *ar-unit-turns* +ash-ticks-target+)
                           (= (aref *ard-device* (aref *ar-slot* o)) 1)
                           (= *ard-host-n* 480)))
             (gain-ok (= *ar-unit-gain* 0.5))
             (concurrent-ok (and (= *ash-stage-ok* 1)
                                 (> (aref *ao-played* *ash-ao-slot*) 0)
                                 (= *ar-dsp-busy* 0))))
        ;; Exercise unlocked audren-tick with active sink (n > 0) and stopped renderer (n = 0)
        (let ((before-frames (aref *ar-frames* o)))
          (declare (type (unsigned-byte 64) before-frames))
          (setq *audren-next* 0)
          (audren-tick (clock-now))
          (let ((tick-active-ok (> (aref *ar-frames* o) before-frames)))
            (setf (aref *ar-state* o) audren-stopped)
            (setq *audren-next* 0)
            (audren-tick (clock-now))
            (let ((tick-idle-ok (= *ar-dsp-busy* 0)))
              ;; Exercise unlocked ExecuteAudioRendererRendering on a manual renderer with active sink
              (let ((mopen-rc (audren-open 0 +ash-params+ 1 0 0 1)))
                (declare (type (unsigned-byte 32) mopen-rc))
                (let ((mo (if (> *ar-made* 0) (- *ar-made* 1) 0)))
                  (declare (type (unsigned-byte 32) mo))
                  (audren-update mo +ash-in+ *ash-in-size* +ash-out+ #x400)
                  (setf (aref *ar-state* mo) audren-started)
                  (let ((mframes-before (aref *ar-frames* mo)))
                    (declare (type (unsigned-byte 64) mframes-before))
                    (audren-exec-rendering mo)
                    (let ((manual-ok (and (= mopen-rc rc-ok)
                                          (> (aref *ar-frames* mo) mframes-before)
                                          (= *ar-dsp-busy* 0))))
                      (audren-reset)
                      (let ((reset-ok (= *ar-unit-gain* 1.0)))
                        (sched-lock-leave)
                        ;; Regression test: full-ring state load + --unpaced/--deterministic preservation
                        (let ((saved-state lib::*aout-state*)
                              (saved-frames lib::*aout-frames*)
                              (saved-period lib::*aout-period*)
                              (saved-comm lib::*aout-committed*)
                              (saved-played lib::*aout-played*)
                              (saved-pace lib::*aout-pace*)
                              (saved-unpaced lib::*aout-unpaced*))
                          (declare (type (unsigned-byte 8) saved-state saved-pace saved-unpaced)
                                   (type (unsigned-byte 32) saved-frames saved-period)
                                   (type (unsigned-byte 64) saved-comm saved-played))
                          ;; Simulate a loaded state from a paced run with a completely full ring
                          (setq lib::*aout-state* 1
                                lib::*aout-frames* 2048
                                lib::*aout-period* 256
                                lib::*aout-committed* 4096
                                lib::*aout-played* 2048
                                lib::*aout-pace* 1
                                lib::*aout-unpaced* 0)
                          (aout-state-loaded 1)
                          (let ((state-load-ok (and (= lib::*aout-played* 4096)
                                                    (= (lib::aout-free) 1)
                                                    (= lib::*aout-unpaced* 1)
                                                    (= lib::*aout-pace* 0))))
                            ;; Restore previous audio globals
                            (setq lib::*aout-state* saved-state
                                  lib::*aout-frames* saved-frames
                                  lib::*aout-period* saved-period
                                  lib::*aout-committed* saved-comm
                                  lib::*aout-played* saved-played
                                  lib::*aout-pace* saved-pace
                                  lib::*aout-unpaced* saved-unpaced)
                            (ash-say "off-thread audren-unit-run with active device sink" unit-ok)
                            (ash-say "audio-volume gain snapshotted for unlocked ard-host-end" gain-ok)
                            (ash-say "concurrent audout-tick and stage-top safety" concurrent-ok)
                            (ash-say "unlocked audren-tick active and idle paths" (and tick-active-ok tick-idle-ok))
                            (ash-say "unlocked ExecuteAudioRendererRendering path" manual-ok)
                            (ash-say "audren-reset restores ar-unit-gain to 1.0" reset-ok)
                            (ash-say "full-ring state load syncs played and preserves unpaced" state-load-ok))))))))))))))
  0)

#-ctil (main)

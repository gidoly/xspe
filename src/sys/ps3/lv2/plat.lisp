;;;; plat.lisp - the platform's own events: the RSX, vblanks, audio periods, handlers.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; On a PS3 these happen beside the PPU threads: the RSX consumes its FIFO,
;;;; the display raises a vertical blank at its mode's refresh rate (59.94
;;;; or 50 times a second, vidout.lisp's VIDEO-REFRESH-RATE), the audio
;;;; hardware finishes a period every 5.33 ms, and LV2 runs the game's flip
;;;; and vblank handlers on an interrupt thread. Here the scheduler calls
;;;; PLAT-TICK between slices and while every thread sleeps, so everything
;;;; is on the virtual clock (CLOCK-NOW) and runs the same every time:
;;;;
;;;;  - GCM-SERVICE runs the FIFO from GET towards PUT (cheap when idle);
;;;;  - every vblank due by the clock is counted (GCM-VBLANK), and shows a
;;;;    VSYNC flip the FIFO waits at; with a vblank handler set or such a
;;;;    flip, the next vblank is a deadline, so a sleeping game still sees
;;;;    time pass and the flip shows at the vblank's time;
;;;;  - AUDIO-UPDATE runs the audio periods due;
;;;;  - a handler call the RSX owes (GCM-NEXT-HANDLER) starts as a thread of
;;;;    the highest priority on a stack of its own, running handler(arg) and
;;;;    returning into sys_ppu_thread_exit; the next one starts when it ends.
;;;;    That is how an interrupt thread behaves for the game: it runs before
;;;;    the game's threads continue, one at a time.

(in-package :sys.ps3.lv2)

(defconstant handler-stack-size #x4000)

(declaim (type (unsigned-byte 64) *plat-vblanks* *plat-rate-vblank* *plat-rate-time*))
(defparameter *plat-vblanks* 0)       ; vblanks raised since the reset
(defparameter *plat-rate-vblank* 0)   ; the vblank the mode's rate counts from
(defparameter *plat-rate-time* 0)     ; ... and its time
;; *plat-handler*, the slot of the running handler thread, is thread.lisp's: the thread's end clears it

(defun plat-reset ()
  (setq *plat-vblanks* 0 *plat-rate-vblank* 0 *plat-rate-time* 0 *plat-handler* ppu-thread-max))

;; A refresh rate as vblanks a second, PER over SECONDS: 59.94 Hz is
;; 60000 in 1001 s (on a console 59.9398 a second by mftb, [PS3CON]).
(defun vblank-per (rate)
  (declare (type (unsigned-byte 32) rate))
  (if (= rate cell_video_out_refresh_rate_50hz) 50 60000))

(defun vblank-seconds (rate)
  (declare (type (unsigned-byte 32) rate))
  (if (= rate cell_video_out_refresh_rate_50hz) 1 1001))

(defun vblank-time-at (rate n)
  "the virtual time of vblank N, the vblanks since the last change of rate at RATE"
  (declare (type (unsigned-byte 32) rate) (type (unsigned-byte 64) n))
  (+ *plat-rate-time* (floor (* (- n *plat-rate-vblank*) 1000000 (vblank-seconds rate)) (vblank-per rate))))

(defun vblank-time (n)
  "the virtual time of vblank N (the first is one frame after the reset)"
  (declare (type (unsigned-byte 64) n))
  (vblank-time-at (video-refresh-rate) n))

(defun plat-vblank-rate-change (rate)
  "the video mode leaves RATE: the vblanks after the last one come at the
   new mode's rate from it"
  (declare (type (unsigned-byte 32) rate))
  (setq *plat-rate-time* (vblank-time-at rate *plat-vblanks*) *plat-rate-vblank* *plat-vblanks*)
  nil)

(defun plat-next-deadline ()
  "the next moment the platform has something for the game, or NO-DEADLINE"
  (if (not (gcm-vblank-needed-p))
      no-deadline
      (vblank-time (+ *plat-vblanks* 1))))

(defun handler-start (opd arg)
  "start handler(ARG), the function of the OPD, as an interrupt thread would
   run it -> the slot, or PPU-THREAD-MAX when no slot or stack is free"
  (declare (type (unsigned-byte 32) opd) (type (unsigned-byte 64) arg))
  (let ((slot (ppu-thread-free-slot)))
    (if (= slot ppu-thread-max)
        slot
        (let ((stack (arena-alloc *stack-arena* handler-stack-size #x1000)))
          (if (= stack 0)
              ppu-thread-max
              (progn
                (setf (aref *thr-state* slot) thread-ready
                      (aref *thr-join* slot) join-detached
                      (aref *thr-fresh* slot) 1            ; registers set when it first runs
                      (aref *thr-wait* slot) wait-none
                      (aref *thr-atexit* slot) 0
                      (aref *thr-entry* slot) opd
                      (aref *thr-tls* slot) (aref *thr-tls* 0)
                      (aref *thr-arg* slot) arg
                      (aref *thr-arg2* slot) 0
                      (aref *thr-prio* slot) ppu-prio-min
                      (aref *thr-stack* slot) stack
                      (aref *thr-stack-size* slot) handler-stack-size
                      (aref *thr-exit* slot) 0
                      (aref *thr-stamp* slot) 0)
                (sched-spawn-arm)
                (thread-log slot "handler starts")
                slot))))))

(defun plat-handlers ()
  "start the next owed handler call when none is running (the running one's
   end is its thread's: thread-release)"
  (when (= *plat-handler* ppu-thread-max)
    (let ((opd (gcm-next-handler)))
      (unless (= opd 0)
        (setq *plat-handler* (handler-start opd *gcm-handler-arg*))))))

(defun plat-tick ()
  "everything the platform does by the time CLOCK-NOW says it is"
  (let ((now (clock-now)))
    (gcm-service)
    (loop while (>= now (vblank-time (+ *plat-vblanks* 1))) do
      (setq *plat-vblanks* (+ *plat-vblanks* 1))
      (gcm-vblank (vblank-time *plat-vblanks*)))
    (audio-update)
    (plat-handlers)
    nil))

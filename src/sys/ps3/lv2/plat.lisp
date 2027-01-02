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
;;;;  - every vblank due by the clock is counted (GCM-VBLANK), and ends the
;;;;    VSYNC flip that waits for it; with a vblank handler set or such a
;;;;    flip, the next vblank is a deadline, so a sleeping game still sees
;;;;    time pass and the flip ends at the vblank's time;
;;;;  - AUDIO-UPDATE runs the audio periods due; while an audio port is
;;;;    started or a non-NOMIX notify queue is live (with a guest thread or
;;;;    unit alive), the next period is also a deadline in PLAT-NEXT-DEADLINE;
;;;;  - a handler call the RSX owes (GCM-NEXT-HANDLER) starts as a thread of
;;;;    the highest priority on a stack of its own, running handler(arg) and
;;;;    returning into sys_ppu_thread_exit; the next one starts when it ends.
;;;;    That is how an interrupt thread behaves for the game: it runs before
;;;;    the game's threads continue, one at a time.

(in-package :sys.ps3.lv2)

(defconstant handler-stack-size #x4000)
;; Maximum time (us) host-thread mode defers a due vblank while PPU sleepers whose deadline
;; passed before that vblank execute +THR-WOKE-INSNS+ guest instructions (or reach a call) (#3892).
;; Bounded so a stalled thread cannot freeze vblank delivery or hold up more than one vblank.
(defconstant +plat-vb-defer-max-us+ 2000)

(declaim (type (unsigned-byte 64) *plat-vblanks* *plat-rate-vblank* *plat-rate-time* *plat-vb-deferred-until*)
         (type (unsigned-byte 32) *plat-last-rsx-notices* *plat-vblank-hz*))
(defparameter *plat-vblanks* 0)             ; vblanks raised since the reset
(defparameter *plat-rate-vblank* 0)         ; the vblank the mode's rate counts from
(defparameter *plat-rate-time* 0)           ; ... and its time
(defparameter *plat-vb-deferred-until* 0)   ; cap deadline while a vblank waits on due sleepers (0: none)
(defparameter *plat-last-rsx-notices* 0)    ; last observed RSX notice counter (plat-handlers pull)
(defparameter *plat-vblank-hz* 0)           ; 0: the video mode's refresh rate; else N Hz (--vblank-hz)
;; *plat-handler*, the slot of the running handler thread, is thread.lisp's: the thread's end clears it

(defun plat-reset ()
  (setq *plat-vblanks* 0 *plat-rate-vblank* 0 *plat-rate-time* 0 *plat-vb-deferred-until* 0
        *plat-handler* ppu-thread-max
        *plat-last-rsx-notices* (rsx-notices *gcm-rsx*))
  (sched-notice-reset)
  (dotimes (i ppu-thread-max)
    (setf (aref *thr-woke-deadline* i) no-deadline)))

;; A refresh rate as vblanks a second, PER over SECONDS: 59.94 Hz is
;; 60000 in 1001 s (on a console 59.9398 a second by mftb, [PS3CON]).
;; When *PLAT-VBLANK-HZ* is non-zero (--vblank-hz N), vblanks run at N Hz
;; regardless of the video mode's refresh rate.
(defun vblank-per (rate)
  (declare (type (unsigned-byte 32) rate))
  (cond ((/= *plat-vblank-hz* 0) *plat-vblank-hz*)
        ((= rate cell_video_out_refresh_rate_50hz) 50)
        (t 60000)))

(defun vblank-seconds (rate)
  (declare (type (unsigned-byte 32) rate))
  (cond ((/= *plat-vblank-hz* 0) 1)
        ((= rate cell_video_out_refresh_rate_50hz) 1)
        (t 1001)))

(defun vblank-time-at (rate n)
  "the virtual time of vblank N, the vblanks since the last change of rate at RATE"
  (declare (type (unsigned-byte 32) rate) (type (unsigned-byte 64) n))
  (+ *plat-rate-time* (floor (* (- n *plat-rate-vblank*) 1000000 (vblank-seconds rate)) (vblank-per rate))))

(defun vblank-time (n)
  "the virtual time of vblank N (the first is one frame after the reset)"
  (declare (type (unsigned-byte 64) n))
  (vblank-time-at (video-refresh-rate) n))

(defun plat-set-vblank-hz (hz)
  "set the vertical blank rate override to HZ Hz (0: the video mode's refresh rate),
   re-anchoring the vblank timeline at *PLAT-VBLANKS* when vblanks have elapsed"
  (declare (type (unsigned-byte 32) hz))
  (unless (= hz *plat-vblank-hz*)
    (when (/= *plat-vblanks* 0)
      (setq *plat-rate-time* (vblank-time *plat-vblanks*)
            *plat-rate-vblank* *plat-vblanks*))
    (setq *plat-vblank-hz* hz))
  nil)

(defun plat-vblank-rate-change (rate)
  "the video mode leaves RATE: the vblanks after the last one come at the
   new mode's rate from it (no-op while --vblank-hz overrides the rate)"
  (declare (type (unsigned-byte 32) rate))
  (when (= *plat-vblank-hz* 0)
    (setq *plat-rate-time* (vblank-time-at rate *plat-vblanks*) *plat-rate-vblank* *plat-vblanks*))
  nil)

(defun plat-next-deadline ()
  "the next moment the platform has something for the game, or NO-DEADLINE;
   combines the next vblank (or its deferral cap while waiting on due sleepers, #4201)
   with any active notice-handler deferral cap and the next active cellAudio period deadline"
  (let ((vb (cond ((not (gcm-vblank-needed-p)) no-deadline)
                  ((/= *plat-vb-deferred-until* 0) *plat-vb-deferred-until*)
                  (t (vblank-time (+ *plat-vblanks* 1)))))
        (nd (if (or (> *gcm-vblank-handlers* 0) (> *gcm-second-v-handlers* 0))
                (sched-periodic-defer-deadline)
                no-deadline))
        (au (audio-next-deadline)))
    (declare (type (unsigned-byte 64) vb nd au))
    (min vb (min nd au))))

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
   end is its thread's: thread-release). Pulls RSX's notice counter here so
   mid-batch label/semaphore/reference/report writes are seen immediately when a
   periodic handler is owed or due within +PLAT-VB-DEFER-MAX-US+, while notices
   far from any periodic event incur no thread scan or turn cap."
  (when (= *plat-handler* ppu-thread-max)
    (let ((now (clock-now))
          (cur (rsx-notices *gcm-rsx*))
          (periodic-due (or (> *gcm-vblank-handlers* 0) (> *gcm-second-v-handlers* 0))))
      (declare (type (unsigned-byte 64) now) (type (unsigned-byte 32) cur))
      (when (/= cur *plat-last-rsx-notices*)
        (setq *plat-last-rsx-notices* cur)
        (when (or periodic-due
                  (> *gcm-vblanks-queued* 0)
                  (and (gcm-vblank-needed-p)
                       (<= (vblank-time (+ *plat-vblanks* 1)) (+ now +plat-vb-defer-max-us+))))
          (sched-unit-notice-published now +plat-vb-defer-max-us+ +thr-woke-insns+
                                       ppu-thread-max *plat-handler*)))
      (let* ((defer (and periodic-due
                         (sched-periodic-handler-defer-p now ppu-thread-max *plat-handler*)))
             (opd (gcm-next-handler-defer-p defer)))
        (unless (= opd 0)
          (setq *plat-handler* (handler-start opd *gcm-handler-arg*)))))))

(defun plat-vblank-defer-p (now vb-at)
  "Host-thread mode (#3892): T when a vblank due at VB-AT should wait briefly for PPU threads
   whose timed wait expired before VB-AT to execute +THR-WOKE-INSNS+ guest instructions (or reach
   a call). Wakes any still-waiting due sleeper; at +PLAT-VB-DEFER-MAX-US+ past VB-AT, clears all
   deadlines before VB-AT so a starved ready thread holds up at most one vblank."
  (declare (type (unsigned-byte 64) now vb-at))
  (unless (sched-host-mode-p)
    (return-from plat-vblank-defer-p nil))
  (when (>= now (+ vb-at +plat-vb-defer-max-us+))
    (dotimes (i ppu-thread-max)
      (let ((w (aref *thr-woke-deadline* i)))
        (declare (type (unsigned-byte 64) w))
        (when (and (/= w no-deadline) (< (logand w +thr-woke-deadline-mask+) vb-at))
          (setf (aref *thr-woke-deadline* i) no-deadline))))
    (return-from plat-vblank-defer-p nil))
  (let ((waiting nil))
    (dotimes (i ppu-thread-max)
      (unless (= i *plat-handler*)
        (let ((st (aref *thr-state* i)))
          (declare (type (unsigned-byte 8) st))
          (cond
            ((and (= st thread-waiting) (< (aref *thr-deadline* i) vb-at))
             (os-timeout i)
             (sched-spawn-arm)
             (setq waiting t))
            ((= st thread-ready)
             (let ((w (aref *thr-woke-deadline* i)))
               (declare (type (unsigned-byte 64) w))
               (when (and (/= w no-deadline) (< (logand w +thr-woke-deadline-mask+) vb-at))
                 (setq waiting t))))
            ((/= (aref *thr-woke-deadline* i) no-deadline)
             (setf (aref *thr-woke-deadline* i) no-deadline))))))
    waiting))

(defun plat-tick ()
  "everything the platform does by the time CLOCK-NOW says it is"
  (let ((now (clock-now)) (deferred nil))
    (gcm-service-kick)
    (loop
      (let* ((next-n (+ *plat-vblanks* 1))
             (vb-at (vblank-time next-n)))
        (declare (type (unsigned-byte 64) next-n vb-at))
        (when (< now vb-at) (return))
        (when (plat-vblank-defer-p now vb-at)
          (setq deferred t *plat-vb-deferred-until* (+ vb-at +plat-vb-defer-max-us+))
          (return))
        (setq *plat-vblanks* next-n)
        (gcm-vblank vb-at)))
    (unless deferred
      (setq *plat-vb-deferred-until* 0))
    (audio-update)
    (plat-handlers)
    nil))

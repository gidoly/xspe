;;;; schedunlockhost.lisp - compiled host-thread concurrency test for unlocked audren-tick / maxwell-run,
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; per-slot IPC suspend save/restore, nv-gpu-wait-idle, audren-wait-dsp, and services-drain on shutdown.
(in-package :os.horizon.service)

(declaim (type (unsigned-byte 64) *su-gpu-runs* *su-gpu-waits* *su-ipc-ok* *su-ipc-bad* *su-drain-ok*)
         (type (simple-array (unsigned-byte 32) (4)) *su-done*)
         (type (simple-array (unsigned-byte 64) (4)) *su-stage-buf*))
(defparameter *su-gpu-runs* 0)
(defparameter *su-gpu-waits* 0)
(defparameter *su-ipc-ok* 0)
(defparameter *su-ipc-bad* 0)
(defparameter *su-drain-ok* 0)
(defparameter *su-done* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *su-stage-buf* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))

(defconstant +su-iters+ 32)

(defun su-check-ipc (slot iter)
  "Simulate an active IPC request on host thread SLOT, release sched_lock via nv-gpu-run-unlocked or
   nv-gpu-wait-idle/audren-wait-dsp, and verify all HIPC/CMIF globals survive concurrent IPCs."
  (declare (type (unsigned-byte 32) slot iter))
  (let ((msg (+ #x10000000 (* slot #x1000) (* iter #x20)))
        (ses (+ 1 slot))
        (cmd (+ 10 (* slot 16) iter))
        (rc (+ #x200 (* slot 32) iter))
        (h (+ #x4000 (* slot 64) iter))
        (b0 (logand (+ #x50 (* slot 17) iter) #xFF)))
    (declare (type (unsigned-byte 64) msg) (type (unsigned-byte 32) ses cmd rc h) (type (unsigned-byte 8) b0))
    (setq os.horizon.ipc::*ipc-in-flight* 1
          os.horizon.ipc::*rq-msg* msg
          os.horizon.ipc::*rq-ses* ses
          os.horizon.ipc::*rq-cmd* cmd
          os.horizon.ipc::*rp-rc* rc
          os.horizon.ipc::*tr-h* h)
    (setf (aref os.horizon.ipc::*rp-out* 0) b0)
    (if (= (logand slot 1) 0)
        (progn
          (nv-gpu-run-unlocked (clock-now))
          (setq *su-gpu-runs* (+ *su-gpu-runs* 1)))
        (progn
          (nv-gpu-wait-idle)
          (audren-wait-dsp)
          (setq *su-gpu-waits* (+ *su-gpu-waits* 1))))
    (let ((ok (and (= os.horizon.ipc::*ipc-in-flight* 1)
                   (= os.horizon.ipc::*rq-msg* msg)
                   (= os.horizon.ipc::*rq-ses* ses)
                   (= os.horizon.ipc::*rq-cmd* cmd)
                   (= os.horizon.ipc::*rp-rc* rc)
                   (= os.horizon.ipc::*tr-h* h)
                   (= (aref os.horizon.ipc::*rp-out* 0) b0))))
      (setq os.horizon.ipc::*ipc-in-flight* 0)
      (if ok
          (setq *su-ipc-ok* (+ *su-ipc-ok* 1))
          (setq *su-ipc-bad* (+ *su-ipc-bad* 1)))))
  nil)

(defun sched:os-call-p (slot)
  (declare (type (unsigned-byte 32) slot))
  (and (< slot 2) (< (aref *su-done* slot) +su-iters+)))

(defun sched:os-fault-p (slot)
  (declare (type (unsigned-byte 32) slot) (ignorable slot))
  nil)

(defun sched:os-step (slot max)
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) max) (ignorable slot max))
  1)

(defun sched:os-call (slot)
  (declare (type (unsigned-byte 32) slot))
  (let ((it (aref *su-done* slot)))
    (declare (type (unsigned-byte 32) it))
    (when (< it +su-iters+)
      (su-check-ipc slot it)
      (setf (aref *su-done* slot) (+ it 1))
      (when (>= (+ it 1) +su-iters+)
        (setf (aref *thr-state* slot) thread-zombie))))
  0)

(defun sched:os-exit-p ()
  (and (>= (aref *su-done* 0) +su-iters+) (>= (aref *su-done* 1) +su-iters+)))

(defun su-say (label ok)
  (host-write-string label)
  (host-write-string (if ok ": ok" ": FAIL"))
  (host-newline)
  nil)

(define-entry main "main" ()
  (host-wmem-reserve +aspace-bits+)
  (kernel-reset)
  (services-reset)
  ;; Open and start one audio renderer slot so audren-tick takes the unlocked ard-frame DSP path
  (let ((slot (ard-open 48000 240 4 0 1 1 0 0 0)))
    (declare (type (unsigned-byte 32) slot))
    (when (< slot ard-slots)
      (setf (aref *ar-open* 0) 1
            (aref *ar-manual* 0) 0
            (aref *ar-state* 0) audren-started
            (aref *ar-slot* 0) slot
            (aref *ar-ev* 0) (event-new 0)
            (aref *ar-frames* 0) 0)
      (setq *ar-open-count* 1)))
  (sched-host-set 1)
  (dotimes (slot 2)
    (setf (aref *thr-state* slot) thread-ready
          (aref *thr-fresh* slot) 0
          (aref *thr-mask* slot) (ash 1 slot)
          (aref *thr-core* slot) slot
          (aref *su-done* slot) 0)
    (sched-ready-bit-set slot))
  (horizon-run #xFFFFFFFFFFFFFFFF 1000000)
  (sched-lock-enter +sched-lc-loop+)
  ;; Exercise async GPFIFO staging push + copy-by-value + services-drain
  (let ((ch (maxwell-channel-open)))
    (declare (type (unsigned-byte 32) ch))
    (setf (aref *su-stage-buf* 0) 0 (aref *su-stage-buf* 1) 0)
    (when (= (nv-gpu-stage-begin ch 2) 1)
      (nv-gpu-stage-entry (aref *su-stage-buf* 0))
      (nv-gpu-stage-entry (aref *su-stage-buf* 1)))
    (setf (aref *su-stage-buf* 0) #xDEADBEEF)
    (nv-gpu-kick)
    (nv-gpu-wait-idle)
    (when (= (nv-gpu-stage-begin ch 1) 1)
      (nv-gpu-stage-entry 0))
    (audren-tick (+ *audren-next* 1))
    (services-drain)
    (maxwell-channel-close ch))
  (when (and (= *ar-dsp-busy* 0) (= *nv-gpu-busy* 0) (= *vi-parcel-busy* 0)
             (= *ar-dsp-waiters* 0) (= *nv-gpu-waiters* 0) (= *vi-parcel-waiters* 0)
             (= (aref *ar-dsp-wait-mask* 0) 0) (= (aref *ar-dsp-wait-mask* 5) 0)
             (= (aref *nv-gpu-wait-mask* 0) 0) (= (aref *nv-gpu-wait-mask* 5) 0)
             (= (aref *vi-parcel-wait-mask* 0) 0) (= (aref *vi-parcel-wait-mask* 5) 0)
             (= (nv-gpu-staged-count) 0)
             (nv-gpu-stage-room-p 1)
             (= (nv-gpu-stage-begin +channels+ 1) 0)
             (= (nv-gpu-stage-begin 0 (+ +job-entries+ 1)) 0)
             (> (aref *ar-frames* 0) 0))
    (setq *su-drain-ok* 1))
  ;; Unit-check sched-wmask-add / del / clear on normal slots and overflow slot >= 320.
  (let ((tm (make-array 6 :element-type '(unsigned-byte 64) :initial-element 0))
        (wmask-ok t))
    (declare (type (simple-array (unsigned-byte 64) (6)) tm))
    (sched-wmask-add tm 0)
    (sched-wmask-add tm 63)
    (sched-wmask-add tm 64)
    (sched-wmask-add tm 287)
    (sched-wmask-add tm 350)
    (unless (and (= (aref tm 0) (logior 1 (ash 1 63)))
                 (= (aref tm 1) 1)
                 (= (aref tm 4) (ash 1 31))
                 (= (aref tm 5) 1))
      (setq wmask-ok nil))
    (sched-wmask-del tm 63)
    (sched-wmask-del tm 350)
    (unless (and (= (aref tm 0) 1) (= (aref tm 5) 0))
      (setq wmask-ok nil))
    (sched-wmask-clear tm)
    (dotimes (i 6)
      (unless (= (aref tm i) 0) (setq wmask-ok nil)))
    ;; Verify frame-bounded slice stopping: services-slice-begin clears os-slice-stop-p;
    ;; vi-count-shown advances *vi-shown*, triggers os-slice-stop-p, and signals thread-max.
    (services-slice-begin 16000)
    (when (or (os-slice-stop-p) (/= (os-slice-usec) 16000) (/= (os-host-tick) 4000))
      (setq wmask-ok nil))
    (vi-count-shown)
    (unless (os-slice-stop-p) (setq wmask-ok nil))
    (services-slice-begin 0)
    (when (or (os-slice-stop-p) (/= (os-slice-usec) 0)) (setq wmask-ok nil))
    (sched-lock-leave)
    (su-say "host mode active" (sched-host-mode-p))
    (su-say "unlocked nv-gpu-run-unlocked turns" (= *su-gpu-runs* +su-iters+))
    (su-say "nv-gpu-wait-idle / audren-wait-dsp waits" (= *su-gpu-waits* +su-iters+))
    (su-say "IPC globals preserved across unlock/wait" (and (= *su-ipc-ok* (* 2 +su-iters+)) (= *su-ipc-bad* 0)))
    (su-say "services-drain left DSP and GPU idle" (= *su-drain-ok* 1))
    (su-say "sched-wmask add/del/clear and overflow" wmask-ok))
  0)

#-ctil (main)

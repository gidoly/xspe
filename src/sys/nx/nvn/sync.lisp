;;;; sync.lisp - NVNsync and NVNevent, writing Maxwell puller syncpoint and semaphore methods.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn_object.c, nvn_queue.c and
;;;; src/isa/maxwell/puller.lisp ([SCARLETNX]).

(in-package :sys.nx.nvn)

;;; ---- NVNsync -----------------------------------------------------------------------------------------------

(defun nvn-sync-initialize (sync dev)
  (declare (type (unsigned-byte 64) sync dev) (ignore dev))
  (nvn-zero sync #x20)
  (nw32 (+ sync +snc-magic+) +nvn-magic-snc+)
  1)

(defun nvn-sync-finalize (sync)
  (declare (type (unsigned-byte 64) sync))
  (nw32 (+ sync +snc-magic+) 0)
  nil)

(defun nvn-queue-fence-sync (q sync condition flags)
  "promise a syncpoint increment on Q's channel, store it in SYNC, and submit puller SYNCPOINTB increment"
  (declare (type (unsigned-byte 64) q sync) (type (unsigned-byte 32) condition flags) (ignore condition flags))
  (let* ((ch (nr32 (+ q +q-channel+)))
         (val (maxwell-syncpt-promise ch 1))
         (gva (nvn-scratch-alloc 32)))
    (declare (type (unsigned-byte 32) ch val) (type (unsigned-byte 64) gva))
    (nw32 (+ sync +snc-fenced+) 1)
    (nw32 (+ sync +snc-syncpt+) ch)
    (nw32 (+ sync +snc-value+) val)
    (mx-write32 gva (pb-header +pb-increasing+ +nvn-sub-3d+ +p-syncpoint-b+ 1))
    (mx-write32 (+ gva 4) (logior (ash ch 8) 1))
    (maxwell-submit-begin ch 1 0 +no-syncpt+ 0)
    (maxwell-submit-entry (logior gva (ash 2 42)))
    (setq *nvn-submits* (+ *nvn-submits* 1)))
  nil)

(defun nvn-queue-wait-sync (q sync)
  "submit puller SYNCPOINTA + SYNCPOINTB wait on Q's channel for SYNC's syncpoint threshold"
  (declare (type (unsigned-byte 64) q sync))
  (when (= (nr32 (+ sync +snc-fenced+)) 1)
    (let ((ch (nr32 (+ q +q-channel+)))
          (sp (nr32 (+ sync +snc-syncpt+)))
          (val (nr32 (+ sync +snc-value+)))
          (gva (nvn-scratch-alloc 32)))
      (declare (type (unsigned-byte 32) ch sp val) (type (unsigned-byte 64) gva))
      (mx-write32 gva (pb-header +pb-increasing+ +nvn-sub-3d+ +p-syncpoint-a+ 2))
      (mx-write32 (+ gva 4) val)
      (mx-write32 (+ gva 8) (ash sp 8))
      (maxwell-submit-begin ch 1 0 +no-syncpt+ 0)
      (maxwell-submit-entry (logior gva (ash 3 42)))
      (setq *nvn-submits* (+ *nvn-submits* 1))))
  nil)

(defun nvn-sync-wait (sync timeout-ns)
  "wait for SYNC's Maxwell syncpoint -> NVNsyncWaitResult"
  (declare (type (unsigned-byte 64) sync timeout-ns) (ignore timeout-ns))
  (if (= (nr32 (+ sync +snc-fenced+)) 0)
      +nvn-sync-already-signaled+
      (let ((sp (nr32 (+ sync +snc-syncpt+)))
            (val (nr32 (+ sync +snc-value+))))
        (declare (type (unsigned-byte 32) sp val))
        (if (maxwell-syncpt-reached-p sp val)
            +nvn-sync-already-signaled+
            (progn
              (maxwell-run *nvn-now*)
              (if (maxwell-syncpt-reached-p sp val)
                  +nvn-sync-condition-satisfied+
                  +nvn-sync-timeout-expired+))))))

(defun nvn-cmd-fence-sync (cb sync condition flags)
  "record a puller SYNCPOINTB increment directly into CB (using SYNC's syncpoint or default +SYNCPT-FIRST+)"
  (declare (type (unsigned-byte 64) cb sync) (type (unsigned-byte 32) condition flags) (ignore condition flags))
  (let* ((sp (if (> (nr32 (+ sync +snc-syncpt+)) 0) (nr32 (+ sync +snc-syncpt+)) +syncpt-first+))
         (val (maxwell-syncpt-promise sp 1)))
    (declare (type (unsigned-byte 32) sp val))
    (nw32 (+ sync +snc-fenced+) 1)
    (nw32 (+ sync +snc-syncpt+) sp)
    (nw32 (+ sync +snc-value+) val)
    (nvn-emit-puller-1 cb +p-syncpoint-b+ (logior (ash sp 8) 1)))
  nil)

(defun nvn-cmd-wait-sync (cb sync)
  "record puller SYNCPOINTA + SYNCPOINTB wait directly into CB"
  (declare (type (unsigned-byte 64) cb sync))
  (when (= (nr32 (+ sync +snc-fenced+)) 1)
    (let ((sp (nr32 (+ sync +snc-syncpt+)))
          (val (nr32 (+ sync +snc-value+))))
      (declare (type (unsigned-byte 32) sp val))
      (nvn-emit-2 cb +nvn-sub-3d+ +p-syncpoint-a+ val (ash sp 8))))
  nil)

;;; ---- NVNevent -> Maxwell puller SEMAPHOREA..D --------------------------------------------------------------

(defun nvn-event-builder-set-defaults (b)
  (declare (type (unsigned-byte 64) b))
  (nw64 (+ b +evtb-pool+) 0)
  (nw64 (+ b +evtb-offset+) 0)
  nil)

(defun nvn-event-builder-set-storage (b pool offset)
  (declare (type (unsigned-byte 64) b pool offset))
  (nw64 (+ b +evtb-pool+) pool)
  (nw64 (+ b +evtb-offset+) offset)
  nil)

(defun nvn-event-initialize (ev builder)
  (declare (type (unsigned-byte 64) ev builder))
  (let* ((pool (nr64 (+ builder +evtb-pool+)))
         (off (nr64 (+ builder +evtb-offset+)))
         (cpu (+ (nr64 (+ pool +mp-memory+)) off))
         (gpu (+ (nr64 (+ pool +mp-gpu+)) off)))
    (declare (type (unsigned-byte 64) pool off cpu gpu))
    (nw32 (+ ev +evt-magic+) +nvn-magic-evt+)
    (nw64 (+ ev +evt-cpu+) cpu)
    (nw64 (+ ev +evt-gpu+) gpu)
    (nw64 (+ ev +evt-pool+) pool)
    (nw64 (+ ev +evt-offset+) off)
    1))

(defun nvn-event-finalize (ev)
  (declare (type (unsigned-byte 64) ev))
  (nw32 (+ ev +evt-magic+) 0)
  nil)

(defun nvn-event-get-value (ev)
  (declare (type (unsigned-byte 64) ev))
  (nr32 (nr64 (+ ev +evt-cpu+))))

(defun nvn-event-signal (ev mode value)
  (declare (type (unsigned-byte 64) ev) (type (unsigned-byte 32) mode value))
  (let ((cpu (nr64 (+ ev +evt-cpu+))))
    (declare (type (unsigned-byte 64) cpu))
    (if (= mode +nvn-event-signal-add+)
        (nw32 cpu (wrap 32 (+ (nr32 cpu) value)))
        (nw32 cpu value)))
  nil)

(defun nvn-cmd-signal-event (cb ev mode location flags value)
  "emit puller SEMAPHOREA..D 4-byte RELEASE of VALUE to EV's GPU address"
  (declare (type (unsigned-byte 64) cb ev) (type (unsigned-byte 32) mode location flags value)
           (ignore mode location flags))
  (let ((gva (nr64 (+ ev +evt-gpu+))))
    (declare (type (unsigned-byte 64) gva))
    (nvn-emit-inc cb +nvn-sub-3d+ +p-semaphore-a+ 4)
    (nvn-emit-word cb (ldb (byte 8 32) gva))
    (nvn-emit-word cb (ldb (byte 32 0) gva))
    (nvn-emit-word cb value)
    ;; bit 24 set = 4-byte release (puller.lisp)
    (nvn-emit-word cb (logior +sem-release+ (ash 1 24))))
  nil)

(defun nvn-cmd-wait-event (cb ev wait-mode value)
  "emit puller SEMAPHOREA..D ACQUIRE (EQUAL or GEQUAL) of VALUE at EV's GPU address"
  (declare (type (unsigned-byte 64) cb ev) (type (unsigned-byte 32) wait-mode value))
  (let ((gva (nr64 (+ ev +evt-gpu+)))
        (op (if (= wait-mode +nvn-event-wait-gequal+) +sem-acquire-gequal+ +sem-acquire-equal+)))
    (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) op))
    (nvn-emit-inc cb +nvn-sub-3d+ +p-semaphore-a+ 4)
    (nvn-emit-word cb (ldb (byte 8 32) gva))
    (nvn-emit-word cb (ldb (byte 32 0) gva))
    (nvn-emit-word cb value)
    (nvn-emit-word cb op))
  nil)

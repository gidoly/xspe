;;;; sync.lisp - NVNsync and NVNevent, writing Maxwell puller syncpoint and semaphore methods.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn_object.c, nvn_queue.c and
;;;; src/isa/sm53/puller.lisp ([SCARLETNX]).

(in-package :sys.nx.nvn)

;;; ---- NVNsync -----------------------------------------------------------------------------------------------

(defun nvn-sync-initialize (sync dev)
  (declare (type (unsigned-byte 64) sync dev) (ignore dev))
  (nvn-zero sync #x20)
  (nw32 (+ sync +snc-magic+) +nvn-magic-snc+)
  1)

(defun nvn-sync-initialize-from-fenced-glsync (sync dev gl-sync status)
  "OpenGL interop sync: no OpenGL here, zero SYNC, write status 1 (unsupported/failure, ScarletNX nvn_object.c) if non-null, return 0 (NVN_FALSE)"
  (declare (type (unsigned-byte 64) sync dev status) (type (unsigned-byte 32) gl-sync) (ignore dev gl-sync))
  (unless (= sync 0) (nvn-zero sync #x20))
  (unless (= status 0) (nw32 status 1))
  (when (nvn-say-once 67)
    (say 0 "nvn: the program asked for an OpenGL sync, which the kit has no OpenGL for"))
  0)

(defun nvn-sync-create-glsync (sync gl-sync)
  "OpenGL interop sync create: no OpenGL here, write nothing, return 4 (failure)"
  (declare (type (unsigned-byte 64) sync gl-sync) (ignore sync gl-sync))
  (when (nvn-say-once 67)
    (say 0 "nvn: the program asked for an OpenGL sync, which the kit has no OpenGL for"))
  4)

(defun nvn-sync-ensure-sp (sync)
  "return SYNC's syncpoint id, allocating one from nvdrv's allocator on first use -> id, or 0 if none free"
  (declare (type (unsigned-byte 64) sync))
  (let ((sp (nr32 (+ sync +snc-syncpt+))))
    (declare (type (unsigned-byte 32) sp))
    (if (/= sp 0)
        sp
        (let ((alloc (nv-syncpt-alloc)))
          (declare (type (unsigned-byte 32) alloc))
          (if (= alloc 0)
              (progn
                (when (nvn-refuse 12)
                  (say 0 "nvn: syncpoint allocation refused: all " (udec (- +channels+ +syncpt-first+))
                       " nvdrv syncpoints in use"))
                0)
              (progn
                (nw32 (+ sync +snc-syncpt+) alloc)
                alloc))))))

(defun nvn-sync-finalize (sync)
  (declare (type (unsigned-byte 64) sync))
  (let ((sp (nr32 (+ sync +snc-syncpt+))))
    (declare (type (unsigned-byte 32) sp))
    (when (/= sp 0)
      (nv-syncpt-free sp)
      (nw32 (+ sync +snc-syncpt+) 0)))
  (nw32 (+ sync +snc-fenced+) 0)
  (nw32 (+ sync +snc-magic+) 0)
  nil)

(defun nvn-queue-fence-sync (q sync condition flags)
  "allocate a syncpoint from nvdrv for SYNC, promise an increment, and submit puller SYNCPOINTB increment on Q's channel"
  (declare (type (unsigned-byte 64) q sync) (type (unsigned-byte 32) condition flags) (ignore condition flags))
  (let ((ch (nr32 (+ q +q-channel+)))
        (sp (nvn-sync-ensure-sp sync)))
    (declare (type (unsigned-byte 32) ch sp))
    (when (/= sp 0)
      (let ((val (maxwell-syncpt-promise sp 1))
            (gva (nvn-scratch-alloc 32)))
        (declare (type (unsigned-byte 32) val) (type (unsigned-byte 64) gva))
        (nw32 (+ sync +snc-fenced+) 1)
        (nw32 (+ sync +snc-value+) val)
        (mx-write32 gva (pb-header +pb-increasing+ +nvn-sub-3d+ +p-syncpoint-b+ 1))
        (mx-write32 (+ gva 4) (logior (ash sp 8) 1))
        (maxwell-submit-begin ch 1 0 +no-syncpt+ 0)
        (maxwell-submit-entry (logior gva (ash 2 42)))
        (setq *nvn-submits* (+ *nvn-submits* 1)))))
  nil)

(defun nvn-queue-wait-sync (q sync)
  "submit puller SYNCPOINTA + SYNCPOINTB wait on Q's channel for SYNC's syncpoint threshold"
  (declare (type (unsigned-byte 64) q sync))
  (when (= (nr32 (+ sync +snc-fenced+)) 1)
    (let ((sp (nr32 (+ sync +snc-syncpt+))))
      (declare (type (unsigned-byte 32) sp))
      (when (/= sp 0)
        (let ((ch (nr32 (+ q +q-channel+)))
              (val (nr32 (+ sync +snc-value+)))
              (gva (nvn-scratch-alloc 32)))
          (declare (type (unsigned-byte 32) ch val) (type (unsigned-byte 64) gva))
          (mx-write32 gva (pb-header +pb-increasing+ +nvn-sub-3d+ +p-syncpoint-a+ 2))
          (mx-write32 (+ gva 4) val)
          (mx-write32 (+ gva 8) (ash sp 8))
          (maxwell-submit-begin ch 1 0 +no-syncpt+ 0)
          (maxwell-submit-entry (logior gva (ash 3 42)))
          (setq *nvn-submits* (+ *nvn-submits* 1))))))
  nil)

(defun nvn-sync-wait (sync timeout-ns)
  "wait for SYNC's Maxwell syncpoint -> NVNsyncWaitResult"
  (declare (type (unsigned-byte 64) sync timeout-ns) (ignore timeout-ns))
  (if (or (= sync 0)
          (/= (nr32 (+ sync +snc-magic+)) +nvn-magic-snc+)
          (= (nr32 (+ sync +snc-fenced+)) 0))
      +nvn-sync-failed+
      (let ((sp (nr32 (+ sync +snc-syncpt+)))
            (val (nr32 (+ sync +snc-value+))))
        (declare (type (unsigned-byte 32) sp val))
        (if (or (= sp 0) (maxwell-syncpt-reached-p sp val))
            +nvn-sync-already-signaled+
            (progn
              (maxwell-run *nvn-now*)
              (if (maxwell-syncpt-reached-p sp val)
                  +nvn-sync-condition-satisfied+
                  +nvn-sync-timeout-expired+))))))

(defun nvn-cmd-fence-sync (cb sync condition flags)
  "record a puller SYNCPOINTB increment directly into CB using SYNC's nvdrv-allocated syncpoint"
  (declare (type (unsigned-byte 64) cb sync) (type (unsigned-byte 32) condition flags) (ignore condition flags))
  (let ((sp (nvn-sync-ensure-sp sync)))
    (declare (type (unsigned-byte 32) sp))
    (when (/= sp 0)
      (let ((val (maxwell-syncpt-promise sp 1)))
        (declare (type (unsigned-byte 32) val))
        (nw32 (+ sync +snc-fenced+) 1)
        (nw32 (+ sync +snc-value+) val)
        (nvn-emit-puller-1 cb +p-syncpoint-b+ (logior (ash sp 8) 1)))))
  nil)

(defun nvn-cmd-wait-sync (cb sync)
  "record puller SYNCPOINTA + SYNCPOINTB wait directly into CB"
  (declare (type (unsigned-byte 64) cb sync))
  (when (= (nr32 (+ sync +snc-fenced+)) 1)
    (let ((sp (nr32 (+ sync +snc-syncpt+)))
          (val (nr32 (+ sync +snc-value+))))
      (declare (type (unsigned-byte 32) sp val))
      (when (/= sp 0)
        (nvn-emit-2 cb +nvn-sub-3d+ +p-syncpoint-a+ val (ash sp 8)))))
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
  (let ((pool (nr64 (+ builder +evtb-pool+)))
        (off (nr64 (+ builder +evtb-offset+))))
    (declare (type (unsigned-byte 64) pool off))
    (if (or (= pool 0)
            (/= (nr32 (+ pool +mp-magic+)) +nvn-magic-pol+)
            (= (nr64 (+ pool +mp-memory+)) 0))
        0
        (let ((cpu (+ (nr64 (+ pool +mp-memory+)) off))
              (gpu (+ (nr64 (+ pool +mp-gpu+)) off)))
          (declare (type (unsigned-byte 64) cpu gpu))
          (nw32 (+ ev +evt-magic+) +nvn-magic-evt+)
          (nw64 (+ ev +evt-cpu+) cpu)
          (nw64 (+ ev +evt-gpu+) gpu)
          (nw64 (+ ev +evt-pool+) pool)
          (nw64 (+ ev +evt-offset+) off)
          1))))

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
    (unless (= cpu 0)
      (if (= mode +nvn-event-signal-add+)
          (nw32 cpu (wrap 32 (+ (nr32 cpu) value)))
          (nw32 cpu value))
      (maxwell-run *nvn-now*)))
  nil)

(defun nvn-cmd-signal-event (cb ev mode location flags value)
  "emit 3D SET_REPORT_SEMAPHOREA..D 1-word RELEASE (with ADD reduction when MODE is add) at EV's GPU address"
  (declare (type (unsigned-byte 64) cb ev) (type (unsigned-byte 32) mode location flags value)
           (ignore flags))
  (let* ((gva (nr64 (+ ev +evt-gpu+)))
         (loc (case location
                (0 (mxw :3d set-report-semaphore-d (pipeline-location data-assembler)))
                (1 (mxw :3d set-report-semaphore-d (pipeline-location vpc)))
                (otherwise (mxw :3d set-report-semaphore-d (pipeline-location all)))))
         (red (if (= mode +nvn-event-signal-add+)
                  (mxw :3d set-report-semaphore-d (reduction-enable true) (reduction-op red-add)
                       (reduction-format unsigned-32))
                  0))
         (d (logior (mxw :3d set-report-semaphore-d (operation release) (structure-size one-word)) loc red)))
    (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) loc red d))
    (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-report-semaphore-a) 4)
    (nvn-emit-word cb (ldb (byte 8 32) gva))
    (nvn-emit-word cb (ldb (byte 32 0) gva))
    (nvn-emit-word cb value)
    (nvn-emit-word cb d))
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

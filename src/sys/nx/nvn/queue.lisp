;;;; queue.lisp - NVNqueue and NVNqueueBuilder: opening Maxwell channels and submitting GPFIFO entries.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn_queue.c ([SCARLETNX]).
;;;;
;;;; nvnQueueInitialize opens a Maxwell channel (maxwell-channel-open), submits
;;;; an initialization pushbuffer binding subchannels 0..4 (+class-3d+,
;;;; +class-compute+, +class-i2m+, +class-2d+, +class-dma+) and configuring the
;;;; device's window origin and depth mode, and runs it through maxwell-run.
;;;; nvnQueueSubmitCommands walks each NVNcommandHandle's control stream,
;;;; collects GPFIFO segment entries, and submits them to the queue's channel
;;;; via maxwell-submit-begin / maxwell-submit-entry.

(in-package :sys.nx.nvn)

(defconstant +nvn-gpfifo-max+ 1024)
(defconstant +nvn-call-stack-max+ 8)

(declaim (type (simple-array (unsigned-byte 64) (1024)) *nvn-gpfifo*)
         (type (simple-array (unsigned-byte 64) (8)) *nvn-call-stack*))
(defparameter *nvn-gpfifo* (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *nvn-call-stack* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))

;;; ---- NVNqueueBuilder ---------------------------------------------------------------------------------------

(defun nvn-queue-builder-set-defaults (b)
  "the device's defaults; the builder keeps its device, as the driver's does"
  (declare (type (unsigned-byte 64) b))
  (let ((dev (nr64 (+ b +qb-device+))))
    (declare (type (unsigned-byte 64) dev))
    (nvn-zero b #x38)
    (nw64 (+ b +qb-device+) dev))
  (nw16 (+ b +qb-priority+) 100)                ; NORMAL
  (nw32 (+ b +qb-cmd-size+) #x10000)
  (nw32 (+ b +qb-compute-size+) #x40000)
  (nw32 (+ b +qb-ctl-size+) #x4000)
  (nw32 (+ b +qb-flush-thresh+) #x1000)
  nil)

(defun nvn-queue-builder-set-device (b dev)
  (declare (type (unsigned-byte 64) b dev))
  (nw64 (+ b +qb-device+) dev)
  nil)

(defun nvn-queue-builder-set-flags (b flags)
  (declare (type (unsigned-byte 64) b) (type (unsigned-byte 32) flags))
  (nw32 (+ b +qb-flags+) flags)
  nil)

(defun nvn-queue-builder-set-command-memory-size (b sz)
  (declare (type (unsigned-byte 64) b) (type (unsigned-byte 32) sz))
  (nw32 (+ b +qb-cmd-size+) sz)
  (nw8 (+ b +qb-set+) (logior (nr8 (+ b +qb-set+)) 1))
  nil)

(defun nvn-queue-builder-set-compute-memory-size (b sz)
  (declare (type (unsigned-byte 64) b) (type (unsigned-byte 32) sz))
  (nw32 (+ b +qb-compute-size+) sz)
  (nw8 (+ b +qb-set+) (logior (nr8 (+ b +qb-set+)) 2))
  nil)

(defun nvn-queue-builder-set-control-memory-size (b sz)
  (declare (type (unsigned-byte 64) b) (type (unsigned-byte 32) sz))
  (nw32 (+ b +qb-ctl-size+) sz)
  (nw8 (+ b +qb-set+) (logior (nr8 (+ b +qb-set+)) 4))
  nil)

(defun nvn-queue-builder-set-command-flush-threshold (b sz)
  (declare (type (unsigned-byte 64) b) (type (unsigned-byte 32) sz))
  (nw32 (+ b +qb-flush-thresh+) sz)
  (nw8 (+ b +qb-set+) (logior (nr8 (+ b +qb-set+)) 8))
  nil)

(defun nvn-queue-builder-get-queue-memory-size (b)
  (declare (type (unsigned-byte 64) b))
  (let ((cmd (nr32 (+ b +qb-cmd-size+)))
        (comp (nr32 (+ b +qb-compute-size+)))
        (ctl (nr32 (+ b +qb-ctl-size+))))
    (declare (type (unsigned-byte 32) cmd comp ctl))
    ;; command + control + compute + driver overhead, rounded to 4 KiB
    (logand (+ cmd ctl comp #x9000 #xFFF) (lognot #xFFF))))

(defun nvn-queue-builder-set-queue-memory (b mem sz)
  (declare (type (unsigned-byte 64) b mem) (type (unsigned-byte 32) sz))
  (nw64 (+ b +qb-memory+) mem)
  (nw32 (+ b +qb-memory-size+) sz)
  nil)

;;; ---- NVNqueue ----------------------------------------------------------------------------------------------

(defun nvn-queue-channel (q)
  "Maxwell channel id bound to NVNqueue Q"
  (declare (type (unsigned-byte 64) q))
  (nr32 (+ q +q-channel+)))

(defun nvn-queue-submit-inline (q nwords)
  "submit NWORDS already written at Q's scratch GPU address"
  (declare (type (unsigned-byte 64) q) (type (unsigned-byte 32) nwords))
  (let ((ch (nr32 (+ q +q-channel+)))
        (gva (nr64 (+ q +q-scratch-gpu+))))
    (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 64) gva))
    (maxwell-submit-begin ch 1 0 +no-syncpt+ 0)
    (maxwell-submit-entry (logior gva (ash nwords 42)))
    (setq *nvn-submits* (+ *nvn-submits* 1)))
  nil)

(defun nvn-queue-initialize (q builder)
  "open a Maxwell channel, bind the 5 engines and configure device origin/depth mode -> 1 (or 0 if no channels)"
  (declare (type (unsigned-byte 64) q builder))
  (let ((ch (maxwell-channel-open))
        (dev (nr64 (+ builder +qb-device+))))
    (declare (type (unsigned-byte 32) ch) (type (unsigned-byte 64) dev))
    (if (= ch 0)
        (progn
          (when (nvn-refuse 6)
            (say 0 "nvn: queue initialize refused: no Maxwell channels free (all " (udec +channels+) " in use)"))
          0)
        (let ((gva (nvn-scratch-alloc 512))
              (origin (if (/= dev 0) (nr32 (+ dev +dev-origin+)) +nvn-origin-lower-left+))
              (dmode (if (/= dev 0) (nr32 (+ dev +dev-depth-mode+)) +nvn-depth-minus-w+))
              (i 0))
          (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) origin dmode i))
          (nw32 (+ q +q-magic+) +nvn-magic-que+)
          (nw32 (+ q +q-channel+) ch)
          (nw64 (+ q +q-device+) dev)
          (nw64 (+ q +q-submits+) 0)
          (nw64 (+ q +q-scratch-gpu+) gva)
          ;; bind subchannels 0..4 to 3D, Compute, I2M, 2D, DMA
          (macrolet ((put (w)
                       `(progn (mx-write32 (+ gva (* 4 i)) ,w) (setq i (+ i 1)))))
            (put (pb-header +pb-increasing+ +nvn-sub-3d+ +p-bind-object+ 1))
            (put +class-3d+)
            (put (pb-header +pb-increasing+ +nvn-sub-compute+ +p-bind-object+ 1))
            (put +class-compute+)
            (put (pb-header +pb-increasing+ +nvn-sub-i2m+ +p-bind-object+ 1))
            (put +class-i2m+)
            (put (pb-header +pb-increasing+ +nvn-sub-2d+ +p-bind-object+ 1))
            (put +class-2d+)
            (put (pb-header +pb-increasing+ +nvn-sub-dma+ +p-bind-object+ 1))
            (put +class-dma+)
            ;; set window origin and depth clip mode from device
            (put (pb-header +pb-increasing+ +nvn-sub-3d+ (mxr :3d set-window-origin) 1))
            (put (if (= origin +nvn-origin-upper-left+)
                     (mxw :3d set-window-origin (mode upper-left))
                     (mxw :3d set-window-origin (mode lower-left))))
            (put (pb-header +pb-increasing+ +nvn-sub-3d+ (mxr :3d set-viewport-z-clip) 1))
            (put (if (= dmode +nvn-depth-zero+)
                     (mxv :3d set-viewport-z-clip range zero-to-positive-w)
                     (mxv :3d set-viewport-z-clip range negative-w-to-positive-w)))
            ;; the driver's constant banks 0 and 2 of each graphics stage (bank.lisp)
            (setq i (nvn-banks-bind-words gva i)))
          (nvn-banks-start)
          (nvn-queue-submit-inline q i)
          (maxwell-run *nvn-now*)
          1))))

(defun nvn-queue-finalize (q)
  (declare (type (unsigned-byte 64) q))
  (when (= (nr32 (+ q +q-magic+)) +nvn-magic-que+)
    (maxwell-channel-close (nr32 (+ q +q-channel+)))
    (nw32 (+ q +q-magic+) 0))
  nil)

(defun nvn-collect-handle (handle count)
  "walk control stream at HANDLE (following CALL records), appending GPFIFO entries to *NVN-GPFIFO* -> new count"
  (declare (type (unsigned-byte 64) handle) (type (unsigned-byte 32) count))
  (let ((sp 0) (cur handle) (n count))
    (declare (type (unsigned-byte 32) sp n) (type (unsigned-byte 64) cur))
    (loop
      (when (= cur 0)
        (if (= sp 0)
            (return)
            (progn (setq sp (- sp 1) cur (aref *nvn-call-stack* sp)))))
      (let ((tag (nr32 cur)))
        (declare (type (unsigned-byte 32) tag))
        (cond ((= tag +nvn-ctl-end+)
               (setq cur 0))
              ((= tag +nvn-ctl-seg+)
               (let ((nw (nr32 (+ cur 4)))
                     (gva (nr64 (+ cur 8))))
                 (declare (type (unsigned-byte 32) nw) (type (unsigned-byte 64) gva))
                 (if (< n +nvn-gpfifo-max+)
                     (progn (setf (aref *nvn-gpfifo* n) (logior gva (ash nw 42)))
                            (setq n (+ n 1)))
                     (when (nvn-refuse 7)
                       (say 0 "nvn: submission exceeded " (udec +nvn-gpfifo-max+) " GPFIFO entries: excess dropped")))
                 (setq cur (+ cur 16))))
              ((= tag +nvn-ctl-call+)
               (let ((target (nr64 (+ cur 8))))
                 (declare (type (unsigned-byte 64) target))
                 (if (< sp +nvn-call-stack-max+)
                     (progn (setf (aref *nvn-call-stack* sp) (+ cur 16))
                            (setq sp (+ sp 1) cur target))
                     (progn (when (nvn-refuse 8)
                              (say 0 "nvn: CallCommands nesting exceeded " (udec +nvn-call-stack-max+) ": call skipped"))
                            (setq cur (+ cur 16))))))
              ((= tag +nvn-ctl-jump+)
               (setq cur (nr64 (+ cur 8))))
              (t
               (when (nvn-refuse 9)
                 (say 0 "nvn: unknown control record tag " (udec tag) " (expected 0, 1, 2 or 3): ending stream"))
               (setq cur 0)))))
    n))

(defun nvn-queue-submit-commands (q num-commands handles)
  "submit NUM-COMMANDS NVNcommandHandles from guest array HANDLES to queue Q's Maxwell channel"
  (declare (type (unsigned-byte 64) q handles) (type (unsigned-byte 32) num-commands))
  (let ((ch (nr32 (+ q +q-channel+)))
        (n 0))
    (declare (type (unsigned-byte 32) ch n))
    (dotimes (i num-commands)
      (let ((h (nr64 (+ handles (* 8 i)))))
        (declare (type (unsigned-byte 64) h))
        (when (/= h 0)
          (setq n (nvn-collect-handle h n)))))
    (when (> n 0)
      (when (= (maxwell-submit-begin ch n 0 +no-syncpt+ 0) 1)
        (dotimes (i n) (maxwell-submit-entry (aref *nvn-gpfifo* i)))
        (nw64 (+ q +q-submits+) (+ (nr64 (+ q +q-submits+)) 1))
        (setq *nvn-submits* (+ *nvn-submits* 1)))))
  nil)

(defun nvn-queue-flush (q)
  (declare (type (unsigned-byte 64) q) (ignore q))
  (maxwell-run *nvn-now*)
  nil)

(defun nvn-queue-finish (q)
  (declare (type (unsigned-byte 64) q) (ignore q))
  (maxwell-run *nvn-now*)
  (mx-flush-targets)
  nil)

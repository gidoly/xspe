;;;; emit.lisp - Maxwell pushbuffer word emission and control stream recording for NVNcommandBuffer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; Each NVN recording call writes Maxwell pushbuffer command headers and data
;;;; words (src/isa/maxwell/host.lisp) into the command buffer's current command
;;;; memory segment in GPU address space (via mx-write32). The control memory
;;;; holds a compact stream of 16-byte segment/call records ended by an 8-byte
;;;; terminator:
;;;;
;;;;   tag 1 (segment): [1, nwords, gpu_va_lo, gpu_va_hi]
;;;;   tag 2 (call):    [2, 0, target_handle_lo, target_handle_hi]
;;;;   tag 0 (end):     [0, 0]
;;;;
;;;; nvnQueueSubmitCommands walks the control stream and submits each segment
;;;; as a GPFIFO entry to isa.maxwell's puller (maxwell-submit-begin/entry).

(in-package :sys.nx.nvn)

(defconstant +nvn-ctl-end+ 0)
(defconstant +nvn-ctl-seg+ 1)
(defconstant +nvn-ctl-call+ 2)

(defun nvn-emit-word (cb w)
  "write one 32-bit pushbuffer word W into command buffer CB's command memory"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) w))
  (let ((cur (nr64 (+ cb +cb-cmd-gpu-cur+)))
        (end (nr64 (+ cb +cb-cmd-gpu-end+))))
    (declare (type (unsigned-byte 64) cur end))
    (if (> (+ cur 4) end)
        (when (nvn-refuse 1)
          (say 0 "nvn: command buffer out of command memory: need 4 bytes, "
               (udec (if (>= end cur) (- end cur) 0)) " bytes free"))
        (progn
          (mx-write32 cur w)
          (nw64 (+ cb +cb-cmd-gpu-cur+) (+ cur 4))
          (nw32 (+ cb +cb-seg-words+) (+ (nr32 (+ cb +cb-seg-words+)) 1))
          (setq *nvn-words-written* (+ *nvn-words-written* 1)))))
  nil)

(defun nvn-emit-inc (cb sub method count)
  "emit an increasing pushbuffer header on subchannel SUB for COUNT words starting at METHOD"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) sub method count))
  (nvn-emit-word cb (pb-header +pb-increasing+ sub method count)))

(defun nvn-emit-noninc (cb sub method count)
  "emit a non-increasing pushbuffer header on subchannel SUB for COUNT words to METHOD"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) sub method count))
  (nvn-emit-word cb (pb-header +pb-non-increasing+ sub method count)))

(defun nvn-emit-imm (cb sub method val)
  "emit an inline pushbuffer header on subchannel SUB writing 13-bit VAL to METHOD"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) sub method val))
  (nvn-emit-word cb (pb-header +pb-inline+ sub method val)))

(defun nvn-emit-1 (cb sub method val)
  "emit a 1-word increasing method call on subchannel SUB"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) sub method val))
  (nvn-emit-inc cb sub method 1)
  (nvn-emit-word cb val))

(defun nvn-emit-2 (cb sub method v0 v1)
  "emit a 2-word increasing method call on subchannel SUB"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) sub method v0 v1))
  (nvn-emit-inc cb sub method 2)
  (nvn-emit-word cb v0)
  (nvn-emit-word cb v1))

(defun nvn-emit-addr (cb sub method-hi addr)
  "emit a 40-bit GPU address (high 8 bits at METHOD-HI, low 32 bits at METHOD-HI + 1)"
  (declare (type (unsigned-byte 64) cb addr) (type (unsigned-byte 32) sub method-hi))
  (nvn-emit-2 cb sub method-hi (ldb (byte 8 32) addr) (ldb (byte 32 0) addr)))

(defun nvn-emit-puller-1 (cb method val)
  "emit a 1-word puller method call (subchannel 0)"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) method val))
  (nvn-emit-1 cb +nvn-sub-3d+ method val))

;;; ---- control stream helpers --------------------------------------------------------------------------------

(defun nvn-ctl-write (cb tag arg val64)
  "append a 16-byte control record (TAG, ARG, VAL64) to CB's control memory"
  (declare (type (unsigned-byte 64) cb val64) (type (unsigned-byte 32) tag arg))
  (let ((cur (nr64 (+ cb +cb-ctl-cur+)))
        (end (nr64 (+ cb +cb-ctl-end+))))
    (declare (type (unsigned-byte 64) cur end))
    (if (> (+ cur 16) end)
        (when (nvn-refuse 2)
          (say 0 "nvn: command buffer out of control memory: need 16 bytes, "
               (udec (if (>= end cur) (- end cur) 0)) " bytes free"))
        (progn
          (nw32 cur tag)
          (nw32 (+ cur 4) arg)
          (nw64 (+ cur 8) val64)
          (nw64 (+ cb +cb-ctl-cur+) (+ cur 16)))))
  nil)

(defun nvn-ctl-flush-seg (cb)
  "if the current command memory segment has words, emit a segment record and advance segment start"
  (declare (type (unsigned-byte 64) cb))
  (let ((n (nr32 (+ cb +cb-seg-words+))))
    (declare (type (unsigned-byte 32) n))
    (when (> n 0)
      (nvn-ctl-write cb +nvn-ctl-seg+ n (nr64 (+ cb +cb-seg-gpu+)))
      (nw64 (+ cb +cb-seg-gpu+) (nr64 (+ cb +cb-cmd-gpu-cur+)))
      (nw32 (+ cb +cb-seg-words+) 0)))
  nil)

(defun nvn-ctl-end (cb)
  "append an 8-byte end terminator to CB's control memory"
  (declare (type (unsigned-byte 64) cb))
  (let ((cur (nr64 (+ cb +cb-ctl-cur+)))
        (end (nr64 (+ cb +cb-ctl-end+))))
    (declare (type (unsigned-byte 64) cur end))
    (if (> (+ cur 8) end)
        (when (nvn-refuse 2)
          (say 0 "nvn: command buffer out of control memory for end mark: need 8 bytes, "
               (udec (if (>= end cur) (- end cur) 0)) " bytes free"))
        (progn
          (nw32 cur +nvn-ctl-end+)
          (nw32 (+ cur 4) 0)
          (nw64 (+ cb +cb-ctl-cur+) (+ cur 8)))))
  nil)

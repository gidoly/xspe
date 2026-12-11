;;;; stpl.lisp - stpl:u: streamplay work-buffer sizes and HID shared memory.

;;;; SPDX-License-Identifier: GPL-3.0-or-later

;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX])

;;;; GetRequiredMemorySize (3 * 0x1000 per guest) and 0x40000 read-only HID shared memory handle.


(in-package :sys.horizon.service)


(defconstant +stpl-work-buffer-size+ #x1000)

(defconstant +stpl-hid-shm-size+ #x40000)

(declaim (type (unsigned-byte 32) *stpl-shm*))

(defparameter *stpl-shm* shm-max)

;; streamplay's part of SERVICES-RESET (hooks.lisp)
(defun stpl-reset ()
  "reset streamplay's shared memory slot to none"
  (setq *stpl-shm* shm-max)
  nil)

(defipc-command "nn::streamplay::IUserService" 0 "OpenUserShim"
  :args ((version u32))
  :out-objects ((shim "nn::streamplay::IUserShimScopedObject"))
  (misc-give shim "nn::streamplay::IUserShimScopedObject"))

(defipc-command "nn::streamplay::IUserShimScopedObject" 1 "GetRequiredMemorySize"
  :args ((type u8) (mode u8) (guests i32))
  :outs ((size u32))
  (setq size (wrap 32 (* guests 3 +stpl-work-buffer-size+)))
  rc-ok)

(defipc-command "nn::streamplay::IUserShimScopedObject" 9 "GetWorkBufferSizes"
  :args ((type u8) (mode u8))
  :outs ((common u64) (first u64) (second u64) (third u64))
  (setq common 0
        first +stpl-work-buffer-size+
        second +stpl-work-buffer-size+
        third +stpl-work-buffer-size+)
  rc-ok)

(defipc-command "nn::streamplay::IUserShimScopedObject" 300 "GetHidSharedMemory"
  :outs ((config "nn::streamplay::HidSharedMemoryConfig"))
  :out-handles ((memory copy))
  (let ((r (misc-shm memory *stpl-shm* +stpl-hid-shm-size+)))
    (declare (type (unsigned-byte 32) r))
    (when (= r rc-ok)
      (out-put config 8 +stpl-hid-shm-size+)
      (out-put (+ config 8) 8 0))
    r))

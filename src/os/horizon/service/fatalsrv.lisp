;;;; fatalsrv.lisp - Horizon fatalsrv IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX])
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for fatalsrv promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 32) *fatalsrv-ev*)
)

(defparameter *fatalsrv-ev* event-max)

(defun fatalsrv-reset ()
  "reset fatalsrv HLE state at boot (services-reset, hooks.lisp)"
  (setq *fatalsrv-ev* event-max)
  nil)

(defmacro fatalsrv-give-event (out-handle slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles (progn (setq ,out-handle ,h) rc-ok)))))))

(defun fatal-log (result policy)
  "format and log a Horizon fatal result as 2000+module-desc"
  (declare (type (unsigned-byte 32) result policy))
  (ipc-say 0 "fatal: error " (udec (+ 2000 (logand result #x1FF))) "-"
           (udec (logand (ash result -9) #x1FFF))
           " (result 0x" (hex result 8) ", policy " (udec policy) ")")
  nil)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::fatalsrv::IPrivateService" 0 "GetFatalEvent"
  :out-handles ((out-handle0 copy))
  (fatalsrv-give-event out-handle0 *fatalsrv-ev*))

(defipc-command "nn::fatalsrv::IPrivateService" 10 "GetFatalContext"
  :buffers ((buf0 #x16))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 8 0) (out-put (+ out-raw 8) 8 0) rc-ok)

(defipc-command "nn::fatalsrv::IService" 3 "Cmd3"
  :args ((in-raw (bytes #x38 8)))
  rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::fatalsrv::IService" 0 "ThrowFatal"
  :args ((result u32) (pid pid))
  (fatal-log result 0)
  rc-ok)

(defipc-command "nn::fatalsrv::IService" 1 "ThrowFatalWithPolicy"
  :args ((result u32) (policy u32) (pid pid))
  (fatal-log result policy)
  rc-ok)

(defipc-command "nn::fatalsrv::IService" 2 "ThrowFatalWithCpuContext"
  :args ((result u32) (policy u32) (pid pid))
  :buffers ((context #x15 (bytes #x248)))
  (fatal-log result policy)
  (when (and (/= context 0) (>= context-size #x108))
    (ipc-say 0 "fatal: fp=0x" (hex (wr64 (+ context #xE8)) 16)
             " lr=0x" (hex (wr64 (+ context #xF0)) 16)
             " sp=0x" (hex (wr64 (+ context #xF8)) 16)
             " pc=0x" (hex (wr64 (+ context #x100)) 16)))
  rc-ok)

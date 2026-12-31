;;;; chat.lisp - Horizon chat IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX])
;;;; UNVERIFIED: Persistent event handles for Switch 2 chat / web-chat shims.

(in-package :os.horizon.service)

(declaim (type (unsigned-byte 32) *chat-ev* *chat-web-ev*))
(defparameter *chat-ev* event-max)
(defparameter *chat-web-ev* event-max)

(defun chat-reset ()
  "reset chat HLE event slots at boot (services-reset, hooks.lisp)"
  (setq *chat-ev* event-max *chat-web-ev* event-max)
  nil)

(defipc-command "nn::chat::IWebUserShimScopedObject" 1 "Cmd1"
  :buffers ((buf0 #x32))
  :outs ((out-raw (bytes #x43 1)))
  (dotimes (i #x43) (out-put (+ out-raw i) 1 0)) rc-ok)

(defipc-command "nn::chat::IWebUserShimScopedObject" 2 "Cmd2"
  :out-handles ((out-handle0 copy))
  (svc-give-event *chat-web-ev* out-handle0))

(defipc-command "nn::chat::IWebUserShimScopedObject" 3 "Cmd3"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 0) rc-ok)

(defipc-command "nn::chat::IWebUserService" 1 "Cmd1"
  rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::chat::IUserService" 0 "OpenUserShim"
  :out-objects ((shim "nn::chat::IUserShimScopedObject"))
  (misc-give shim "nn::chat::IUserShimScopedObject"))

(defipc-command "nn::chat::IUserShimScopedObject" 1 "GetChattingEvent"
  :out-handles ((event copy))
  (svc-give-event *chat-ev* event))

;; UNVERIFIED: Switch 2 MLE stub
(defipc-command "nn::chat::IUserService" 3 "OpenVirtualCameraShimScopedObject"
  :args ((pid pid))
  rc-ok)

;; UNVERIFIED: Switch 2 MLE stub
(defipc-command "nn::chat::IUserShimScopedObject" 2 "AttachToRoomInfoChangedEvent"
  rc-ok)

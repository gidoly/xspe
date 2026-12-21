;;;; jitsrv.lisp - Horizon jitsrv IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Stateful JIT environment code range and plugin tracking for jit:u.

(in-package :os.horizon.service)

(defconstant +jit-code-base+ #x7100000000)
(defconstant +jit-code-default-size+ #x100000)

(declaim (type (unsigned-byte 64) *jit-code-addr* *jit-code-size*)
         (type (unsigned-byte 8) *jit-loaded*))

(defparameter *jit-code-addr* 0)
(defparameter *jit-code-size* 0)
(defparameter *jit-loaded* 0)

(defun jitsrv-reset ()
  "reset jitsrv HLE state at boot (services-reset, hooks.lisp)"
  (setq *jit-code-addr* 0 *jit-code-size* 0 *jit-loaded* 0)
  nil)

(defipc-command "nn::jitsrv::IJitService" 0 "CreateJitEnvironment"
  :args ((in-raw (bytes #x10 8)))
  :handles ((handle0 copy) (handle1 copy) (handle2 copy))
  :out-objects ((out-obj0 "nn::jitsrv::IJitEnvironment"))
  (let ((req-sz (wr64 (+ in-raw 8))))
    (declare (type (unsigned-byte 64) req-sz))
    (setq *jit-code-addr* +jit-code-base+
          *jit-code-size* (if (> req-sz 0) (logand (+ req-sz #xFFF) (lognot #xFFF)) +jit-code-default-size+)
          *jit-loaded* 0))
  (sysmisc-give out-obj0 "nn::jitsrv::IJitEnvironment"))

(defipc-command "nn::jitsrv::IJitEnvironment" 0 "GenerateCode"
  :args ((in-raw (bytes #x50 8)))
  :buffers ((buf0 #x5) (buf1 #x6))
  :outs ((out-raw (bytes #x28 8)))
  (dotimes (i 5) (out-put (+ out-raw (* 8 i)) 8 0)) rc-ok)

(defipc-command "nn::jitsrv::IJitEnvironment" 1 "Control"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::jitsrv::IJitEnvironment" 1000 "LoadPlugin"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :handles ((handle0 copy))
  (setq *jit-loaded* 1)
  rc-ok)

(defipc-command "nn::jitsrv::IJitEnvironment" 1001 "GetCodeAddress"
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 8 (if (/= *jit-code-addr* 0) *jit-code-addr* +jit-code-base+))
  (out-put (+ out-raw 8) 8 (if (/= *jit-code-size* 0) *jit-code-size* +jit-code-default-size+))
  rc-ok)

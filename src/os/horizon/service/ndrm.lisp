;;;; ndrm.lisp - Horizon ndrm IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for ndrm promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 32) *ndrm-la-cmd37-ev* *ndrm-la-cmd45-ev* *ndrm-lu-cmd1000-ev*))

(defparameter *ndrm-la-cmd37-ev* event-max)
(defparameter *ndrm-la-cmd45-ev* event-max)
(defparameter *ndrm-lu-cmd1000-ev* event-max)

(defun ndrm-reset ()
  "reset ndrm HLE state at boot (services-reset, hooks.lisp)"
  (setq *ndrm-la-cmd37-ev* event-max *ndrm-la-cmd45-ev* event-max *ndrm-lu-cmd1000-ev* event-max)
  nil)

(defmacro ndrm-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defipc-interface "nn::ndrm::low::detail::INdrmLowAdminInterface" :prefix "si-ndrm-indrmlowad" :services ("ndrm:la") :fallback "stub_ok")
(defipc-interface "nn::ndrm::low::detail::INdrmLowUserInterface" :prefix "si-ndrm-indrmlowus" :services ("ndrm:lu") :fallback "stub_ok")

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 1 "Cmd1"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 2 "Cmd2"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 3 "Cmd3"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 4 "Cmd4"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 5 "Cmd5"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 6 "Cmd6"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 7 "Cmd7"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 8 "Cmd8"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 9 "Cmd9"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 10 "Cmd10"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 11 "Cmd11"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 12 "Cmd12"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 13 "Cmd13"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 14 "Cmd14"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 15 "Cmd15"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 16 "Cmd16"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 17 "Cmd17"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 18 "Cmd18"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 19 "Cmd19"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 20 "Cmd20"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 21 "Cmd21"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 22 "Cmd22"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 23 "Cmd23"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 24 "Cmd24"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 25 "Cmd25"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 26 "Cmd26"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 27 "Cmd27"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 28 "Cmd28"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 29 "Cmd29"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 30 "Cmd30"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 31 "Cmd31"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 32 "Cmd32"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 33 "Cmd33"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 34 "Cmd34"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 35 "Cmd35"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 36 "Cmd36"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 37 "Cmd37"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (ndrm-give-event *ndrm-la-cmd37-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 38 "Cmd38"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 39 "Cmd39"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 40 "Cmd40"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 42 "Cmd42"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 43 "Cmd43"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 44 "Cmd44"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 45 "Cmd45"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (ndrm-give-event *ndrm-la-cmd45-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 46 "Cmd46"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 47 "Cmd47"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 48 "Cmd48"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 49 "Cmd49"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 50 "Cmd50"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 51 "Cmd51"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 8000 "Cmd8000"
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 8001 "Cmd8001"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 8002 "Cmd8002"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowUserInterface" 1 "Cmd1"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowUserInterface" 2 "Cmd2"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowUserInterface" 3 "Cmd3"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowUserInterface" 1000 "Cmd1000"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (ndrm-give-event *ndrm-lu-cmd1000-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::ndrm::low::detail::INdrmLowUserInterface" 8000 "Cmd8000"
  rc-ok)

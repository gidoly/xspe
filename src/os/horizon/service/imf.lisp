;;;; imf.lisp - Horizon imf IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Stateful 256-byte composition text buffer and selection tracking for imf.

(in-package :os.horizon.service)

(defconstant +imf-buf-max+ 256)
(declaim (type (simple-array (unsigned-byte 8) (256)) *imf-buf*)
         (type (unsigned-byte 32) *imf-len* *imf-sel-start* *imf-sel-end* *imf-user-words* *imf-add-dict*))
(defparameter *imf-buf* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *imf-len* 0)
(defparameter *imf-sel-start* 0)
(defparameter *imf-sel-end* 0)
(defparameter *imf-user-words* 0)
(defparameter *imf-add-dict* 0)

(defun imf-reset ()
  "reset imf HLE composition state at boot (services-reset, hooks.lisp)"
  (setq *imf-len* 0 *imf-sel-start* 0 *imf-sel-end* 0 *imf-user-words* 0 *imf-add-dict* 0)
  (dotimes (i +imf-buf-max+) (setf (aref *imf-buf* i) 0))
  nil)

(defipc-command "nn::imf::IClientService" 0 "CreateSession"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::imf::ISession"))
  :unsorted t
  (sysmisc-give out-obj0 "nn::imf::ISession"))

(defipc-command "nn::imf::ISession" 0 "ReadMessage"
  :outs ((out-raw (bytes #x38 8)))
  (sysg-zero-out out-raw 56)
  rc-ok)

(defipc-command "nn::imf::ISession" 4 "SetSelection"
  :args ((in-raw (bytes #x8 8)))
  (setq *imf-sel-start* (wr32 in-raw) *imf-sel-end* (wr32 (+ in-raw 4)))
  rc-ok)

(defipc-command "nn::imf::ISession" 8 "ReadText"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size)
  (let ((n (if (= buf0 0) 0 (min *imf-len* (wrap 32 (min buf0-size +imf-buf-max+))))))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i n) (ww8 (+ buf0 i) (aref *imf-buf* i)))
    (out-put out-raw 4 n))
  rc-ok)

(defipc-command "nn::imf::ISession" 9 "WriteText"
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (let ((n (if (= buf0 0) 0 (wrap 32 (min buf0-size +imf-buf-max+)))))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i n) (setf (aref *imf-buf* i) (wr8 (+ buf0 i))))
    (setq *imf-len* n)
    (out-put out-raw 4 n))
  rc-ok)

(defipc-command "nn::imf::ISession" 10 "Cmd10"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::imf::ISession" 11 "TerminateComposition"
  (setq *imf-len* 0 *imf-sel-start* 0 *imf-sel-end* 0)
  rc-ok)

(defipc-command "nn::imf::ISession" 20 "EnableUserWords"
  :args ((in-raw (bytes #x4 4)))
  (setq *imf-user-words* 1)
  rc-ok)

(defipc-command "nn::imf::ISession" 21 "DisableUserWords"
  (setq *imf-user-words* 0)
  rc-ok)

(defipc-command "nn::imf::ISession" 22 "SetUserWords"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::imf::ISession" 24 "EnableAdditionalDictionaries"
  :args ((in-raw (bytes #x4 4)))
  (setq *imf-add-dict* 1)
  rc-ok)

(defipc-command "nn::imf::ISession" 25 "DisableAdditionalDictionaries"
  (setq *imf-add-dict* 0)
  rc-ok)

(defipc-command "nn::imf::ISession" 26 "SetAdditionalDictionaries"
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::imf::ISession" 27 "Cmd27"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::imf::ISession" 44 "PassHidStateSet"
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size)
  rc-ok)

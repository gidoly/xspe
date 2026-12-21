;;;; avm.lisp - Horizon avm IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Stateful application version list and required-version tracking for avm.

(in-package :os.horizon.service)

(defconstant +avm-max+ 16)
(declaim (type (simple-array (unsigned-byte 64) (16)) *avm-tid*)
         (type (simple-array (unsigned-byte 32) (16)) *avm-ver*)
         (type (unsigned-byte 32) *avm-n*)
         (type (unsigned-byte 64) *avm-ts*))
(defparameter *avm-tid* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *avm-ver* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *avm-n* 0)
(defparameter *avm-ts* 0)

(defun avm-reset ()
  "reset avm HLE version table at boot (services-reset, hooks.lisp)"
  (setq *avm-n* 0 *avm-ts* 0)
  (dotimes (i +avm-max+) (setf (aref *avm-tid* i) 0 (aref *avm-ver* i) 0))
  nil)

(defun avm-get-ver (tid)
  (declare (type (unsigned-byte 64) tid))
  (dotimes (i *avm-n* 0)
    (when (= (aref *avm-tid* i) tid) (return (aref *avm-ver* i)))))

(defun avm-set-ver (tid ver upgrade-only)
  (declare (type (unsigned-byte 64) tid) (type (unsigned-byte 32) ver upgrade-only))
  (dotimes (i *avm-n*)
    (when (= (aref *avm-tid* i) tid)
      (when (or (= upgrade-only 0) (> ver (aref *avm-ver* i)))
        (setf (aref *avm-ver* i) ver))
      (return-from avm-set-ver nil)))
  (when (and (/= tid 0) (< *avm-n* +avm-max+))
    (setf (aref *avm-tid* *avm-n*) tid (aref *avm-ver* *avm-n*) ver)
    (setq *avm-n* (+ *avm-n* 1)))
  nil)

(defipc-command "nn::avm::srv::IAvmService" 100 "GetHighestAvailableVersion"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (avm-get-ver (wr64 in-raw)))
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 101 "GetHighestRequiredVersion"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (avm-get-ver (wr64 in-raw)))
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 102 "GetVersionListEntry"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (let* ((tid (wr64 in-raw))
         (ver (avm-get-ver tid)))
    (declare (type (unsigned-byte 64) tid) (type (unsigned-byte 32) ver))
    (out-put out-raw 8 tid)
    (out-put (+ out-raw 8) 4 ver)
    (out-put (+ out-raw 12) 4 0))
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 103 "GetVersionListImporter"
  :out-objects ((out-obj0 "nn::avm::srv::IVersionListImporter"))
  (sysmisc-give out-obj0 "nn::avm::srv::IVersionListImporter"))

(defipc-command "nn::avm::srv::IAvmService" 200 "GetLaunchRequiredVersion"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (avm-get-ver (wr64 in-raw)))
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 202 "UpgradeLaunchRequiredVersion"
  :args ((in-raw (bytes #x10 8)))
  (avm-set-ver (wr64 in-raw) (wr32 (+ in-raw 8)) 1)
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 203 "Cmd203"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysg-zero-out out-raw 8)
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 1000 "PushLaunchVersion"
  :args ((in-raw (bytes #x10 8)))
  (avm-set-ver (wr64 in-raw) (wr32 (+ in-raw 8)) 0)
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 1001 "ListVersionList"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size)
  (let ((n (if (= buf0 0) 0 (min *avm-n* (wrap 32 (ash (min buf0-size #xFFFFFFFF) -4))))))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i n)
      (ww64 (+ buf0 (* 16 i)) (aref *avm-tid* i))
      (ww32 (+ buf0 (* 16 i) 8) (aref *avm-ver* i)))
    (out-put out-raw 4 n))
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 1002 "ListRequiredVersion"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size)
  (let ((n (if (= buf0 0) 0 (min *avm-n* (wrap 32 (ash (min buf0-size #xFFFFFFFF) -4))))))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i n)
      (ww64 (+ buf0 (* 16 i)) (aref *avm-tid* i))
      (ww32 (+ buf0 (* 16 i) 8) (aref *avm-ver* i)))
    (out-put out-raw 4 n))
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 1003 "Cmd1003"
  rc-ok)

(defipc-command "nn::avm::srv::IVersionListImporter" 0 "SetTimestamp"
  :args ((in-raw (bytes #x8 8)))
  (setq *avm-ts* (wr64 in-raw))
  rc-ok)

(defipc-command "nn::avm::srv::IVersionListImporter" 1 "PushEntries"
  :buffers ((buf0 #x5))
  (when (/= buf0 0)
    (let ((n (min +avm-max+ (wrap 32 (ash (min buf0-size #xFFFFFFFF) -4)))))
      (declare (type (unsigned-byte 32) n))
      (dotimes (i n)
        (avm-set-ver (wr64 (+ buf0 (* 16 i))) (wr32 (+ buf0 (* 16 i) 8)) 0))))
  rc-ok)

(defipc-command "nn::avm::srv::IVersionListImporter" 2 "Flush"
  rc-ok)

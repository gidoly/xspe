;;;; news.lisp - Horizon news IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Stateful subscription status tracking for news.

(in-package :os.horizon.service)

(defconstant +news-sub-max+ 16)
(declaim (type (simple-array (unsigned-byte 64) (16)) *news-sub-hash*)
         (type (simple-array (unsigned-byte 32) (16)) *news-sub-stat*)
         (type (unsigned-byte 32) *news-sub-n*))
(defparameter *news-sub-hash* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *news-sub-stat* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *news-sub-n* 0)

(defun news-reset ()
  "reset news HLE state at boot (services-reset, hooks.lisp)"
  (setq *news-sub-n* 0)
  (dotimes (i +news-sub-max+)
    (setf (aref *news-sub-hash* i) 0 (aref *news-sub-stat* i) 0))
  nil)

(defun news-hash-buf (buf size)
  (declare (type (unsigned-byte 64) buf size))
  (let ((h #xCBF29CE484222325)
        (n (if (= buf 0) 0 (min size 64))))
    (declare (type (unsigned-byte 64) h n))
    (dotimes (i n)
      (let ((b (wr8 (+ buf i))))
        (declare (type (unsigned-byte 8) b))
        (when (= b 0) (return))
        (setq h (logand (* (logxor h b) #x100000001B3) #xFFFFFFFFFFFFFFFF))))
    h))

(defun news-sub-get (h)
  (declare (type (unsigned-byte 64) h))
  (dotimes (i *news-sub-n* 0)
    (when (= (aref *news-sub-hash* i) h) (return (aref *news-sub-stat* i)))))

(defun news-sub-set (h stat)
  (declare (type (unsigned-byte 64) h) (type (unsigned-byte 32) stat))
  (dotimes (i *news-sub-n*)
    (when (= (aref *news-sub-hash* i) h)
      (setf (aref *news-sub-stat* i) stat)
      (return-from news-sub-set nil)))
  (when (< *news-sub-n* +news-sub-max+)
    (setf (aref *news-sub-hash* *news-sub-n*) h
          (aref *news-sub-stat* *news-sub-n*) stat)
    (setq *news-sub-n* (+ *news-sub-n* 1)))
  nil)

(defipc-command "nn::news::detail::ipc::INewsService" 10100 "PostLocalNews"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 20100 "SetPassphrase"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30100 "GetSubscriptionStatus"
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (news-sub-get (news-hash-buf buf0 buf0-size))) rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30101 "GetTopicList"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 4 *news-sub-n*) rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30200 "IsSystemUpdateRequired"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30300 "RequestImmediateReception"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 40100 "SetSubscriptionStatus"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  (news-sub-set (news-hash-buf buf0 buf0-size) (wr32 in-raw))
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 40101 "RequestAutoSubscription"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 40200 "ClearStorage"
  (news-reset) rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 40201 "ClearSubscriptionStatusAll"
  (news-reset) rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 90100 "GetNewsDatabaseDump"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 8 0) rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30110 "Cmd30110"
  :outs ((out-raw (bytes #x10 8)))
  (sysg-zero-out out-raw 16)
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30201 "CMd30201"
  :args ((in-raw (bytes #x2 2)))
  :outs ((out-raw (bytes #x1 1)))
  (sysg-zero-out out-raw 1)
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30210 "Cmd30210"
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30400 "DecodeArchiveFile"
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30500 "Cmd30500"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::news::detail::ipc::INewsService" 30900 "Cmd30900"
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30901 "Cmd30901"
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30902 "Cmd30902"
  rc-ok)

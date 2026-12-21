;;;; lp2p.lisp - Horizon lp2p IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Stateful local P2P group/advertise/role/event HLE for lp2p.

(in-package :os.horizon.service)

(defconstant +lp2p-group-max+ 512)
(defconstant +lp2p-adv-max+ 384)
(defconstant +lp2p-accept-max+ 8)

(declaim
  (type (unsigned-byte 8) *lp2p-init* *lp2p-role*)
  (type (unsigned-byte 32) *lp2p-group-len* *lp2p-adv-len* *lp2p-accept-n* *lp2p-state-ev* *lp2p-join-ev*)
  (type (simple-array (unsigned-byte 8) (512)) *lp2p-group-info*)
  (type (simple-array (unsigned-byte 8) (384)) *lp2p-adv-data*)
  (type (simple-array (unsigned-byte 64) (8)) *lp2p-accept-ids*))

(defparameter *lp2p-init* 0)
(defparameter *lp2p-role* 0)
(defparameter *lp2p-group-len* 0)
(defparameter *lp2p-adv-len* 0)
(defparameter *lp2p-accept-n* 0)
(defparameter *lp2p-state-ev* event-max)
(defparameter *lp2p-join-ev* event-max)
(defparameter *lp2p-group-info* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *lp2p-adv-data* (make-array 384 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *lp2p-accept-ids* (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))

(defun lp2p-reset ()
  "reset lp2p HLE state at boot (services-reset, hooks.lisp)"
  (setq *lp2p-init* 0 *lp2p-role* 0 *lp2p-group-len* 0 *lp2p-adv-len* 0 *lp2p-accept-n* 0
        *lp2p-state-ev* event-max *lp2p-join-ev* event-max)
  (dotimes (i +lp2p-group-max+) (setf (aref *lp2p-group-info* i) 0))
  (dotimes (i +lp2p-adv-max+) (setf (aref *lp2p-adv-data* i) 0))
  (dotimes (i +lp2p-accept-max+) (setf (aref *lp2p-accept-ids* i) 0))
  nil)

(defun lp2p-copy-to-buf (arr len buf buf-size)
  (declare (type (simple-array (unsigned-byte 8) (*)) arr)
           (type (unsigned-byte 32) len)
           (type (unsigned-byte 64) buf buf-size))
  (sysmisc-zero-buf buf buf-size)
  (let ((n (if (= buf 0) 0 (min len (wrap 32 (min buf-size #xFFFFFFFF))))))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i n) (ww8 (+ buf i) (aref arr i)))
    n))

(defipc-interface "nn::lp2p::detail::ISfService" :prefix "si-lp2p-isfservice" :fallback "stub_ok")
(defipc-interface "nn::lp2p::detail::ISfServiceCreator" :prefix "si-lp2p-isfservice-2" :fallback "stub_ok")
(defipc-interface "nn::lp2p::detail::ISfServiceMonitor" :prefix "si-lp2p-isfservice-3" :fallback "stub_ok")
(defipc-interface "nn::lp2p::monitor::detail::ISfMonitorService" :prefix "si-lp2p-isfmonitor" :fallback "stub_ok")
(defipc-interface "nn::lp2p::monitor::detail::ISfMonitorServiceCreator" :prefix "si-lp2p-isfmonitor-2" :services ("lp2p:m") :fallback "stub_ok")

(defipc-command "nn::lp2p::detail::ISfService" 0 "Initialize_4"
  (setq *lp2p-init* 1) rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 512 "Scan_2"
  :buffers ((buf0 #x19 u8 769) (buf1 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 768 "CreateGroup"
  :buffers ((buf0 #x31))
  (let ((n (if (= buf0 0) 0 (min +lp2p-group-max+ (wrap 32 (min buf0-size #xFFFFFFFF))))))
    (declare (type (unsigned-byte 32) n))
    (setq *lp2p-role* 1 *lp2p-group-len* n)
    (dotimes (i n) (setf (aref *lp2p-group-info* i) (wr8 (+ buf0 i))))
    (when (< *lp2p-state-ev* event-max) (event-signal *lp2p-state-ev*)))
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 776 "DestroyGroup"
  (setq *lp2p-role* 0 *lp2p-group-len* 0 *lp2p-adv-len* 0)
  (when (< *lp2p-state-ev* event-max) (event-signal *lp2p-state-ev*))
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 784 "SetAdvertiseData"
  :buffers ((buf0 #x21))
  (let ((n (if (= buf0 0) 0 (min +lp2p-adv-max+ (wrap 32 (min buf0-size #xFFFFFFFF))))))
    (declare (type (unsigned-byte 32) n))
    (setq *lp2p-adv-len* n)
    (dotimes (i n) (setf (aref *lp2p-adv-data* i) (wr8 (+ buf0 i)))))
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 1536 "SendToOtherGroup"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 1544 "RecvFromOtherGroup"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x14 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 20) rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 1552 "AddAcceptableGroupId"
  :args ((in-raw (bytes #x6 2)))
  (when (< *lp2p-accept-n* +lp2p-accept-max+)
    (let ((gid (logior (wr32 in-raw) (ash (wr16 (+ in-raw 4)) 32))))
      (declare (type (unsigned-byte 64) gid))
      (setf (aref *lp2p-accept-ids* *lp2p-accept-n*) gid)
      (setq *lp2p-accept-n* (+ *lp2p-accept-n* 1))))
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 1560 "ClearAcceptableGroupId"
  (setq *lp2p-accept-n* 0)
  (dotimes (i +lp2p-accept-max+) (setf (aref *lp2p-accept-ids* i) 0))
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceCreator" 0 "CreateNetworkService"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::lp2p::detail::ISfService"))
  (sysmisc-give out-obj0 "nn::lp2p::detail::ISfService"))

(defipc-command "nn::lp2p::detail::ISfServiceCreator" 8 "CreateNetworkServiceMonitor"
  :args ((pid pid))
  :out-objects ((out-obj0 "nn::lp2p::detail::ISfServiceMonitor"))
  (sysmisc-give out-obj0 "nn::lp2p::detail::ISfServiceMonitor"))

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 0 "Initialize_5"
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 256 "AttachNetworkInterfaceStateChangeEvent"
  :out-handles ((out-handle0 copy))
  (when (= *lp2p-state-ev* event-max) (setq *lp2p-state-ev* (event-new 0)))
  (if (= *lp2p-state-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *lp2p-state-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 264 "GetNetworkInterfaceLastError"
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 272 "GetRole"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *lp2p-role*) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 280 "GetAdvertiseData"
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (lp2p-copy-to-buf *lp2p-adv-data* *lp2p-adv-len* buf0 buf0-size)) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 281 "GetAdvertiseData2"
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (lp2p-copy-to-buf *lp2p-adv-data* *lp2p-adv-len* buf0 buf0-size)) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 288 "GetGroupInfo"
  :buffers ((buf0 #x32))
  (lp2p-copy-to-buf *lp2p-group-info* *lp2p-group-len* buf0 buf0-size) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 296 "GetGroupInfo2"
  :buffers ((buf0 #x32) (buf1 #x31))
  (lp2p-copy-to-buf *lp2p-group-info* *lp2p-group-len* buf0 buf0-size) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 304 "GetGroupOwner"
  :outs ((out-raw (bytes #x80 8)))
  (sysh-zero-out out-raw 128) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 312 "GetIpConfig"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 320 "GetLinkLevel"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (if (/= *lp2p-role* 0) 3 0)) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 328 "AttachJoinEvent"
  :out-handles ((out-handle0 copy))
  (when (= *lp2p-join-ev* event-max) (setq *lp2p-join-ev* (event-new 0)))
  (if (= *lp2p-join-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *lp2p-join-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 336 "GetMembers"
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 4 (if (/= *lp2p-role* 0) 1 0)) rc-ok)

(defipc-command "nn::lp2p::monitor::detail::ISfMonitorService" 0 "Initialize_6"
  rc-ok)

(defipc-command "nn::lp2p::monitor::detail::ISfMonitorService" 288 "GetGroupInfo"
  :buffers ((buf0 #x32))
  (lp2p-copy-to-buf *lp2p-group-info* *lp2p-group-len* buf0 buf0-size) rc-ok)

(defipc-command "nn::lp2p::monitor::detail::ISfMonitorService" 320 "GetLinkLevel"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (if (/= *lp2p-role* 0) 3 0)) rc-ok)

(defipc-command "nn::lp2p::monitor::detail::ISfMonitorServiceCreator" 0 "CreateMonitorService"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::lp2p::monitor::detail::ISfMonitorService"))
  (sysmisc-give out-obj0 "nn::lp2p::monitor::detail::ISfMonitorService"))

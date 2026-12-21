;;;; usb.lisp - Horizon usb IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for usb promoted from service/stubs.

(in-package :os.horizon.service)

(defconstant usb-ep-max 16)
(defconstant usb-str-max 16)
(defconstant usb-qdb-max 16)

(declaim (type (unsigned-byte 8) *usb-ds-enabled* *usb-ds-recov*)
         (type (unsigned-byte 32) *usb-urb-seq* *usb-pm-role* *usb-qdb-count*
               *usb-ds-stall-ev* *usb-ds-setup-ev* *usb-ds-root-state-ev* *usb-ds-svc-state-ev*
               *usb-hs-if-state-ev* *usb-hs-avail-ev* *usb-hs-if-chg-ev*
               *usb-pd-notice-ev* *usb-pm-power-ev* *usb-pm-data-ev* *usb-pm-topo-ev*)
         (type (simple-array (unsigned-byte 8) (16)) *usb-ep-stall* *usb-ep-zlt* *usb-str-used*)
         (type (simple-array (unsigned-byte 32) (8)) *usb-pm-diag*)
         (type (simple-array (unsigned-byte 32) (16)) *usb-qdb-vidpid*))
(defparameter *usb-ds-enabled* 0)
(defparameter *usb-ds-recov* 0)
(defparameter *usb-urb-seq* 1)
(defparameter *usb-pm-role* 1)
(defparameter *usb-qdb-count* 0)
(defparameter *usb-ds-stall-ev* event-max)
(defparameter *usb-ds-setup-ev* event-max)
(defparameter *usb-ds-root-state-ev* event-max)
(defparameter *usb-ds-svc-state-ev* event-max)
(defparameter *usb-hs-if-state-ev* event-max)
(defparameter *usb-hs-avail-ev* event-max)
(defparameter *usb-hs-if-chg-ev* event-max)
(defparameter *usb-pd-notice-ev* event-max)
(defparameter *usb-pm-power-ev* event-max)
(defparameter *usb-pm-data-ev* event-max)
(defparameter *usb-pm-topo-ev* event-max)
(defparameter *usb-ep-stall* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *usb-ep-zlt* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *usb-str-used* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *usb-pm-diag* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *usb-qdb-vidpid* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))

(defun usb-reset ()
  "reset usb device/pm/qdb HLE state at boot (services-reset, hooks.lisp)"
  (setq *usb-ds-enabled* 0 *usb-ds-recov* 0 *usb-urb-seq* 1 *usb-pm-role* 1 *usb-qdb-count* 0
        *usb-ds-stall-ev* event-max *usb-ds-setup-ev* event-max
        *usb-ds-root-state-ev* event-max *usb-ds-svc-state-ev* event-max
        *usb-hs-if-state-ev* event-max *usb-hs-avail-ev* event-max *usb-hs-if-chg-ev* event-max
        *usb-pd-notice-ev* event-max *usb-pm-power-ev* event-max
        *usb-pm-data-ev* event-max *usb-pm-topo-ev* event-max)
  (dotimes (i 16)
    (setf (aref *usb-ep-stall* i) 0 (aref *usb-ep-zlt* i) 0
          (aref *usb-str-used* i) 0 (aref *usb-qdb-vidpid* i) 0))
  (dotimes (i 8) (setf (aref *usb-pm-diag* i) 0))
  nil)

(defmacro usb-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defipc-interface "nn::usb::ds::IDsEndpoint" :prefix "si-usb-idsendpoin" :fallback "stub_ok")
(defipc-interface "nn::usb::ds::IDsInterface" :prefix "si-usb-idsinterfa" :fallback "stub_ok")
(defipc-interface "nn::usb::ds::IDsRootSession" :prefix "si-usb-idsrootses" :fallback "stub_ok")
(defipc-interface "nn::usb::ds::IDsService" :prefix "si-usb-idsservice" :fallback "stub_ok")
(defipc-interface "nn::usb::hs::IClientEpSession" :prefix "si-usb-iclienteps" :fallback "stub_ok")
(defipc-interface "nn::usb::hs::IClientIfSession" :prefix "si-usb-iclientifs" :fallback "stub_ok")
(defipc-interface "nn::usb::hs::IClientRootSession" :prefix "si-usb-iclientroo" :services ("usb:hs") :fallback "stub_ok")
(defipc-interface "nn::usb::pd::detail::IPdCradleManager" :prefix "si-usb-ipdcradlem" :services ("usb:pd:c") :fallback "stub_ok")
(defipc-interface "nn::usb::pd::detail::IPdCradleSession" :prefix "si-usb-ipdcradles" :fallback "stub_ok")
(defipc-interface "nn::usb::pd::detail::IPdManager" :prefix "si-usb-ipdmanager" :services ("usb:pd") :fallback "stub_ok")
(defipc-interface "nn::usb::pd::detail::IPdSession" :prefix "si-usb-ipdsession" :fallback "stub_ok")
(defipc-interface "nn::usb::pm::IPmMainService" :prefix "si-usb-ipmmainser" :fallback "stub_ok")
(defipc-interface "nn::usb::pm::IPmObserverService" :prefix "si-usb-ipmobserve" :services ("usb:obsv") :fallback "stub_ok")
(defipc-interface "nn::usb::qdb::IQdbManager" :prefix "si-usb-iqdbmanage" :services ("usb:qdb") :fallback "stub_ok")
(defipc-alias "usb:ds" "nn::usb::ds::IDsRootSession")

(defipc-command "nn::usb::ds::IDsEndpoint" 0 "PostBufferAsync"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *usb-urb-seq*)
  (setq *usb-urb-seq* (wrap 32 (+ *usb-urb-seq* 1)))
  rc-ok)

(defipc-command "nn::usb::ds::IDsEndpoint" 1 "Cancel"
  rc-ok)

(defipc-command "nn::usb::ds::IDsEndpoint" 2 "GetCompletionEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::usb::ds::IDsEndpoint" 3 "GetUrbReport"
  :outs ((out-raw (bytes #x84 4)))
  (sysh-zero-out out-raw 132) rc-ok)

(defipc-command "nn::usb::ds::IDsEndpoint" 4 "Stall"
  (let ((ep (logand (aref *obj-data* self) #xF)))
    (setf (aref *usb-ep-stall* ep) 1))
  rc-ok)

(defipc-command "nn::usb::ds::IDsEndpoint" 5 "SetZlt"
  :args ((in-raw (bytes #x1 1)))
  (let ((ep (logand (aref *obj-data* self) #xF)))
    (setf (aref *usb-ep-zlt* ep) (logand (wr8 in-raw) 1)))
  rc-ok)

(defipc-command "nn::usb::ds::IDsEndpoint" 6 "IsStalled"
  :outs ((out-raw (bytes #x1 1)))
  (let ((ep (logand (aref *obj-data* self) #xF)))
    (out-put out-raw 1 (aref *usb-ep-stall* ep)))
  rc-ok)

(defipc-command "nn::usb::ds::IDsEndpoint" 7 "GetStallClearedEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (usb-give-event *usb-ds-stall-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::usb::ds::IDsInterface" 0 "RegisterEndpoint"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::usb::ds::IDsEndpoint"))
  (let ((r (sysmisc-give out-obj0 "nn::usb::ds::IDsEndpoint")))
    (when (= r rc-ok)
      (setf (aref *obj-data* (- out-obj0 1)) (logand (wr8 in-raw) #xF)))
    r))

(defipc-command "nn::usb::ds::IDsInterface" 1 "GetSetupEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (usb-give-event *usb-ds-setup-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::usb::ds::IDsInterface" 2 "GetSetupPacket"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 3 "CtrlInAsync"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 4 "CtrlOutAsync"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 5 "GetCtrlInCompletionEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::usb::ds::IDsInterface" 6 "GetCtrlInUrbReport"
  :outs ((out-raw (bytes #x84 4)))
  (sysh-zero-out out-raw 132) rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 7 "GetCtrlOutCompletionEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::usb::ds::IDsInterface" 8 "GetCtrlOutUrbReport"
  :outs ((out-raw (bytes #x84 4)))
  (sysh-zero-out out-raw 132) rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 9 "CtrlStall"
  rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 10 "AppendConfigurationData"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 11 "SetGuid"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 12 "RegisterTransferMemory"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  rc-ok)

(defun usb-ds-clear-data ()
  (setq *usb-ds-enabled* 0)
  (dotimes (i usb-str-max) (setf (aref *usb-str-used* i) 0))
  (dotimes (i usb-ep-max) (setf (aref *usb-ep-stall* i) 0 (aref *usb-ep-zlt* i) 0))
  rc-ok)

(defun usb-ds-add-string (out-raw)
  (declare (type (unsigned-byte 64) out-raw))
  (let ((idx (dotimes (i usb-str-max usb-str-max)
               (when (= (aref *usb-str-used* i) 0) (return i)))))
    (declare (type (unsigned-byte 32) idx))
    (if (= idx usb-str-max)
        (progn (out-put out-raw 1 0) rc-out-of-resource)
        (progn (setf (aref *usb-str-used* idx) 1) (out-put out-raw 1 (+ idx 1)) rc-ok))))

(defun usb-ds-del-string (idx)
  (declare (type (signed-byte 32) idx))
  (when (and (>= idx 0) (< idx usb-str-max))
    (setf (aref *usb-str-used* idx) 0))
  rc-ok)

(defipc-command "nn::usb::ds::IDsRootSession" 0 "CreateDsService"
  :out-objects ((out-obj0 "nn::usb::ds::IDsService"))
  (sysmisc-give out-obj0 "nn::usb::ds::IDsService"))

;; UNVERIFIED: Horizon 5.0+ usb:ds commands called directly on IDsRootSession
(defipc-command "nn::usb::ds::IDsRootSession" 1 "BindClientProcess"
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::usb::ds::IDsRootSession" 2 "RegisterInterface"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::usb::ds::IDsInterface"))
  (sysmisc-give out-obj0 "nn::usb::ds::IDsInterface"))

(defipc-command "nn::usb::ds::IDsRootSession" 3 "GetStateChangeEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (usb-give-event *usb-ds-root-state-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::usb::ds::IDsRootSession" 4 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (if (= *usb-ds-enabled* 1) 6 0)) rc-ok)

(defipc-command "nn::usb::ds::IDsRootSession" 5 "ClearDeviceData"
  (usb-ds-clear-data))

(defipc-command "nn::usb::ds::IDsRootSession" 6 "AddUsbStringDescriptor"
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x1 1)))
  (usb-ds-add-string out-raw))

(defipc-command "nn::usb::ds::IDsRootSession" 7 "DeleteUsbStringDescriptor"
  :args ((in-raw (bytes #x1 1)))
  (usb-ds-del-string (- (wr8 in-raw) 1)))

(defipc-command "nn::usb::ds::IDsRootSession" 8 "SetUsbDeviceDescriptor"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::usb::ds::IDsRootSession" 9 "SetUsbBinaryObjectStoreDescriptor"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::usb::ds::IDsRootSession" 10 "Enable"
  (setq *usb-ds-enabled* 1)
  rc-ok)

(defipc-command "nn::usb::ds::IDsRootSession" 11 "Disable"
  (setq *usb-ds-enabled* 0)
  rc-ok)

(defipc-command "nn::usb::ds::IDsService" 0 "Initialize"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::usb::ds::IDsService" 1 "RegisterInterface"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::usb::ds::IDsInterface"))
  (sysmisc-give out-obj0 "nn::usb::ds::IDsInterface"))

(defipc-command "nn::usb::ds::IDsService" 2 "GetStateChangeEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (usb-give-event *usb-ds-svc-state-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::usb::ds::IDsService" 3 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (if (= *usb-ds-enabled* 1) 6 0)) rc-ok)

(defipc-command "nn::usb::ds::IDsService" 4 "ClearDeviceData"
  (usb-ds-clear-data))

(defipc-command "nn::usb::ds::IDsService" 5 "AddUsbStringDescriptor"
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x1 1)))
  (usb-ds-add-string out-raw))

(defipc-command "nn::usb::ds::IDsService" 6 "DeleteUsbStringDescriptor"
  :args ((in-raw (bytes #x1 1)))
  (usb-ds-del-string (- (wr8 in-raw) 1)))

(defipc-command "nn::usb::ds::IDsService" 7 "SetUsbDeviceDescriptor"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::usb::ds::IDsService" 8 "SetBinaryObjectStore"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::usb::ds::IDsService" 9 "EnableDevice"
  (setq *usb-ds-enabled* 1)
  rc-ok)

(defipc-command "nn::usb::ds::IDsService" 10 "DisableDevice"
  (setq *usb-ds-enabled* 0)
  rc-ok)

(defipc-command "nn::usb::ds::IDsService" 11 "GetSpeed"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (if (= *usb-ds-enabled* 1) 4 0)) rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 0 "ReOpen"
  rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 1 "Close"
  rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 2 "GetCompletionEvent_2"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::usb::hs::IClientEpSession" 3 "PopulateRing"
  rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 4 "PostBufferAsync_2"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 5 "GetXferReport"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 6 "BatchBufferAsync"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x21))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 7 "CreateSmmuSpace"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 8 "ShareReportRing"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 0 "GetStateChangeEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (usb-give-event *usb-hs-if-state-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::usb::hs::IClientIfSession" 1 "SetInterface"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 2 "GetInterface"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 3 "GetAlternateInterface"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 4 "GetCurrentFrame"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 5 "CtrlXferAsync"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 6 "GetCtrlXferCompletionEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::usb::hs::IClientIfSession" 7 "GetCtrlXferReport"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 8 "ResetDevice"
  rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 9 "OpenUsbEp"
  :args ((in-raw (bytes #x14 4)))
  :outs ((out-raw (bytes #x7 1)))
  :out-objects ((out-obj0 "nn::usb::hs::IClientEpSession"))
  (sysh-zero-out out-raw 7) (sysmisc-give out-obj0 "nn::usb::hs::IClientEpSession"))

(defipc-command "nn::usb::hs::IClientRootSession" 0 "BindClientProcess_2"
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::usb::hs::IClientRootSession" 1 "QueryAllInterfaces"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::hs::IClientRootSession" 2 "QueryAvailableInterfaces"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::hs::IClientRootSession" 3 "QueryAcquiredInterfaces"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::hs::IClientRootSession" 4 "CreateInterfaceAvailableEvent"
  :args ((in-raw (bytes #x12 2)))
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (usb-give-event *usb-hs-avail-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::usb::hs::IClientRootSession" 5 "DestroyInterfaceAvailableEvent"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::usb::hs::IClientRootSession" 6 "GetInterfaceStateChangeEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (usb-give-event *usb-hs-if-chg-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::usb::hs::IClientRootSession" 7 "AcquireUsbIf"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6) (buf1 #x6))
  :out-objects ((out-obj0 "nn::usb::hs::IClientIfSession"))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysmisc-give out-obj0 "nn::usb::hs::IClientIfSession"))

(defipc-command "nn::usb::hs::IClientRootSession" 8 "SetTestMode"
  :args ((in-raw (bytes #xc 4)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleManager" 0 "OpenCradleSession"
  :out-objects ((out-obj0 "nn::usb::pd::detail::IPdCradleSession"))
  (sysmisc-give out-obj0 "nn::usb::pd::detail::IPdCradleSession"))

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 0 "SetCradleVdo"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 1 "GetCradleVdo"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 2 "ResetCradleUsbHub"
  rc-ok)

;;; UNVERIFIED: Switch 1 BM92T36 PD controller identity values on usb:pd:c
(defipc-command "nn::usb::pd::detail::IPdCradleSession" 3 "GetHostPdcFirmwareType"
  :outs ((out-raw (bytes #x2 2)))
  (out-put out-raw 2 #x0603) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 4 "GetHostPdcFirmwareRevision"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 5 "GetHostPdcManufactureId"
  :outs ((out-raw (bytes #x2 2)))
  (out-put out-raw 2 #x04B5) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 6 "GetHostPdcDeviceId"
  :outs ((out-raw (bytes #x2 2)))
  (out-put out-raw 2 #x03B0) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 7 "EnableCradleRecovery"
  :outs ((out-raw (bytes #x1 1)))
  (setq *usb-ds-recov* 1)
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 8 "DisableCradleRecovery"
  :outs ((out-raw (bytes #x1 1)))
  (setq *usb-ds-recov* 0)
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdManager" 0 "OpenSession"
  :out-objects ((out-obj0 "nn::usb::pd::detail::IPdSession"))
  (sysmisc-give out-obj0 "nn::usb::pd::detail::IPdSession"))

(defipc-command "nn::usb::pd::detail::IPdSession" 0 "BindNoticeEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (usb-give-event *usb-pd-notice-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::usb::pd::detail::IPdSession" 1 "UnbindNoticeEvent"
  rc-ok)

(defipc-command "nn::usb::pd::detail::IPdSession" 2 "GetStatus"
  :outs ((out-raw (bytes #x14 4)))
  (sysh-zero-out out-raw 20) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdSession" 3 "GetNotice"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdSession" 4 "EnablePowerRequestNotice"
  rc-ok)

(defipc-command "nn::usb::pd::detail::IPdSession" 5 "DisablePowerRequestNotice"
  rc-ok)

(defipc-command "nn::usb::pd::detail::IPdSession" 6 "ReplyPowerRequest"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::usb::pm::IPmMainService" 0 "GetPowerEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (usb-give-event *usb-pm-power-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::usb::pm::IPmMainService" 1 "GetPowerState"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::usb::pm::IPmMainService" 2 "GetDataEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (usb-give-event *usb-pm-data-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::usb::pm::IPmMainService" 3 "GetDataRole"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *usb-pm-role*) rc-ok)

(defipc-command "nn::usb::pm::IPmMainService" 4 "SetDiagData"
  :args ((in-raw (bytes #x8 8)))
  (let ((idx (wr32 in-raw)) (val (wr32 (+ in-raw 4))))
    (when (< idx 8) (setf (aref *usb-pm-diag* idx) val)))
  rc-ok)

(defipc-command "nn::usb::pm::IPmMainService" 5 "GetDiagData"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (let ((idx (wr32 in-raw)))
    (out-put out-raw 4 (if (< idx 8) (aref *usb-pm-diag* idx) 0)))
  rc-ok)

(defipc-command "nn::usb::pm::IPmObserverService" 0 "GetTopologyChangeEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (usb-give-event *usb-pm-topo-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::usb::pm::IPmObserverService" 1 "GetFlattenedTopology"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::qdb::IQdbManager" 0 "ImportQuirkDevices"
  :buffers ((buf0 #x5))
  (let ((n (if (= buf0 0) 0 (min (floor buf0-size 4) usb-qdb-max))))
    (declare (type (unsigned-byte 32) n))
    (setq *usb-qdb-count* n)
    (dotimes (i n) (setf (aref *usb-qdb-vidpid* i) (wr32 (+ buf0 (* i 4))))))
  rc-ok)

(defipc-command "nn::usb::qdb::IQdbManager" 1 "HasQuirk"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x1 1)))
  (let ((vp (wr32 in-raw)) (found 0))
    (dotimes (i *usb-qdb-count*)
      (when (= (aref *usb-qdb-vidpid* i) vp) (setq found 1) (return)))
    (out-put out-raw 1 found))
  rc-ok)

;;;; pcie.lisp - Horizon pcie IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Stateful 16-slot PCIe config-space cache, DMA enable tracking, and persistent events.

(in-package :os.horizon.service)

(defconstant +pcie-cfg-max+ 16)

(declaim
  (type (simple-array (unsigned-byte 64) (16)) *pcie-cfg-key*)
  (type (simple-array (unsigned-byte 32) (16)) *pcie-cfg-val*)
  (type (unsigned-byte 32) *pcie-cfg-n* *pcie-dma-en* *pcie-log-ev* *pcie-fn-ev* *pcie-irq-ev*))

(defparameter *pcie-cfg-key* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *pcie-cfg-val* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *pcie-cfg-n* 0)
(defparameter *pcie-dma-en* 0)
(defparameter *pcie-log-ev* event-max)
(defparameter *pcie-fn-ev* event-max)
(defparameter *pcie-irq-ev* event-max)

(defun pcie-reset ()
  "reset pcie HLE state at boot (services-reset, hooks.lisp)"
  (setq *pcie-cfg-n* 0 *pcie-dma-en* 0
        *pcie-log-ev* event-max *pcie-fn-ev* event-max *pcie-irq-ev* event-max)
  (dotimes (i +pcie-cfg-max+)
    (setf (aref *pcie-cfg-key* i) 0
          (aref *pcie-cfg-val* i) 0))
  nil)

(defmacro pcie-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defun pcie-cfg-key (func off)
  (declare (type (unsigned-byte 32) func off))
  (let ((f func))
    (declare (type (unsigned-byte 64) f))
    (logior (ash f 32) off)))

(defun pcie-cfg-read (key)
  (declare (type (unsigned-byte 64) key))
  (dotimes (i *pcie-cfg-n*)
    (when (= (aref *pcie-cfg-key* i) key)
      (return-from pcie-cfg-read (aref *pcie-cfg-val* i))))
  0)

(defun pcie-cfg-write (key val)
  (declare (type (unsigned-byte 64) key) (type (unsigned-byte 32) val))
  (dotimes (i *pcie-cfg-n*)
    (when (= (aref *pcie-cfg-key* i) key)
      (setf (aref *pcie-cfg-val* i) val)
      (return-from pcie-cfg-write nil)))
  (when (< *pcie-cfg-n* +pcie-cfg-max+)
    (let ((idx *pcie-cfg-n*))
      (declare (type (unsigned-byte 32) idx))
      (setf (aref *pcie-cfg-key* idx) key
            (aref *pcie-cfg-val* idx) val)
      (setq *pcie-cfg-n* (+ idx 1))))
  nil)

(defipc-interface "nn::pcie::detail::ILoggedStateManager" :prefix "pcie-log" :services ("pcie:log") :fallback "stub_ok")
(defipc-interface "nn::pcie::detail::IManager" :prefix "pcie-mgr" :fallback "stub_ok")
(defipc-interface "nn::pcie::detail::ISession" :prefix "pcie-ses" :fallback "stub_ok")

(defipc-command "nn::pcie::detail::ILoggedStateManager" 0 "GetLoggedState"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::pcie::detail::ILoggedStateManager" 1 "GetLoggedStateEvent"
  :args ((in-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (when (= *pcie-log-ev* event-max) (setq *pcie-log-ev* (event-new 0)))
  (if (= *pcie-log-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *pcie-log-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::pcie::detail::IManager" 0 "RegisterClassDriver"
  :args ((in-raw (bytes #x18 8)))
  :handles ((handle0 copy))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::pcie::detail::ISession"))
  (sysh-event-and-obj out-handle0 1 out-obj0 "nn::pcie::detail::ISession"))

(defipc-command "nn::pcie::detail::IManager" 1 "QueryFunctions"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 0 "QueryFunctions_2"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 1 "AcquireFunction"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (when (= *pcie-fn-ev* event-max) (setq *pcie-fn-ev* (event-new 0)))
  (if (= *pcie-fn-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *pcie-fn-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::pcie::detail::ISession" 2 "ReleaseFunction"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 3 "GetFunctionState"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 4 "GetBarProfile"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 5 "ReadConfig"
  :args ((in-raw (bytes #xC 4)))
  :outs ((out-raw (bytes #x4 4)))
  (let ((val (pcie-cfg-read (pcie-cfg-key (wr32 in-raw) (wr32 (+ in-raw 4))))))
    (declare (type (unsigned-byte 32) val))
    (out-put out-raw 4 val))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 6 "WriteConfig"
  :args ((in-raw (bytes #x10 8)))
  (pcie-cfg-write (pcie-cfg-key (wr32 in-raw) (wr32 (+ in-raw 4))) (wr32 (+ in-raw 12)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 7 "ReadBarRegion"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x22))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 8 "WriteBarRegion"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 9 "FindCapability"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 10 "FindExtendedCapability"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 11 "MapDma"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 12 "UnmapDmaByProcVa"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 13 "UnmapDmaByBusAddress"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 14 "GetDmaBusAddress"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 15 "GetDmaBusAddressRange"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 16 "SetDmaEnable"
  :args ((in-raw (bytes #x8 8)))
  (setq *pcie-dma-en* (if (/= (wr8 (+ in-raw 4)) 0) 1 0))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 17 "AcquireIrq"
  :args ((in-raw (bytes #xC 4)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 18 "ReleaseIrq"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 19 "SetIrqEnable"
  :args ((in-raw (bytes #xC 4)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 20 "GetIrqEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (pcie-give-event *pcie-irq-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::pcie::detail::ISession" 21 "SetAspmEnable"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 22 "SetResetUponResumeEnable"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 23 "ResetFunction"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

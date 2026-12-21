;;;; hidbus.lisp - Horizon hidbus IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Stateful HLE bus handles, real 4 KiB shared memory, and async-command event signaling.

(in-package :os.horizon.service)

(defconstant +hidbus-shm-size+ #x1000)
(defconstant +hidbus-slots+ 16)

(declaim
  (type (unsigned-byte 32) *hidbus-shm* *hidbus-status-mgr* *hidbus-fallback-ev*)
  (type (simple-array (unsigned-byte 64) (16)) *hidbus-key*)
  (type (simple-array (unsigned-byte 8) (16)) *hidbus-init* *hidbus-en* *hidbus-poll*)
  (type (simple-array (unsigned-byte 32) (16)) *hidbus-dev-id* *hidbus-ev*))

(defparameter *hidbus-shm* shm-max)
(defparameter *hidbus-status-mgr* 0)
(defparameter *hidbus-fallback-ev* event-max)
(defparameter *hidbus-key* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *hidbus-init* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *hidbus-en* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *hidbus-poll* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *hidbus-dev-id* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *hidbus-ev* (make-array 16 :element-type '(unsigned-byte 32) :initial-element event-max))

(defun hidbus-reset ()
  "reset hidbus HLE state at boot (services-reset, hooks.lisp)"
  (setq *hidbus-shm* shm-max *hidbus-status-mgr* 0 *hidbus-fallback-ev* event-max)
  (dotimes (i +hidbus-slots+)
    (setf (aref *hidbus-key* i) 0
          (aref *hidbus-init* i) 0
          (aref *hidbus-en* i) 0
          (aref *hidbus-poll* i) 0
          (aref *hidbus-dev-id* i) 0
          (aref *hidbus-ev* i) event-max))
  nil)

(defmacro hidbus-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defun hidbus-alloc-handle (key)
  "return 1-based bus handle for KEY (allocating a slot if needed, else 1)"
  (declare (type (unsigned-byte 64) key))
  (let ((k (if (= key 0) 1 key)))
    (declare (type (unsigned-byte 64) k))
    (dotimes (i +hidbus-slots+)
      (when (= (aref *hidbus-key* i) k)
        (return-from hidbus-alloc-handle (+ i 1))))
    (dotimes (i +hidbus-slots+)
      (when (= (aref *hidbus-key* i) 0)
        (setf (aref *hidbus-key* i) k)
        (return-from hidbus-alloc-handle (+ i 1))))
    1))

(defun hidbus-slot (handle)
  "0-based slot index for bus HANDLE, or +HIDBUS-SLOTS+ if invalid"
  (declare (type (unsigned-byte 64) handle))
  (if (and (>= handle 1) (<= handle +hidbus-slots+))
      (wrap 32 (- handle 1))
      +hidbus-slots+))

(defipc-command "nn::hidbus::IHidbusServer" 1 "GetBusHandle"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (let* ((key (logxor (wr64 in-raw) (ash (wr64 (+ in-raw 8)) 1)))
         (h (hidbus-alloc-handle key)))
    (declare (type (unsigned-byte 64) key) (type (unsigned-byte 32) h))
    (out-put out-raw 8 h)
    (out-put (+ out-raw 8) 8 1)
    rc-ok))

(defipc-command "nn::hidbus::IHidbusServer" 2 "IsExternalDeviceConnected"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (let ((s (hidbus-slot (wr64 in-raw))))
    (declare (type (unsigned-byte 32) s))
    (out-put out-raw 1 (if (< s +hidbus-slots+) (aref *hidbus-en* s) 0))
    rc-ok))

(defipc-command "nn::hidbus::IHidbusServer" 3 "Initialize"
  :args ((in-raw (bytes #x10 8)))
  (let ((s (hidbus-slot (wr64 in-raw))))
    (declare (type (unsigned-byte 32) s))
    (when (< s +hidbus-slots+)
      (setf (aref *hidbus-init* s) 1)))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 4 "Finalize"
  :args ((in-raw (bytes #x10 8)))
  (let ((s (hidbus-slot (wr64 in-raw))))
    (declare (type (unsigned-byte 32) s))
    (when (< s +hidbus-slots+)
      (setf (aref *hidbus-init* s) 0
            (aref *hidbus-en* s) 0
            (aref *hidbus-poll* s) 0)))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 5 "EnableExternalDevice"
  :args ((in-raw (bytes #x20 8)))
  (let* ((en (if (/= (wr8 in-raw) 0) 1 0))
         (dev-id (wr32 (+ in-raw 4)))
         (s (hidbus-slot (wr64 (+ in-raw 8)))))
    (declare (type (unsigned-byte 8) en) (type (unsigned-byte 32) dev-id s))
    (when (< s +hidbus-slots+)
      (setf (aref *hidbus-en* s) en
            (aref *hidbus-dev-id* s) (if (/= en 0) dev-id 0))))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 6 "GetExternalDeviceId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (let ((s (hidbus-slot (wr64 in-raw))))
    (declare (type (unsigned-byte 32) s))
    (out-put out-raw 4 (if (< s +hidbus-slots+) (aref *hidbus-dev-id* s) 0))
    rc-ok))

(defipc-command "nn::hidbus::IHidbusServer" 7 "SendCommandAsync"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x21))
  (let ((s (hidbus-slot (wr64 in-raw))))
    (declare (type (unsigned-byte 32) s))
    (when (and (< s +hidbus-slots+) (< (aref *hidbus-ev* s) event-max))
      (event-signal (aref *hidbus-ev* s))))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 8 "GetSendCommandAsynceResult"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 9 "SetEventForSendCommandAsycResult"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (let ((s (hidbus-slot (wr64 in-raw))))
    (declare (type (unsigned-byte 32) s))
    (if (< s +hidbus-slots+)
        (progn
          (when (= (aref *hidbus-ev* s) event-max)
            (setf (aref *hidbus-ev* s) (event-new 0)))
          (if (= (aref *hidbus-ev* s) event-max)
              rc-out-of-handles
              (let ((h (event-new-handle (aref *hidbus-ev* s))))
                (declare (type (unsigned-byte 32) h))
                (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))
        ;; UNVERIFIED: persistent event handle
        (let ((h (hidbus-give-event *hidbus-fallback-ev*)))
          (declare (type (unsigned-byte 32) h))
          (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))))

(defipc-command "nn::hidbus::IHidbusServer" 10 "GetSharedMemoryHandle"
  :out-handles ((out-handle0 copy))
  (misc-shm out-handle0 *hidbus-shm* +hidbus-shm-size+))

(defipc-command "nn::hidbus::IHidbusServer" 11 "EnableJoyPollingReceiveMode"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x21))
  :handles ((handle0 copy))
  (let ((s (hidbus-slot (wr64 in-raw))))
    (declare (type (unsigned-byte 32) s))
    (when (< s +hidbus-slots+)
      (setf (aref *hidbus-poll* s) 1)))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 12 "DisableJoyPollingReceiveMode"
  :args ((in-raw (bytes #x8 8)))
  (let ((s (hidbus-slot (wr64 in-raw))))
    (declare (type (unsigned-byte 32) s))
    (when (< s +hidbus-slots+)
      (setf (aref *hidbus-poll* s) 0)))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 13 "GetPollingData"
  rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 14 "SetStatusManagerType"
  :args ((in-raw (bytes #x4 4)))
  (setq *hidbus-status-mgr* (wr32 in-raw))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusSystemServer" 500 "SetAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusSystemServer" 501 "RegisterAppletResourceUserId"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusSystemServer" 502 "UnregisterAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

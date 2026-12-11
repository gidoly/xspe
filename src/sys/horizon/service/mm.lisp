;;;; mm.lisp - mm:u: fixed 64-slot multimedia clock-request table.

;;;; SPDX-License-Identifier: GPL-3.0-or-later

;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX])

;;;; Up to 64 clock requests across sessions (Initialize/Old, Finalize/Old, SetAndWait/Old, Get/Old).


(in-package :sys.horizon.service)


(defconstant mm-requests 64)

(declaim (type (simple-array (unsigned-byte 8) (64)) *mm-used*))

(declaim (type (simple-array (unsigned-byte 32) (64)) *mm-obj* *mm-id* *mm-module* *mm-current*))

(defparameter *mm-used* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))

(defparameter *mm-obj* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))

(defparameter *mm-id* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))

(defparameter *mm-module* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))

(defparameter *mm-current* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))

;; mm:u's part of SERVICES-RESET and OBJ-FREED (hooks.lisp)
(defun mm-reset ()
  "clear all mm:u clock requests"
  (dotimes (i mm-requests) (setf (aref *mm-used* i) 0))
  nil)

(defun mm-obj-freed (o)
  "drop clock requests owned by session O when its last reference goes"
  (declare (type (unsigned-byte 32) o))
  (when (= (aref *obj-iface* o) (iface-of "nn::mmnv::IRequest"))
    (dotimes (i mm-requests)
      (when (and (= (aref *mm-used* i) 1) (= (aref *mm-obj* i) o))
        (setf (aref *mm-used* i) 0))))
  nil)

(defun mm-find (self by-module key)
  "slot 0..MM-REQUESTS-1 for session SELF matching MODULE or ID KEY, or MM-REQUESTS"
  (declare (type (unsigned-byte 32) self by-module key))
  (dotimes (i mm-requests mm-requests)
    (when (and (= (aref *mm-used* i) 1)
               (= (aref *mm-obj* i) self)
               (= (if (/= by-module 0) (aref *mm-module* i) (aref *mm-id* i)) key))
      (return i))))

(defun mm-initialize (self module)
  "allocate a clock request for MODULE on session SELF -> its monotonic request id"
  (declare (type (unsigned-byte 32) self module))
  (let ((id (wrap 32 (+ (aref *obj-data* self) 1)))
        (slot (dotimes (i mm-requests mm-requests) (when (= (aref *mm-used* i) 0) (return i)))))
    (declare (type (unsigned-byte 32) id slot))
    (setf (aref *obj-data* self) id)
    (if (< slot mm-requests)
        (setf (aref *mm-used* slot) 1
              (aref *mm-obj* slot) self
              (aref *mm-id* slot) id
              (aref *mm-module* slot) module
              (aref *mm-current* slot) 0)
        (ipc-say 1 "mm:u: more than " (udec mm-requests) " clock requests, request " (udec id) " is not kept"))
    id))

(defun mm-finalize (self by-module key)
  (declare (type (unsigned-byte 32) self by-module key))
  (let ((slot (mm-find self by-module key)))
    (declare (type (unsigned-byte 32) slot))
    (when (< slot mm-requests) (setf (aref *mm-used* slot) 0)))
  rc-ok)

(defun mm-set (self by-module key setting)
  (declare (type (unsigned-byte 32) self by-module key setting))
  (let ((slot (mm-find self by-module key)))
    (declare (type (unsigned-byte 32) slot))
    (when (< slot mm-requests) (setf (aref *mm-current* slot) setting)))
  rc-ok)

(defun mm-get (self by-module key)
  (declare (type (unsigned-byte 32) self by-module key))
  (let ((slot (mm-find self by-module key)))
    (declare (type (unsigned-byte 32) slot))
    (if (< slot mm-requests) (aref *mm-current* slot) 0)))

(defipc-command "nn::mmnv::IRequest" 0 "InitializeOld"
  :args ((module "nn::mmnv::Module") (priority "nn::mmnv::Priority") (event-clear-mode u32))
  (mm-initialize self module)
  rc-ok)

(defipc-command "nn::mmnv::IRequest" 1 "FinalizeOld"
  :args ((module "nn::mmnv::Module"))
  (mm-finalize self 1 module))

(defipc-command "nn::mmnv::IRequest" 2 "SetAndWaitOld"
  :args ((module "nn::mmnv::Module") (min "nn::mmnv::Setting") (max "nn::mmnv::Setting"))
  (mm-set self 1 module min))

(defipc-command "nn::mmnv::IRequest" 3 "GetOld"
  :args ((module "nn::mmnv::Module"))
  :outs ((current "nn::mmnv::Setting"))
  (setq current (mm-get self 1 module))
  rc-ok)

(defipc-command "nn::mmnv::IRequest" 4 "Initialize"
  :args ((module "nn::mmnv::Module") (priority "nn::mmnv::Priority") (event-clear-mode u32))
  :outs ((request-id u32))
  (setq request-id (mm-initialize self module))
  rc-ok)

(defipc-command "nn::mmnv::IRequest" 5 "Finalize"
  :args ((request-id u32))
  (mm-finalize self 0 request-id))

(defipc-command "nn::mmnv::IRequest" 6 "SetAndWait"
  :args ((request-id u32) (min "nn::mmnv::Setting") (max "nn::mmnv::Setting"))
  (mm-set self 0 request-id min))

(defipc-command "nn::mmnv::IRequest" 7 "Get"
  :args ((request-id u32))
  :outs ((current "nn::mmnv::Setting"))
  (setq current (mm-get self 0 request-id))
  rc-ok)

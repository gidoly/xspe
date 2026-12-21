;;;; apm.lisp - apm, apm:p and apm:am: the performance modes and the configuration of each one.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX]), which
;;;; is ported from Eden (src/core/hle/service/apm/apm_controller.cpp,
;;;; apm_controller.h):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2019 yuzu Emulator Project (GPL-2.0-or-later)
;;;;
;;;; The interfaces are declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's misc.swipc first declared them (src/os/horizon/ipc/ifaces.lisp).
;;;;
;;;;   * The manager: OpenSession gives an ISession. GetPerformanceMode is
;;;;     Boost (1) in the dock and Normal (0) in handheld mode, as am says.
;;;;   * The session: each mode (Normal 0, Boost 1) keeps the configuration
;;;;     that a session or am's SetCpuBoostMode last set, Config7
;;;;     (0x00020003) at first. A configuration that nn::apm does not have,
;;;;     or a mode past Boost, is not kept, and the log says so.
;;;;   * am's SetCpuBoostMode (am.lisp): Normal, FastLoad and the third mode
;;;;     give Boost mode Config7, Config13 and Config15.

(in-package :os.horizon.service)

(defconstant apm-configuration #x00020003)        ; Config7, the default of both modes
(defconstant apm-modes 2)                          ; nn::apm::PerformanceMode: Normal, Boost

(declaim (type (simple-array (unsigned-byte 32) (16)) *apm-known*)
         (type (simple-array (unsigned-byte 32) (3)) *apm-boosted*)
         (type (simple-array (unsigned-byte 32) (2)) *apm-config*))
;; nn::apm's sixteen configurations, Config1 to Config16: a clock setting for the CPU, GPU and memory
(defparameter *apm-known*
  (make-array 16 :element-type '(unsigned-byte 32)
                 :initial-contents '(#x00010000 #x00010001 #x00010002 #x00020000 #x00020001 #x00020002
                                     #x00020003 #x00020004 #x00020005 #x00020006 #x92220007 #x92220008
                                     #x92220009 #x9222000A #x9222000B #x9222000C)))
;; nn::oe::CpuBoostMode's Boost mode configurations: Config7, Config13, Config15
(defparameter *apm-boosted*
  (make-array 3 :element-type '(unsigned-byte 32) :initial-contents '(#x00020003 #x92220009 #x9222000B)))
(defparameter *apm-config* (make-array 2 :element-type '(unsigned-byte 32) :initial-element apm-configuration))

;; apm's part of SERVICES-RESET (hooks.lisp)
(defun apm-reset ()
  (dotimes (i apm-modes) (setf (aref *apm-config* i) apm-configuration))
  nil)

(defun apm-configuration-of (mode)
  "the configuration of MODE, or Config7 for a mode past Boost"
  (declare (type (unsigned-byte 32) mode))
  (if (< mode apm-modes) (aref *apm-config* mode) apm-configuration))

(defun apm-known-p (config)
  (declare (type (unsigned-byte 32) config))
  (dotimes (i 16 nil)
    (when (= (aref *apm-known* i) config) (return t))))

(defun apm-set-configuration (mode config)
  "CONFIG kept for MODE when both are nn::apm's; else nothing changes"
  (declare (type (unsigned-byte 32) mode config))
  (if (and (< mode apm-modes) (apm-known-p config))
      (setf (aref *apm-config* mode) config)
      (ipc-say 1 "apm: performance configuration " (hex config 8) " for mode " (udec mode) " is not one, kept "
               (hex (apm-configuration-of mode) 8)))
  nil)

(defun apm-cpu-boost (boost)
  "am's SetCpuBoostMode BOOST: Boost mode's configuration"
  (declare (type (unsigned-byte 32) boost))
  (if (< boost 3)
      (apm-set-configuration 1 (aref *apm-boosted* boost))
      (ipc-say 1 "apm: CPU boost mode " (udec boost) " is not one, Boost mode kept at "
               (hex (apm-configuration-of 1) 8)))
  nil)

(defipc-command "nn::apm::IManager" 0 "OpenSession"
  :out-objects ((session "nn::apm::ISession"))
  (let ((o (obj-new (iface-of "nn::apm::ISession") (aref *obj-name* self))))
    (declare (type (unsigned-byte 32) o))
    (if (= o obj-max) rc-out-of-handles (progn (setq session (+ o 1)) rc-ok))))

(defipc-command "nn::apm::IManager" 1 "GetPerformanceMode"
  :outs ((mode "nn::apm::PerformanceMode"))
  (setq mode *am-docked*) rc-ok)

;; UNVERIFIED: CPU overclock disabled by default
(defipc-command "nn::apm::IManager" 6 "IsCpuOverclockEnabled"
  :outs ((enabled b8))
  (setq enabled 0) rc-ok)

(defipc-command "nn::apm::ISession" 0 "SetPerformanceConfiguration"
  :args ((mode "nn::apm::PerformanceMode") (config "nn::apm::PerformanceConfiguration"))
  (apm-set-configuration (ldb (byte 32 0) mode) config) rc-ok)

(defipc-command "nn::apm::ISession" 1 "GetPerformanceConfiguration"
  :args ((mode "nn::apm::PerformanceMode"))
  :outs ((config "nn::apm::PerformanceConfiguration"))
  (setq config (apm-configuration-of (ldb (byte 32 0) mode))) rc-ok)

;;; ---- promoted apm family commands [UNVERIFIED] --------------------------------------------

(declaim
  (type (unsigned-byte 32) *apmsys-mode* *apm-perf-ev*)
)

(defparameter *apmsys-mode* 0)
(defparameter *apm-perf-ev* event-max)

(defun apm-extra-reset ()
  "reset apm batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *apmsys-mode* 0 *apm-perf-ev* event-max)
  nil)

(defmacro apm-give-event (out-handle slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles (progn (setq ,out-handle ,h) rc-ok)))))))

(defipc-command "nn::apm::ISystemManager" 0 "RequestPerformanceMode"
  :args ((in-raw (bytes #x4 4)))
  (setq *apmsys-mode* (wr32 in-raw)) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::apm::ISystemManager" 1 "GetPerformanceEvent"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (apm-give-event out-handle0 *apm-perf-ev*))

(defipc-command "nn::apm::ISystemManager" 2 "GetThrottlingState"
  :outs ((out-raw (bytes #x28 8)))
  (dotimes (i 5) (out-put (+ out-raw (* 8 i)) 8 0)) rc-ok)

(defipc-command "nn::apm::ISystemManager" 3 "GetLastThrottlingState"
  :outs ((out-raw (bytes #x28 8)))
  (dotimes (i 5) (out-put (+ out-raw (* 8 i)) 8 0)) rc-ok)

(defipc-command "nn::apm::ISystemManager" 4 "ClearLastThrottlingState"
  rc-ok)

(defipc-command "nn::apm::ISystemManager" 5 "LoadAndApplySettings"
  rc-ok)

(defipc-command "nn::apm::ISystemManager" 6 "SetCpuBoostMode"
  :args ((in-raw (bytes #x4 4)))
  (apm-cpu-boost (wr32 in-raw)) rc-ok)

(defipc-command "nn::apm::ISystemManager" 7 "GetCurrentPerformanceConfiguration"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (apm-configuration-of *am-docked*)) rc-ok)

(defipc-command "nn::apm::ISystemManager" 8 "GetCurrentPerformanceMode"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *am-docked*) rc-ok)

(defipc-command "nn::apm::ISession" 2 "SetCpuOverclockEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

;; UNVERIFIED: IManager throttling/config & IManagerPrivileged OpenSession promoted from stubs/apm.lisp
(defipc-interface "nn::apm::IManagerPrivileged" :prefix "apmpriv" :fallback "stub_ok")

(defipc-command "nn::apm::IManager" 2 "GetThrottlingState"
  :outs ((out-raw (bytes #x28 8)))
  (dotimes (i 5) (out-put (+ out-raw (* 8 i)) 8 0))
  rc-ok)

(defipc-command "nn::apm::IManager" 3 "GetLastThrottlingState"
  :outs ((out-raw (bytes #x28 8)))
  (dotimes (i 5) (out-put (+ out-raw (* 8 i)) 8 0))
  rc-ok)

(defipc-command "nn::apm::IManager" 4 "ClearLastThrottlingState"
  rc-ok)

(defipc-command "nn::apm::IManager" 5 "LoadAndApplySettings"
  rc-ok)

(defipc-command "nn::apm::IManager" 7 "GetCurrentPerformanceConfiguration"
  :outs ((config "nn::apm::PerformanceConfiguration"))
  (setq config (apm-configuration-of *am-docked*))
  rc-ok)

(defipc-command "nn::apm::IManagerPrivileged" 0 "OpenSession"
  :out-objects ((session "nn::apm::ISession"))
  (let ((o (obj-new (iface-of "nn::apm::ISession") (aref *obj-name* self))))
    (declare (type (unsigned-byte 32) o))
    (if (= o obj-max) rc-out-of-handles (progn (setq session (+ o 1)) rc-ok))))

;;;; pm.lisp - Horizon pm IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for pm promoted from service/stubs.

(in-package :os.horizon.service)

;;;; UNVERIFIED: HLE state and IPC handlers for pm resource limit boost/applet values without retail Switch 1 HW validation.
(declaim
  (type (unsigned-byte 64) *sh-pm-pid* *sh-pm-mem-boost*)
  (type (unsigned-byte 8) *sh-pm-maint* *sh-pm-app-thr-boost* *sh-pm-sys-thr-boost*)
  (type (unsigned-byte 32) *pm-hook-proc-ev* *pm-hook-app-ev* *pm-proc-ev*)
)

(defparameter *sh-pm-maint* 0)
(defparameter *sh-pm-pid* 1)
(defparameter *sh-pm-mem-boost* 0)
(defparameter *sh-pm-app-thr-boost* 0)
(defparameter *sh-pm-sys-thr-boost* 0)
(defparameter *pm-hook-proc-ev* event-max)
(defparameter *pm-hook-app-ev* event-max)
(defparameter *pm-proc-ev* event-max)

(defun pm-reset ()
  "reset pm batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *sh-pm-maint* 0 *sh-pm-pid* 1
        *sh-pm-mem-boost* 0 *sh-pm-app-thr-boost* 0 *sh-pm-sys-thr-boost* 0
        *pm-hook-proc-ev* event-max *pm-hook-app-ev* event-max *pm-proc-ev* event-max)
  nil)

(defmacro pm-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defipc-command "nn::pm::detail::IBootModeInterface" 1 "SetMaintenanceBoot"
  (setq *sh-pm-maint* 1) rc-ok)

(defipc-command "nn::pm::detail::IBootModeInterface" 2 "Cmd2"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pm::detail::IBootModeInterface" 3 "Cmd3"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::pm::detail::IDebugMonitorInterface" 0 "GetJitDebugProcessIdList"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pm::detail::IDebugMonitorInterface" 1 "StartProcess"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pm::detail::IDebugMonitorInterface" 2 "GetProcessId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sh-pm-pid*) rc-ok)

(defipc-command "nn::pm::detail::IDebugMonitorInterface" 3 "HookToCreateProcess"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (pm-give-event *pm-hook-proc-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::pm::detail::IDebugMonitorInterface" 4 "GetApplicationProcessId"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sh-pm-pid*) rc-ok)

(defipc-command "nn::pm::detail::IDebugMonitorInterface" 5 "HookToCreateApplicationProcess"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (pm-give-event *pm-hook-app-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::pm::detail::IInformationInterface" 1 "GetAppletCurrentResourceLimitValues"
  :outs ((out-raw (bytes #x18 8)))
  ;; ResourceLimitValues: physical_memory (u64), thread_count (u32), event_count (u32),
  ;; transfer_memory_count (u32), session_count (u32) — synthetic UNVERIFIED applet limits.
  (sysh-zero-out out-raw 24)
  (out-put out-raw 8 #x20000000)
  (out-put (+ out-raw 8) 4 96)
  (out-put (+ out-raw 12) 4 64)
  (out-put (+ out-raw 16) 4 64)
  (out-put (+ out-raw 20) 4 64)
  rc-ok)

(defipc-command "nn::pm::detail::IInformationInterface" 2 "GetAppletPeakResourceLimitValues"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24)
  (out-put out-raw 8 #x20000000)
  (out-put (+ out-raw 8) 4 96)
  (out-put (+ out-raw 12) 4 64)
  (out-put (+ out-raw 16) 4 64)
  (out-put (+ out-raw 20) 4 64)
  rc-ok)

(defipc-command "nn::pm::detail::IShellInterface" 0 "LaunchProgram"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x8 8)))
  (setq *sh-pm-pid* (+ *sh-pm-pid* 1)) (out-put out-raw 8 *sh-pm-pid*) rc-ok)

(defipc-command "nn::pm::detail::IShellInterface" 1 "TerminateProcess"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pm::detail::IShellInterface" 2 "TerminateProgram"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pm::detail::IShellInterface" 3 "GetProcessEventHandle"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (pm-give-event *pm-proc-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::pm::detail::IShellInterface" 4 "GetProcessEventInfo"
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 8 *sh-pm-pid*) (out-put (+ out-raw 8) 8 0) rc-ok)

(defipc-command "nn::pm::detail::IShellInterface" 5 "NotifyBootFinished"
  rc-ok)

(defipc-command "nn::pm::detail::IShellInterface" 6 "GetApplicationProcessIdForShell"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sh-pm-pid*) rc-ok)

(defipc-command "nn::pm::detail::IShellInterface" 7 "BoostSystemMemoryResourceLimit"
  :args ((in-raw (bytes #x8 8)))
  (setq *sh-pm-mem-boost* (wr64 in-raw))
  rc-ok)

(defipc-command "nn::pm::detail::IShellInterface" 8 "BoostApplicationThreadResourceLimit"
  (setq *sh-pm-app-thr-boost* 1)
  rc-ok)

(defipc-command "nn::pm::detail::IShellInterface" 9 "GetBootFinishedEventHandle"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::pm::detail::IShellInterface" 10 "BoostSystemThreadResourceLimit"
  (setq *sh-pm-sys-thr-boost* 1)
  rc-ok)

(defipc-command "nn::pm::detail::IShellInterface" 12 "GetProcessId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sh-pm-pid*) rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::pm::detail::IBootModeInterface" 0 "GetBootMode"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-pm-maint*)
  rc-ok)

(defipc-command "nn::pm::detail::IInformationInterface" 0 "GetProgramId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *npdm-title*)
  rc-ok)

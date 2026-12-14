;;;; pm.lisp - Horizon pm IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for pm promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 64) *sh-pm-pid*)
  (type (unsigned-byte 8) *sh-pm-maint*)
)

(defparameter *sh-pm-maint* 0)
(defparameter *sh-pm-pid* 1)

(defun pm-reset ()
  "reset pm batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *sh-pm-maint* 0 *sh-pm-pid* 1)
  nil)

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
  (sysmisc-event out-handle0 0))

(defipc-command "nn::pm::detail::IDebugMonitorInterface" 4 "GetApplicationProcessId"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sh-pm-pid*) rc-ok)

(defipc-command "nn::pm::detail::IDebugMonitorInterface" 5 "HookToCreateApplicationProcess"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::pm::detail::IInformationInterface" 1 "GetAppletCurrentResourceLimitValues"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::pm::detail::IInformationInterface" 2 "GetAppletPeakResourceLimitValues"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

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
  (sysmisc-event out-handle0 0))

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
  rc-ok)

(defipc-command "nn::pm::detail::IShellInterface" 8 "BoostApplicationThreadResourceLimit"
  rc-ok)

(defipc-command "nn::pm::detail::IShellInterface" 9 "GetBootFinishedEventHandle"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::pm::detail::IShellInterface" 10 "BoostSystemThreadResourceLimit"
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

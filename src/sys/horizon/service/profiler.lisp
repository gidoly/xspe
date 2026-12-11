;;;; profiler.lisp - Horizon profiler IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for profiler promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::profiler::IProfiler" 0 "GetSystemEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::profiler::IProfiler" 1 "StartSignalingEvent"
  rc-ok)

(defipc-command "nn::profiler::IProfiler" 2 "StopSignalingEvent"
  rc-ok)

;;;; htc.lisp - Horizon htc IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for htc promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::htc::tenv::IService" 0 "GetVariable"
  rc-ok)

(defipc-command "nn::htc::tenv::IService" 1 "GetVariableLength"
  rc-ok)

(defipc-command "nn::htc::tenv::IService" 2 "WaitUntilVariableAvailable"
  rc-ok)

(defipc-command "nn::htc::tenv::IServiceManager" 0 "GetServiceInterface"
  :out-objects ((out-obj0 "nn::htc::tenv::IService"))
  (sysmisc-give out-obj0 "nn::htc::tenv::IService"))

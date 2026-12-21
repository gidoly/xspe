;;;; sprofile.lisp - Horizon sprofile IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for sprofile promoted from service/stubs.

(in-package :os.horizon.service)

(declaim (type (unsigned-byte 32) *sprof-ev*))
(defparameter *sprof-ev* event-max)

(defun sprofile-reset ()
  "reset sprofile HLE state at boot (services-reset, hooks.lisp)"
  (setq *sprof-ev* event-max)
  nil)

(defipc-interface "nn::sprofile::srv::IBgAgentContoller" :prefix "sprof-bga" :fallback "stub_ok")
(defipc-interface "nn::sprofile::srv::IProfileControllerForDebug" :prefix "sprof-dbg" :fallback "stub_ok")
(defipc-interface "nn::sprofile::srv::IProfileImporter" :prefix "sprof-imp" :fallback "stub_ok")
(defipc-interface "nn::sprofile::srv::IProfileReader" :prefix "sprof-rdr" :fallback "stub_ok")
(defipc-interface "nn::sprofile::srv::IProfileUpdateObserver" :prefix "sprof-obs" :fallback "stub_ok")
(defipc-interface "nn::sprofile::srv::ISProfileBgAgentForSystemProcess" :prefix "sprof-bgsp" :services ("spbg:sp") :fallback "stub_ok")
(defipc-interface "nn::sprofile::srv::ISprofileServiceForBgAgent" :prefix "sprof-bg" :fallback "stub_ok")
(defipc-interface "nn::sprofile::srv::ISprofileServiceForSystemProcess" :prefix "sprof-sys" :fallback "stub_ok")

(defipc-command "nn::sprofile::srv::IBgAgentContoller" 100 "RequestDefaultProfileDownload"
  rc-ok)

(defipc-command "nn::sprofile::srv::IProfileControllerForDebug" 2000 "Reset"
  rc-ok)

(defipc-command "nn::sprofile::srv::IProfileControllerForDebug" 2001 "GetRaw"
  :args ((in-raw (bytes #xE 2)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::sprofile::srv::IProfileImporter" 0 "ImportData"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::sprofile::srv::IProfileImporter" 1 "Commit"
  (when (< *sprof-ev* event-max) (event-signal *sprof-ev*))
  rc-ok)

(defipc-command "nn::sprofile::srv::IProfileImporter" 2 "ImportMetadata"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::sprofile::srv::IProfileReader" 0 "GetSigned64"
  :args ((in-raw (bytes #xE 2)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::sprofile::srv::IProfileReader" 1 "GetUnsigned64"
  :args ((in-raw (bytes #xE 2)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::sprofile::srv::IProfileReader" 2 "GetSigned32"
  :args ((in-raw (bytes #xE 2)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::sprofile::srv::IProfileReader" 3 "GetUnsigned32"
  :args ((in-raw (bytes #xE 2)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::sprofile::srv::IProfileReader" 4 "GetByte"
  :args ((in-raw (bytes #xE 2)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::sprofile::srv::IProfileUpdateObserver" 0 "Listen"
  :args ((in-raw (bytes #x7 1)))
  rc-ok)

(defipc-command "nn::sprofile::srv::IProfileUpdateObserver" 1 "Unlisten"
  :args ((in-raw (bytes #x7 1)))
  rc-ok)

(defipc-command "nn::sprofile::srv::IProfileUpdateObserver" 2 "GetEvent"
  :out-handles ((out-handle0 copy))
  (when (= *sprof-ev* event-max) (setq *sprof-ev* (event-new 0)))
  (if (= *sprof-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *sprof-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::sprofile::srv::ISProfileBgAgentForSystemProcess" 100 "OpenBgAgentController"
  :out-objects ((out-obj0 "nn::sprofile::srv::IBgAgentContoller"))
  (sysmisc-give out-obj0 "nn::sprofile::srv::IBgAgentContoller"))

(defipc-command "nn::sprofile::srv::ISprofileServiceForBgAgent" 100 "OpenProfileImporter"
  :out-objects ((out-obj0 "nn::sprofile::srv::IProfileImporter"))
  (sysmisc-give out-obj0 "nn::sprofile::srv::IProfileImporter"))

(defipc-command "nn::sprofile::srv::ISprofileServiceForBgAgent" 200 "ReadMetadata"
  :buffers ((buf0 #x15) (buf1 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::sprofile::srv::ISprofileServiceForBgAgent" 201 "IsUpdateNeeded"
  :args ((in-raw (bytes #x7 1)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::sprofile::srv::ISprofileServiceForBgAgent" 2000 "Reset"
  rc-ok)

(defipc-command "nn::sprofile::srv::ISprofileServiceForSystemProcess" 100 "OpenProfileReader"
  :out-objects ((out-obj0 "nn::sprofile::srv::IProfileReader"))
  (sysmisc-give out-obj0 "nn::sprofile::srv::IProfileReader"))

(defipc-command "nn::sprofile::srv::ISprofileServiceForSystemProcess" 101 "OpenProfileUpdateObserver"
  :out-objects ((out-obj0 "nn::sprofile::srv::IProfileUpdateObserver"))
  (sysmisc-give out-obj0 "nn::sprofile::srv::IProfileUpdateObserver"))

(defipc-command "nn::sprofile::srv::ISprofileServiceForSystemProcess" 900 "OpenProfileControllerForDebug"
  :out-objects ((out-obj0 "nn::sprofile::srv::IProfileControllerForDebug"))
  (sysmisc-give out-obj0 "nn::sprofile::srv::IProfileControllerForDebug"))

;;;; lr.lisp - Horizon lr IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for lr promoted from service/stubs.

(in-package :sys.horizon.service)

(declaim
  (type (unsigned-byte 8) *sh-lr-enabled*)
)

(defparameter *sh-lr-enabled* 1)

(defun lr-reset ()
  "reset lr batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *sh-lr-enabled* 1)
  nil)

(defipc-command "nn::lr::IAddOnContentLocationResolver" 0 "ResolveAddOnContentPath"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lr::IAddOnContentLocationResolver" 1 "RegisterAddOnContentStorage"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::lr::IAddOnContentLocationResolver" 2 "UnregisterAllAddOnContentPath"
  rc-ok)

(defipc-command "nn::lr::IAddOnContentLocationResolver" 3 "RefreshApplicationAddOnContent"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::lr::IAddOnContentLocationResolver" 4 "UnregisterApplicationAddOnContent"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::lr::IAddOnContentLocationResolver" 5 "GetRegisteredAddOnContentPaths"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x16) (buf1 #x16))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::lr::IAddOnContentLocationResolver" 6 "RegisterAddOnContentPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::lr::IAddOnContentLocationResolver" 7 "RegisterAddOnContentPaths"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x15) (buf1 #x15))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 0 "ResolveProgramPath"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lr::ILocationResolver" 1 "RedirectProgramPath"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 2 "ResolveApplicationControlPath"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lr::ILocationResolver" 3 "ResolveApplicationHtmlDocumentPath"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lr::ILocationResolver" 4 "ResolveDataPath"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lr::ILocationResolver" 5 "RedirectApplicationControlPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 6 "RedirectApplicationHtmlDocumentPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 7 "ResolveApplicationLegalInformationPath"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lr::ILocationResolver" 8 "RedirectApplicationLegalInformationPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 9 "Refresh"
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 10 "RedirectApplicationProgramPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 11 "ClearApplicationRedirection"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 12 "EraseProgramRedirection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 13 "EraseApplicationControlRedirection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 14 "EraseApplicationHtmlDocumentRedirection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 15 "EraseApplicationLegalInformationRedirection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 16 "ResolveProgramPathForDebug"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lr::ILocationResolver" 17 "RedirectProgramPathForDebug"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 18 "RedirectApplicationProgramPathForDebug"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 19 "EraseProgramRedirectionForDebug"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 20 "Disable"
  rc-ok)

(defipc-command "nn::lr::ILocationResolverManager" 2 "RefreshLocationResolver"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::lr::ILocationResolverManager" 4 "SetEnabled"
  :buffers ((buf0 #x5))
  (when (and (/= buf0 0) (>= buf0-size 1)) (setq *sh-lr-enabled* (if (/= (wr8 buf0) 0) 1 0))) rc-ok)

(defipc-command "nn::lr::IRegisteredLocationResolver" 0 "ResolveProgramPath_2"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lr::IRegisteredLocationResolver" 1 "RegisterProgramPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::lr::IRegisteredLocationResolver" 2 "UnregisterProgramPath"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::lr::IRegisteredLocationResolver" 3 "RedirectProgramPath_2"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::lr::IRegisteredLocationResolver" 4 "ResolveHtmlDocumentPath"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lr::IRegisteredLocationResolver" 5 "RegisterHtmlDocumentPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::lr::IRegisteredLocationResolver" 6 "UnregisterHtmlDocumentPath"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::lr::IRegisteredLocationResolver" 7 "RedirectHtmlDocumentPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::lr::IRegisteredLocationResolver" 8 "Refresh_2"
  rc-ok)

(defipc-command "nn::lr::IRegisteredLocationResolver" 9 "RefreshExcluding"
  :buffers ((buf0 #x5))
  rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::lr::ILocationResolverManager" 0 "OpenLocationResolver"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::lr::ILocationResolver"))
  (misc-give out-obj0 "nn::lr::ILocationResolver"))

(defipc-command "nn::lr::ILocationResolverManager" 1 "OpenRegisteredLocationResolver"
  :out-objects ((out-obj0 "nn::lr::IRegisteredLocationResolver"))
  (misc-give out-obj0 "nn::lr::IRegisteredLocationResolver"))

(defipc-command "nn::lr::ILocationResolverManager" 3 "OpenAddOnContentLocationResolver"
  :out-objects ((out-obj0 "nn::lr::IAddOnContentLocationResolver"))
  (misc-give out-obj0 "nn::lr::IAddOnContentLocationResolver"))

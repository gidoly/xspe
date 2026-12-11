;;;; err.lisp - Horizon err IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for err promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::err::context::IReaderForSystem" 0 "GetContextInfo"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 8 0) (out-put (+ out-raw 8) 8 0) rc-ok)

(defipc-command "nn::err::context::IReaderForSystem" 1 "PullContext"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #xC 4)))
  (sysmisc-zero-buf buf0 buf0-size)
  (out-put out-raw 8 0) (out-put (+ out-raw 8) 4 0) rc-ok)

(defipc-command "nn::err::context::IReaderForSystem" 2 "ListContextDescriptorWithResultForDebug"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size)
  (out-put out-raw 8 0) rc-ok)

(defipc-command "nn::err::context::IWriterForSystem" 0 "CreateContextRegistrar"
  :out-objects ((out-obj0 "nn::err::context::IContextRegistrar"))
  (sysmisc-give out-obj0 "nn::err::context::IContextRegistrar"))

(defipc-command "nn::err::context::IWriterForSystem" 1 "CommitContext"
  :args ((in-raw (bytes #xC 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::err::context::IWriterForSystem" 2 "RemoveContext"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::err::context::IContextRegistrar" 0 "Complete"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::err::context::IWriterForApplication" 1 "CommitContext"
  :args ((in-raw (bytes #xC 4)))
  :buffers ((buf0 #x5))
  rc-ok)

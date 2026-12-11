;;;; ectx.lisp - ectx:aw: error context registrar for applications.

;;;; SPDX-License-Identifier: GPL-3.0-or-later

;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX])

;;;; CreateContextRegistrar gives an IContextRegistrar.


(in-package :sys.horizon.service)


(defipc-command "nn::err::context::IWriterForApplication" 0 "CreateContextRegistrar"
  :out-objects ((registrar "nn::err::context::IContextRegistrar"))
  (misc-give registrar "nn::err::context::IContextRegistrar"))

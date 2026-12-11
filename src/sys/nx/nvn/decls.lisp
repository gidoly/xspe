;;;; decls.lisp - the NVN functions with no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; Each function a DEFHOOK with no body (src/sys/horizon/nn/hook.lisp): its prototype, and the versions it holds for; its own
;;;; code runs. First taken from ScarletNX's src/nx/gpu/nvn/nvn.hook ([SCARLETNX]).

(in-package :sys.nx.nvn)

(defhook nvn-sync-get-nv-rm-sync-nvx "nvnSyncGetNvRmSyncNVX"
  :family sync :ret :bool :args ((s :addr) (nvrm :addr)))

(defhook nvn-sync-initialize-from-nv-rm-sync-nvx "nvnSyncInitializeFromNvRmSyncNVX"
  :family sync :ret :bool :args ((s :addr) (d :addr) (nvrm :addr)))

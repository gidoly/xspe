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

;; 11-argument HDR display metadata hooks stay declared here until nn/dispatch.lisp handles :stack args.
(defhook nvn-window-builder-get-hdr-display-metadata "nvnWindowBuilderGetHdrDisplayMetadata"
  :family window :ret :void :args ((b :addr) (rx :addr) (ry :addr) (gx :addr) (gy :addr) (bx :addr) (by :addr) (wx :addr) (wy :addr) (min :addr) (max :addr)))

(defhook nvn-window-builder-set-hdr-display-metadata "nvnWindowBuilderSetHdrDisplayMetadata"
  :family window :ret :void :args ((b :addr) (rx :f32) (ry :f32) (gx :f32) (gy :f32) (bx :f32) (by :f32) (wx :f32) (wy :f32) (min :f32) (max :f32)))

(defhook nvn-window-get-hdr-display-metadata "nvnWindowGetHdrDisplayMetadata"
  :family window :ret :void :args ((w :addr) (rx :addr) (ry :addr) (gx :addr) (gy :addr) (bx :addr) (by :addr) (wx :addr) (wy :addr) (min :addr) (max :addr)))

(defhook nvn-window-set-hdr-display-metadata "nvnWindowSetHdrDisplayMetadata"
  :family window :ret :void :args ((w :addr) (rx :f32) (ry :f32) (gx :f32) (gy :f32) (bx :f32) (by :f32) (wx :f32) (wy :f32) (min :f32) (max :f32)))

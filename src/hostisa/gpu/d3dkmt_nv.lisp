;;;; d3dkmt_nv.lisp - the Windows NVIDIA D3DKMT host (XSPE_GPU=d3dkmt_nv) as a hostisa table: declared only.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; docs/hostisa.md. The Windows WDDM D3DKMT wire ABI and NVIDIA nvlddmkm.sys / RM escape definitions live in
;;;; src/hostisa/d3dkmt/{wddm,nv}.lisp (tools/ctil/resolute/{d3dkmt,d3dkmt_nv}). This file gives the frame
;;;; scheduler its hostisa row: query, escape and submit commands over WDDM adapter/device/context handles;
;;;; declared only (not measured, and the presenter still shows pictures on the platform's screen for now).

(in-package :isel)

(defhostisa d3dkmt-nv
  :row ("XSPE_GPU" "d3dkmt_nv")
  :clock :monotonic
  :resources ((adapter :surface) (device :queue) (context :queue) (fence :slots 2))
  :sources ((gpu :kind :fence)))

(defhostcmd d3dkmt-nv query-adapter-info :kind :sync :on :cpu :reads (adapter))
(defhostcmd d3dkmt-nv escape :kind :sync :on :cpu :reads (adapter device))
(defhostcmd d3dkmt-nv submit-command :kind :issue :on :cpu :operands ((context :slot)) :writes (device) :gives done)
(defhostcmd d3dkmt-nv wait-sync :kind :wait :on :gpu :takes done)

;;;; tc.lisp - Horizon tc IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for tc promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::tc::IManager" 1 "GetThermalEvent"
  rc-ok)

(defipc-command "nn::tc::IManager" 2 "IsActionAllowed"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::tc::IManager" 3 "EnableVirtualTemperature"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-tc-virt-en* 1) rc-ok)

(defipc-command "nn::tc::IManager" 4 "DisableVirtualTemperature"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-tc-virt-en* 0) rc-ok)

(defipc-command "nn::tc::IManager" 5 "SetVirtualTemperature"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-tc-virt-temp* (wr32 (+ in-raw 4))) rc-ok)

(defipc-command "nn::tc::IManager" 6 "EnableFanControl"
  (setq *tc-fan-ctrl* 1) rc-ok)

(defipc-command "nn::tc::IManager" 7 "DisableFanControl"
  (setq *tc-fan-ctrl* 0) rc-ok)

(defipc-command "nn::tc::IManager" 10 "LoadAndApplySettings"
  rc-ok)

(defipc-command "nn::tc::IManager" 11 "Cmd11"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::tc::IManager" 12 "Cmd12"
  :outs ((out-raw (bytes #x20 8)))
  (sysg-zero-out out-raw 32)
  rc-ok)

(defipc-command "nn::tc::IManager" 13 "Cmd13"
  :outs ((out-raw (bytes #x70 8)))
  (sysg-zero-out out-raw 112)
  rc-ok)

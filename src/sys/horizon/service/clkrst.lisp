;;;; clkrst.lisp - Horizon clkrst IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for clkrst promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::clkrst::IArbitrationManager" 0 "ReleaseControl_2"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstManager" 1 "GetTemperatureThresholds"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::clkrst::IClkrstManager" 2 "NotifyTemperature"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstManager" 3 "GetClkrstStateTable"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::clkrst::IClkrstManager" 4 "GetClkrstStateTableUpdateEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::clkrst::IClkrstManager" 5 "GetClkrstStateTableCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::clkrst::IClkrstManager" 6 "PrintClockTree"
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 2 "AssertReset"
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 3 "DeassertReset"
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 4 "EnablePower"
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 5 "DisablePower"
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 9 "SetMinimumVoltageClockRate"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 10 "GetPossibleClockRates"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 11 "GetDvfsTable"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22) (buf1 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 12 "IsParentClock"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 13 "SetParentClock"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 14 "Cmd14"
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 15 "Cmd15"
  rc-ok)

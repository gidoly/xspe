;;;; otp24.lisp - Erlang/OTP 24 BEAM model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.beam)

(defbeammodel otp24
  :doc "Erlang/OTP 24 BEAM register VM"
  :features (:float :maps :tuples :lists :guards)
  :otp-release 24)

;;;; otp27.lisp - Erlang/OTP 27 BEAM model (default).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.beam)

(defbeammodel otp27
  :doc "Erlang/OTP 27 BEAM register VM"
  :features (:float :maps :tuples :lists :guards :otp27)
  :otp-release 27)

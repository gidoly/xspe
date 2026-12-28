;;;; a64hle.lisp - minimal :hle build model for A64 FastMem tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defmodel build :family build :role :build :machine :nx :cpu :a57 :mode :hle :features (:hle))

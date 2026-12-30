;;;; a64space37.lisp - :hle build model with a narrower 37-bit guest address space.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defmodel build :family build :role :build :machine :nx :cpu :a57 :mode :hle :features (:hle) :guest-space-bits 37)

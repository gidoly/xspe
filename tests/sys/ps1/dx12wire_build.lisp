;;;; dx12wire_build.lisp - Direct3D 12 build model for ps1_dx12 (exercises :gpu-dx12 wiring in show.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defmodel build :family build :role :build :machine :ps1 :mode :hle
  :platform :unix :picture-pixels 524288 :features (:gpu-dx12))

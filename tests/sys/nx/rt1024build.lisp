;;;; rt1024build.lisp - build model with :rt-targets 1024 for nx_gpuown_wb, matching src/sys/nx/machine.cmake.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :core)
(defmodel build :family build :role :build :machine :nx :mode :hle :rt-targets 1024 :features ())

;;;; llemodel.lisp - a build model with the switch devices, as an lle build has it, for sm53_lle.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after the core and before SM53, so that SM53's bodies expand as
;;;; in an lle build (cmake/switch.cmake: devices is on in lle only).

(in-package :core)

(defmodel build :family build :role :build :machine :nx :mode :lle :features (:devices))

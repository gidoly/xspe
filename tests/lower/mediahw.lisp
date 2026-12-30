;;;; mediahw.lisp - build feature stub enabling :media-hw for hybrid HW + Lisp fallback media tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
(in-package :core)
(defmodel build :family build :role :build :features (:media-hw))

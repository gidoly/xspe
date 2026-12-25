;;;; package.lisp - the GUI.UI package: xmb's logic in the static subset, lowered by ctil (README.md "The Lisp UI")
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :gui.ui
  (:use :cl :core)
  (:export #:ed-next #:+ed-clamp+ #:+ed-round+ #:+ed-toggle+
           #:+pace-front+ #:+pace-back+ #:+pace-minimised+
           #:pace-refresh-usec #:pace-is-slow #:pace-min-gap-usec
           #:pace-wave-gap-usec #:pace-step-gap-usec))

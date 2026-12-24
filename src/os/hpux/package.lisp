;;;; package.lisp - OS.HPUX, and a package for each processor's system (its calls' table).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :os.hpux
  (:use :cl :core :lib :os.unix))

(defpackage :os.hpux.pa32 (:use :cl :core :lib :os.unix))
(defpackage :os.hpux.ia64 (:use :cl :core :lib :os.unix))

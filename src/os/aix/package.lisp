;;;; package.lisp - OS.AIX, and a package for each process model's system (its calls' table).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :os.aix
  (:use :cl :core :lib :os.unix))

(defpackage :os.aix.ppc32 (:use :cl :core :lib :os.unix))
(defpackage :os.aix.ppc64 (:use :cl :core :lib :os.unix))

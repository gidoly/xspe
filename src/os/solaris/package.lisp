;;;; package.lisp - OS.SOLARIS, and a package for each ISA's system (its calls' table).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :os.solaris
  (:use :cl :core :lib :os.unix))

(defpackage :os.solaris.amd64 (:use :cl :core :lib :os.unix))
(defpackage :os.solaris.sparc (:use :cl :core :lib :os.unix))

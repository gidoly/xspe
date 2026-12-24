;;;; package.lisp - OS.SYSV, and a package for each processor supplement's system (its calls' table).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :os.sysv
  (:use :cl :core :lib :os.unix))

(defpackage :os.sysv.i386 (:use :cl :core :lib :os.unix))
(defpackage :os.sysv.mips (:use :cl :core :lib :os.unix))

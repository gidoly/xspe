;;;; model/octeon.lisp - Cavium/Marvell Octeon (cnMIPS64r2) model descriptor.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.mips)

(defmodel octeon :family mips
  :doc "Cavium/Marvell Octeon (cnMIPS64r2): MIPS64 Release 2 + Octeon/Octeon+/Octeon2 extensions, big-endian"
  :level 3
  :xlen 64
  :endian :big
  :features (:octeon :octeonp :octeon2))

(defisa octeon :width 32 :endian :big :state mips :doc "MIPS, the model octeon")

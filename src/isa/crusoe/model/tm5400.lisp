;;;; tm5400.lisp - Transmeta Crusoe TM5400 VLIW model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crusoe)

(defmodel tm5400 :family crusoe :isa crusoe
  :doc "Transmeta Crusoe TM5400 VLIW core: 64/128-bit molecules, 64 working+shadow GPRs, gated store buffer"
  :features (:base :vliw-128 :shadow-commit :gated-sb :tm5400))

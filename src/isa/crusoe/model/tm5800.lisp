;;;; tm5800.lisp - Transmeta Crusoe TM5800 VLIW model.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crusoe)

(defmodel tm5800 :family crusoe :isa crusoe
  :doc "Transmeta Crusoe TM5800 VLIW core (CMS 4.x): 64/128-bit molecules, 64 working+shadow GPRs, gated store buffer"
  :features (:base :vliw-128 :shadow-commit :gated-sb :tm5800))

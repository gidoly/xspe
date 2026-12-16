;;;; tm5900.lisp - Transmeta Crusoe TM5900 VLIW model (CMS 4.x hardware reference).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.crusoe)

(defmodel tm5900 :family crusoe :isa crusoe
  :doc "Transmeta Crusoe TM5900 (CMS 4.x hardware-measured reference in [BF-INSIDE]): 64/128-bit VLIW molecules, 64 working+shadow GPRs, gated store buffer"
  :features (:base :vliw-128 :shadow-commit :gated-sb :tm5900))

;;;; src/isa/ceva/model/cevax.lisp
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.ceva)

(defconstant +cevax-version+ #x4500131F)

(defparameter *ceva-model-features* '(:cevax :vliw :dual-vu :cpm-dma :bkrep :line-rev))

(defun ceva-model-has (feat)
  "Return non-NIL if the active CEVA model provides FEAT."
  (not (null (member feat *ceva-model-features*))))

(defmodel cevax
  :family ceva
  :isa ceva
  :doc "CEVA-X DSP (DJI Sparrow 2: 16-byte line-reversed VLIW cell stream, dual 64-byte vector units, CPM DMA)"
  :endian :little
  :features (:cevax :vliw :dual-vu :cpm-dma :bkrep :line-rev)
  :undescribed ())

(defisa ceva
  :width 16
  :endian :little
  :state cevax
  :doc "CEVA-X DSP (1-to-4-cell little-endian instructions with F8xx 32-bit extension prefix)")

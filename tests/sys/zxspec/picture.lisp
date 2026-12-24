;;;; picture.lisp - random states of the ZX Spectrum's picture (tests/grv/picstates.lisp), written through the bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;; given: *zx-palette* FFFFFF: the colours are constants, not state
;; given: *ula-border* F8: three bits of port FEh
;; equal: 32 as 33 in (wrap 32 (- (reg x) 32)): the wrapped places of the border are only asked whether they are 256 or more
;; equal: 32 as 33 in (wrap 32 (- (reg y) 24)): the wrapped lines of the border are only asked whether they are 192 or more
;; equal: #x40 as 65 in (ash (logand a #x40) -3): the shift drops bit 0

(in-package :sys.zxspec)

(defun picture-write (at v) (declare (type u32 at v)) (isa.z80::z80-bus-write8 (wrap 16 (+ #x4000 at)) (logand v 255)) nil)
(defun picture-border () (isa.z80::z80-io-write8 #x00FE (logand (random-bits) 7)) nil)

(define-picture-states zx-picture-state
  :size (320 240) :states 12
  :state ((k)
          (dotimes (i 6912) (picture-write i (random-bits)))
          (picture-border)
          (setq *frames* (random-bits)))
  :line ((y)
         (case (random-below 12)
           (0 (picture-border))
           (1 (dotimes (i 32) (picture-write (random-below 6912) (random-bits))))
           ;; a byte of this line's own cells and one of a line above, in the pages that lines before have seen
           (2 (let ((py (wrap 32 (- y 24))))
                (declare (type u32 py))
                (when (< py 192)
                  (dotimes (i 8)
                    (picture-write (+ #x1800 (* 32 (ash py -3)) (random-below 32)) (random-bits))
                    (picture-write (+ (ash (logand py #xC0) 5) (ash (logand py 7) 8) (random-below 256)) (random-bits))))))
           (3 (setq *frames* (wrap 64 (+ *frames* 16))))
           (t nil))
         ;; the scanlines on both sides of the picture make no line of it
         (when (= y 0) (ula-render-line 39))
         (ula-render-line (+ 40 y))
         (when (= y 239) (ula-render-line 280)))
  :pixel ((x y) (screen-pixel x y)))

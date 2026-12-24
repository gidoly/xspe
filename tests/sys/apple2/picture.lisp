;;;; picture.lisp - random states of the Apple II's picture (tests/grv/picstates.lisp), written through the bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;; given: *sw-page2* FE: a soft switch is 0 or 1
;; given: *a2-lores-rgb* FFFFFF: the colours are constants, not state
;; equal: 9363 as 9364 in (ash (* (reg x) 9363) -16): both are x / 7 for the 280 dots of a line
;; equal: 16 as 17 in (wrap 16 (+ (text-line (reg page) (reg y)) (col))): no address of text is past 64K
;; equal: 16 as 17 in (wrap 16 (+ (hires-line (reg page) (reg y)) (col))): no address of hi-res is past 64K
;; equal: #x3E as 63 in (logand (ash bits 1) #x3E): a number doubled has its bit 0 clear
;; equal: #xFF as 254 in (logand (ash d 1) #xFF): a number doubled has its bit 0 clear
;; equal: #x7F as 126 in (logand d #x7F): the dot to the right is bit 1 or higher

(in-package :sys.apple2)

(defun picture-switch (n) "soft switch C050h + N" (declare (type u32 n)) (apple2-read8 (wrap 16 (+ #xC050 n))) nil)
(defun picture-fill (from count)
  (declare (type u32 from count))
  (dotimes (i count) (apple2-write8 (wrap 16 (+ from i)) (logand (random-bits) 255)))
  nil)

(define-picture-states a2-picture
  :size (280 192) :states 12
  :state ((k)
          (picture-fill #x400 #x800)
          (picture-fill #x2000 #x4000)
          (picture-switch (random-below 2))
          (picture-switch (+ 2 (random-below 2)))
          (picture-switch (+ 4 (random-below 2)))
          (picture-switch (+ 6 (random-below 2)))
          (setq *frames* (random-bits)))
  :line ((y)
         (case (random-below 12)
           (0 (picture-switch (random-below 8)))
           (1 (picture-fill (+ #x400 (random-below #x700)) 40))
           (2 (picture-fill (+ #x2000 (random-below #x3F00)) 40))
           ;; a byte that a line above may have read, in the page of this line
           (3 (picture-fill (+ (if (= *sw-hires* 1) #x2000 #x400) (ash (logand (ash y -3) 7) 7) (random-below 120)) 8))
           (t nil))
         (a2-render-line y))
  :pixel ((x y) (a2-pixel x y)))

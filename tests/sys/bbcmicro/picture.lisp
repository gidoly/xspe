;;;; picture.lisp - random states of the BBC Micro's picture (tests/grv/picstates.lisp), written through the bus.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; given: *bbc-phys-rgb* FFFFFF: the colours are constants, not state
;; given: *vula-pal* F8: a physical colour is three bits
;; given: *crtc-ma* C000: the CRTC's address is 14 bits
;; given: (< (+ xb 7) +screen-w+): a character's dots begin at a multiple of 8
;; given: (< (+ xb 15) +screen-w+): a character's dots begin at a multiple of 16
;; given: *crtc-ra* F8: the states keep the row in the three bits that the ULA takes

;; equal: #xFF as 254 in (ash (reg data) (logand (reg x) 7)): the bit taken is bit 7 of the shifted byte
;; equal: #xFF as 254 in (ash (reg data) (logand (ash (reg x) -1) 3)): mode 1 reads bits 7 and 3
;; equal: #xFF as 254 in (ash (reg data) (logand (ash (reg x) -2) 1)): mode 2 reads bits 7 5 3 1
;; equal: #xFF as 254 in (ash (reg data) (logand (ash (reg x) -1) 7)): mode 4 reads bit 7
;; equal: #xFF as 254 in (ash (reg data) (logand (ash (reg x) -2) 3)): mode 5 reads bits 7 and 3

(in-package :sys.bbcmicro)

(defun picture-control () (bbc-write8 #xFE20 (logand (random-bits) 255)) nil)
(defun picture-pen (logical) (declare (type u32 logical)) (bbc-write8 #xFE21 (logior (ash logical 4) (random-below 16))) nil)
(defun picture-write (at count)
  (declare (type u32 at count))
  (dotimes (i count) (bbc-write8 (logand (+ at i) #x7FFF) (logand (random-bits) 255)))
  nil)
(defun picture-crtc (r v) (declare (type u32 r v)) (bbc-write8 #xFE00 r) (bbc-write8 #xFE01 (logand v 255)) nil)
(defun picture-byte-address ()
  "a byte that the line can reach"
  (vula-address-of (random-below 80)))
(defun vula-address-of (col)
  (declare (type u32 col))
  (let ((raw (logior (ash (+ *crtc-ma* col) 3) (logand *crtc-ra* 7))))
    (declare (type u32 raw))
    (logand (if (>= raw #x8000) (- raw (vula-screen-wrap-size)) raw) #x7FFF)))

(define-picture-states bbc-picture-state
  :size (640 256) :states 24
  :state ((k)
          (vula-reset)
          (picture-write 0 32768)
          (dotimes (i 16) (picture-pen i))
          (picture-control)
          (picture-crtc 1 (random-of 40 80 (random-below 128)))
          (picture-crtc 6 (random-of 32 (random-below 40)))
          (setq *ic32* (logand (random-bits) 255))
          (setq *crtc-ma* (random-below 16384) *crtc-ra* (random-below 8) *crtc-vc* (random-below 36) dev.video.mc6845::*crtc-in-adj* 0))
  :line ((y)
         (case (random-below 16)
           (0 (dotimes (i 4) (picture-pen (random-below 16))))
           (1 (picture-control))
           (2 (dotimes (i 8) (picture-write (picture-byte-address) 8)))
           (3 (setq *crtc-ma* (random-of (- 4096 (random-below 40)) (random-below 16384))))   ; the end of the 32 KiB
           (4 (setq dev.video.mc6845::*crtc-in-adj* (random-below 2)))
           (5 (picture-crtc 1 (random-of 80 (random-below 128))))
           (6 (setq *ic32* (logand (random-bits) 255)))
           (t nil))
         ;; a byte that a line above may have read: the same characters, on another row of them
         (when (= (random-below 4) 0) (picture-write (vula-address-of (random-below 40)) 1))
         (vula-render-line y)
         (when (= y 255) (vula-render-line 256))              ; no line of the picture
         (setq *crtc-ra* (logand (+ *crtc-ra* (random-of 0 1)) 7)))
  :pixel ((x y) (vula-pixel x y)))

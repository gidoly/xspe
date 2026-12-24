;;;; picture.lisp - random states of the CPC's picture (tests/grv/picstates.lisp), written through the ports.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; given: *ga-hw-rgb* FFFFFF: the colours are constants, not state
;; given: *ga-ink* E0: an ink is five bits
;; given: *ga-rmr* F0: four bits are kept
;; given: *crtc-ma* C000: the CRTC's address is 14 bits
;; given: *crtc-ra* F8: the states keep the row in the three bits that the Gate Array takes

;; equal: #xFF as 254 in (logand (ash (reg data) (logand (ash (reg x) -2) 1)) #xFF): mode 0 reads no bit 0 of it
;; equal: 8 as 9 in (logand (ash b 2) 8): the number shifted by two has its bit 0 clear
;; equal: #xFF as 254 in (b (logand (ash (reg data) p) #xFF)): mode 1 reads bits 7 and 3 of it

(in-package :sys.cpc)

(defun picture-ga (v) (declare (type u32 v)) (isa.z80::z80-io-write8 #x7F00 (logand v 255)) nil)
(defun picture-ink () (picture-ga (random-below 32)) (picture-ga (logior #x40 (random-below 32))) nil)
(defun picture-mode () (picture-ga (logior #x80 (random-below 16))) nil)
(defun picture-crtc (r v) (declare (type u32 r v)) (isa.z80::z80-io-write8 #xBC00 r) (isa.z80::z80-io-write8 #xBD00 (logand v 255)) nil)
(defun picture-write (at count)
  (declare (type u32 at count))
  (dotimes (i count) (cpc-write8 (wrap 16 (+ at i)) (logand (random-bits) 255)))
  nil)
(defun picture-address () "a byte that the line's CRTC address can reach" (wrap 32 (logior (ash (logand *crtc-ma* #x3000) 2) (random-below 16384))))

(define-picture-states cpc-picture-state
  :size (640 200) :states 24
  :state ((k)
          (ga-reset)
          (setq *ga-mmr* 0)
          (picture-write 0 65536)
          (dotimes (i 17) (picture-ga (if (= i 16) 16 i)) (picture-ga (logior #x40 (random-below 32))))
          (picture-ga (random-below 16)) (picture-ga (random-below 32))
          (picture-mode)
          (picture-crtc 1 (random-of 40 40 (random-below 64)))
          (picture-crtc 6 (random-of 25 25 (random-below 32)))
          (setq *crtc-ma* (random-below 16384) *crtc-ra* (random-below 8) *crtc-vc* (random-below 30) dev.video.mc6845::*crtc-in-adj* 0))
  :line ((y)
         (case (random-below 16)
           (0 (dotimes (i 4) (picture-ink)))
           (1 (picture-mode))
           (2 (picture-write (picture-address) 64))
           (3 (setq *crtc-ma* (random-below 16384)))
           (4 (setq dev.video.mc6845::*crtc-in-adj* (random-below 2)))
           (5 (picture-crtc 1 (random-of 40 (random-below 64))))
           (t nil))
         ;; a byte that a line above may have read: the same characters, on the next row of them
         (when (= (random-below 4) 0)
           (picture-write (logior (ash (logand *crtc-ma* #x3000) 2) (ash (logand *crtc-ra* 7) 11) (ash (logand (+ *crtc-ma* (random-below 40)) #x3FF) 1)) 2))
         (ga-render-line y)
         (when (= y 199) (ga-render-line 200))              ; no line of the picture
         (setq *crtc-ra* (logand (+ *crtc-ra* (random-of 0 1)) 7)))
  :pixel ((x y) (ga-pixel x y)))

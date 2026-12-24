;;;; picture.lisp - random states of the 315-5124's picture in mode 4 (tests/grv/picstates.lisp), written through the ports.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;; given: *vdp-cram* C0: a write keeps six bits (VDP-WRITE-DATA)
;; given: (>= x +screen-w+): a pixel outside the picture is not asked for (SMS-SIZE)
;; given: (>= y +screen-h+): nor is one below it, and SMS-ADVANCE-LINE draws no line there
;; equal: 9 as 10 in (bit-field entry 0 9): 512 cells fill the memory, and a place past its end wraps round

(in-package :sys.sms)

(defun picture-reg (n v) (declare (type u8 n v)) (vdp-write-ctrl v) (vdp-write-ctrl (logior #x80 n)) nil)
(defun picture-at (code at) (declare (type u32 code at)) (vdp-write-ctrl (logand at 255)) (vdp-write-ctrl (logior (ash code 6) (logand (ash at -8) #x3F))) nil)
(defun picture-table () (ash (logand (aref *vdp-regs* 5) #x7E) 7))

(defun picture-sprites (near)
  "a table of sprites, most of them on a few lines about NEAR; in some the end mark"
  (declare (type u32 near))
  (picture-at 1 (picture-table))
  (let ((end (random-of 64 64 (random-below 64))))
    (declare (type u32 end))
    (dotimes (n 64) (vdp-write-data (if (= n end) #xD0 (logand (random-of (random-bits) (+ near (random-below 24)) (+ near (random-below 200)) (random-of #xCF #xD1 #xD2 #xEF)) 255)))))
  (picture-at 1 (+ (picture-table) 128))
  (dotimes (n 64) (vdp-write-data (logand (random-of (random-bits) (+ 244 (random-below 12)) (random-below 32) (random-bits)) 255)) (vdp-write-data (logand (random-bits) 255)))
  nil)

(define-picture-states sms-picture
  :size (256 192) :states 24
  :state ((k)
          (vdp-reset)
          (picture-at 1 0)
          ;; four bytes are a row of a cell: in some all planes alike, so that dots are 0 or 15
          (dotimes (i 4096)
            (let ((all (random-below 4)) (v (random-bits)))
              (declare (type u32 all v))
              (dotimes (j 4) (vdp-write-data (case all (0 0) (1 (logand v 255)) (t (logand (ash v (- (* 8 j))) 255)))))))
          (picture-at 3 0)
          (dotimes (i 32) (vdp-write-data (logand (random-bits) 255)))
          (picture-reg 0 (logand (random-bits) 255))
          (picture-reg 1 (logior (if (= (logand k 7) 7) 0 #x40) (logand (random-bits) #x3F)))
          (dotimes (n 10) (when (logbitp n #x3E4) (picture-reg n (logand (random-bits) 255))))  ; 2 5 6 7 8 9
          (picture-sprites (random-below 256)))
  :line ((y)
         ;; every third state changes on its way
         (when (= (logand (aref *vdp-regs* 6) 3) 0)
           (case (random-below 24)
             (0 (picture-reg 0 (logand (random-bits) 255)))
             (1 (picture-reg 1 (logand (random-bits) 255)))
             (2 (picture-reg (random-of 2 5 6 7) (logand (random-bits) 255)))
             (3 (picture-reg (random-of 8 9) (logand (random-bits) 255)))
             (4 (picture-at 3 (random-below 32)) (vdp-write-data (logand (random-bits) 255)))
             (5 (picture-at 1 (random-below 16384)) (dotimes (i 40) (vdp-write-data (logand (random-bits) 255))))
             (6 (picture-sprites y))
             (t nil)))
         (when (= (random-below 40) 0) (vdp-read-status))
         (vdp-line y))
  :pixel ((x y) (vdp-pixel x y))
  :also (*vdp-status*))

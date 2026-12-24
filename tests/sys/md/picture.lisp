;;;; picture.lisp - random states of the Mega Drive's picture (tests/grv/picstates.lisp), written through the ports.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;; given: *lb* C0: only DRAW-PLANE writes it, from PATTERN-PIXEL, which gives 0 or a colour of 4 bits with a palette of 2 (bits 5-0)
;; given: *lbp* FE: only DRAW-PLANE writes it, (ash entry -15) of a 16-bit word, which is 0 or 1
;; given: (= *said-size* 0): the states set it to 1; it only says a message once and changes no pixel
;; equal: 63 as 64 in (:value back 63: a value's most only says how many bits it has, and the value is never above it
;; equal: 1 as 2 in (:value bp 1: a value's most only says how many bits it has, and this one is 0 or 1
;; equal: 1 as 2 in (:value ap 1: a value's most only says how many bits it has, and this one is 0 or 1
;; equal: 1 as 2 in (:value plain 1: a value's most only says how many bits it has, and this one is 0 or 1
;; equal: 1 as 2 in (:value marked 1: a value's most only says how many bits it has, and this one is 0 or 1
;; equal: 1 as 2 in (:value high 1: a value's most only says how many bits it has, and this one is 0 or 1
;; equal: 3 as 4 in (:value kind 3: a value's most only says how many bits it has, and this one is 1 to 3
;; equal: 1 as 2 in (:carry seen 1: a carried value's most only says how many bits it has, and this one is 0 or 1
;; equal: 1 as 2 in (:carry hidden 1: a carried value's most only says how many bits it has, and this one is 0 or 1
;; equal: 20 as 21 in (:carry count 20: only 16 and 20 are asked of the count
;; equal: 320 as 321 in (:carry dots 320: the dots are counted by eights, and from 320 on no more is shown
;; equal: 128 as 129 in (:sprites sprite (n 128): a link has seven bits, and at most 80 sprites are walked
;; equal: 128 as 129 in (dx (+ (- xf 128) across)): it only refuses what lies right of the picture, which nobody shows
;; equal: < as <= in (< dx limit): it only refuses what lies right of the picture, which nobody shows
;; equal: 20 as 21 in (< count (if h40 20 16)): with 40 cells a line takes no more than 20 sprites anyway (:MOST)

(in-package :sys.md)

(defun picture-reg (n v) (declare (type u32 n v)) (vdp-ctrl-write (logior #x8000 (ash n 8) (logand v 255))) nil)
(defun picture-at (code at)
  "a command of the control port: CODE and address AT"
  (declare (type u32 code at))
  (vdp-ctrl-write (logior (ash (logand code 3) 14) (logand at #x3FFF)))
  (vdp-ctrl-write (logior (ash (logand code #x3C) 2) (ash at -14)))
  nil)
(defun picture-word (v) (declare (type u32 v)) (vdp-data-write (logand v #xFFFF)) nil)

(defun picture-vram ()
  "all of VRAM: patterns with whole rows of one colour among random ones, and name tables of any words"
  (picture-reg 15 2)
  (picture-at 1 0)
  (dotimes (i 16384)
    (let ((kind (random-below 8)) (a (random-bits)) (b (random-bits)))
      (declare (type u32 kind a b))
      (picture-word (case kind (0 0) (1 #xEEEE) (2 #xFFFF) (t a)))
      (picture-word (case kind (0 0) (1 #xEEEE) (2 #xFFFF) (t b)))))
  nil)

(defun picture-memories ()
  "the colours, the two vertical scrolls of each column, and the table of horizontal ones"
  (picture-at 3 0)
  (dotimes (i 64) (picture-word (random-bits)))
  (picture-at 5 0)
  (dotimes (i 40) (picture-word (random-of (random-bits) (random-below 16) (+ 1020 (random-below 8)))))
  (picture-at 1 (ash (logand (vreg 13) #x3F) 10))
  (dotimes (i 512) (picture-word (random-of (random-bits) (random-below 24) (+ 1016 (random-below 8)))))
  nil)

(defun picture-table () (ash (logand (vreg 5) (if (h40-p) #x7E #x7F)) 9))

(defvar *picture-crowd* 0)     ; 1: a state whose sprites all lie on the same lines, past what a line holds; 2: so narrow that
                               ; a line is full of sprites before it is full of dots, in their order

(defun picture-crowd-sprites (near)
  "a list of sprites on the lines about NEAR, none at X 0, linked in their order but for links of 64 and 80, most of
   them across the line and some about its two right ends"
  (declare (type u32 near))
  (dotimes (n 128)
    (picture-at 1 (+ (picture-table) (* 8 n)))
    (picture-word (logand (+ near (random-below 4)) 1023))
    (picture-word (logior (ash (random-below 16) 8)
                          (random-of (+ n 1) (+ n 1) (+ n 1) (+ n 1) (+ n 1) (+ n 1) (+ n 1) (random-of 64 80 (+ n 1) (+ n 1)))))
    (picture-word (random-bits))
    (picture-word (logand (random-of (+ 128 (random-below 336)) (+ 128 (random-below 336)) (+ 368 (random-below 24))
                                     (+ 432 (random-below 24)))
                          511)))
  nil)

(defun picture-narrow-sprites (near)
  "sprites of 8 dots, each line about NEAR with some more of them than the line before, so that some have 16, 17, 20 or 21; the
   65th and the 81st are among them"
  (declare (type u32 near))
  (let ((lines (random-of 16 24 64)))
    (declare (type u32 lines))
    (dotimes (n 128)
      (picture-at 1 (+ (picture-table) (* 8 n)))
      (picture-word (logand (+ near (random-below lines)) 1023))
      (picture-word (logior (ash (random-below 4) 8) (+ n 1)))
      (picture-word (random-bits))
      (picture-word (+ 128 (random-below (if (h40-p) 312 248))))))
  nil)

(defun picture-sprites (near)
  "a list of sprites, most of them on a few lines about NEAR, some at X 0, linked mostly in their order"
  (declare (type u32 near))
  (when (= *picture-crowd* 2) (return-from picture-sprites (picture-narrow-sprites near)))
  (when (= *picture-crowd* 1) (return-from picture-sprites (picture-crowd-sprites near)))
  (dotimes (n 128)
    (picture-at 1 (+ (picture-table) (* 8 n)))
    (picture-word (logand (random-of (random-bits) (+ near (random-below 24)) (+ near (random-below 8)) (+ near (random-below 80))) 1023))
    (picture-word (logior (ash (random-below 16) 8)
                          (random-of (+ n 1) (+ n 1) (+ n 1) (+ n 1) (random-below 128) (if (= (random-below 8) 0) 0 (+ n 1)))))
    (picture-word (random-bits))
    (picture-word (logand (random-of (random-bits) 0 (+ 120 (random-below 16)) (+ 128 (random-below 320)) (+ 440 (random-below 16))) 511)))
  nil)

(defun picture-scroll ()
  (picture-reg 11 (random-bits))
  (picture-reg 17 (random-of (random-bits) (random-below 24) (logior 128 (random-below 24))))
  (picture-reg 18 (random-of (random-bits) (random-below 30) (logior 128 (random-below 30))))
  nil)

(defvar *picture-changes* 0)

(define-picture-states md-picture
  :size (320 224) :states 28
  ;; the states after the 28th are of the same kinds: a graph's judge asks for more, and takes the pictures that no write changes
  :state ((n)
          (let ((k (mod n 28)))
            (declare (type u32 k))
            (vdp-power-on)
            (setq *said-mode4* 1 *said-v30* 1 *said-ilace* 1 *said-size* 1 *picture-changes* (if (< k 24) (logand k 1) 0)
                  *picture-crowd* (cond ((>= k 24) 2) ((and (>= k 6) (>= (logand k 7) 5)) 1) (t 0)))
            ;; the registers that say where things lie, then the memories
            (picture-reg 1 4)
            (picture-reg 12 (logior (if (or (= (logand k 3) 3) (= k 25)) 0 1) (if (logbitp 2 k) 8 0)))
            (dotimes (n 14) (when (logbitp n #x20BC) (picture-reg n (random-bits))))  ; 2 3 4 5 7 13
            (picture-reg 16 (random-bits))
            (picture-reg 0 (random-bits))
            (picture-scroll)
            (picture-vram)
            (picture-memories)
            (picture-sprites (+ 128 (random-below 224)))
            (picture-reg 1 (if (= (logand k 15) 15) 4 #x44))))
  :line ((y)
         (when (= *picture-changes* 0)
           (case (random-below 24)
             (0 (picture-reg 0 (random-bits)))
             (1 (picture-scroll))
             (2 (picture-reg (random-of 2 3 4 7 16) (random-bits)))
             (3 (picture-at 3 (random-below 128)) (picture-word (random-bits)))
             (4 (picture-at 5 (random-below 80)) (picture-word (random-bits)))
             (5 (picture-at 1 (logand (random-bits) #xFFFF)) (dotimes (i 40) (picture-word (random-bits))))
             (6 (picture-sprites (+ y 128)))
             (7 (picture-reg 1 (random-of #x44 #x44 #x04 #x40)))
             (t nil)))
         (when (= (random-below 24) 0) (vdp-status-read))
         (setq *vline* y)
         (render-line y))
  :pixel ((x y) (if (< x *screen-w*) (screen-pixel x y) 0))
  :also (*vovr* *vcol*))

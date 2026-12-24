;;;; present.lisp - the Game Boy's picture: the screen, hashed and handed to whoever shows it, once a frame.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; At each frame's end the 160 x 144 screen (src/isa/gbppu) is hashed every
;;;; *HASH-EVERY* frames (--frame-hash: what the tests compare, with no GPU) and
;;;; shown by GB-SHOW, which the binary defines again over the presenter
;;;; (show.lisp), both through src/lib/picture.lisp as the other machines' are. The monochrome's four shades are shown as greys, white to black
;;;; (a choice: the console's own screen is a green-tinted grey). The Color's
;;;; pixels are RGB555 (src/sys/gbc).

(in-package :sys.gb)

(declaim (type u64 *hash-every*))
(defparameter *hash-every* 0)

(defun shade-rgb (s)
  "a monochrome shade (0 to 3) or the Color's RGB555 pixel -> #xRRGGBB"
  (declare (type u16 s))
  (if (= +gb-color+ 1)
      (let ((r (logand s 31)) (g (logand (ash s -5) 31)) (b (logand (ash s -10) 31)))
        (logior (ash (logior (ash r 3) (ash r -2)) 16) (ash (logior (ash g 3) (ash g -2)) 8) (logior (ash b 3) (ash b -2))))
      (case (logand s 3) (0 #xFFFFFF) (1 #xAAAAAA) (2 #x555555) (t #x000000))))

;; the picture of src/isa/gbppu/lcd.lisp on what each line saw
(define-layer-rows gb-lcd isa.gbppu:lcd
  (vram i (mem-read 8 (+ +vram+ i)) :page 512 :marks *gb-vram-marks*)
  (oam i (mem-read 8 (+ +oam+ i)))
  (objs i (aref *objs* i))
  (r i (case i
         (0 *lcdc*) (1 *scy*) (2 *scx*) (3 *wx*) (4 *win-line*) (5 *win-y-hit*) (6 *nobj*) (7 *cgb*) (8 *opri*) (9 +gb-color+)
         (10 *bgp*) (11 *obp0*) (12 *obp1*) (13 (if (lcd-on-p) 0 1)) (t 0)))
  (colours i (colour-rgb i) :page 64 :marks *gb-colour-marks*))

(defun pal-colour (pals pal c)
  "palette PAL's colour C (RGB555) from the 64 bytes PALS"
  (declare (type (simple-array u8 (64)) pals) (type u8 pal c))
  (let ((i (+ (* pal 8) (* c 2))))
    (declare (type u8 i))
    (logior (aref pals i) (ash (logand (aref pals (+ i 1)) #x7F) 8))))

(defun colour-rgb (n)
  "colour number N of the picture as #xRRGGBB"
  (declare (type u32 n))
  (cond ((>= n 64) #xFFFFFF)
        ((= +gb-color+ 0) (shade-rgb (logand n 3)))
        (t (shade-rgb (pal-colour (if (< n 32) *bg-pal* *obj-pal*) (logand (ash n -2) 7) (logand n 3))))))

(defun screen-pixel (x y)
  "the screen's pixel at X, Y as #xRRGGBB"
  (declare (type u32 x y))
  (gb-lcd-pixel x y))

;; a 64-bit FNV-1a hash of the screen's RGB, row by row (src/lib/picture.lisp)
(define-picture-hash gb-frame-hash +screen-size+ (x y) (screen-pixel x y))

;; the binary defines it again (show.lisp): no direct calls
(declaim (notinline gb-show))
(defun gb-show ()
  "show the screen: nothing without a presenter"
  nil)

(defun gb-frame ()
  "a frame ended: shown, hashed when asked"
  (picture-frame-end *frames* 1 gb-show *hash-every* gb-frame-hash +screen-size+)
  nil)

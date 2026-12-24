;;;; screen.lisp - Varvara's Screen device: two layers of 2-bit pixels, the pixel and sprite operations, the palette.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [VARVARA] "Screen", in [UXN11]'s terms where the page is silent:
;;;;
;;;;   #x20 vector     run 60 times a second (loop.lisp)
;;;;   #x22 width, #x24 height: a DEO2 resizes (each & #xfff) and clears the
;;;;                   layers; a DEI reads the size. 512 x 320 at boot
;;;;                   ([UXN11]'s 64 x 40 tiles of 8 pixels)
;;;;   #x26 auto       bit 0 x, bit 1 y, bit 2 the address, bits 4-7 the
;;;;                   number of extra sprites a sprite DEO draws
;;;;   #x28 x, #x2a y  signed shorts; #x2c addr: a sprite's address
;;;;   #x2e pixel      bit 7 fill, bit 6 the foreground layer, bit 5 flip y,
;;;;                   bit 4 flip x, bits 0-1 the colour
;;;;   #x2f sprite     bit 7 2 bits a pixel, bit 6 the foreground layer, bit
;;;;                   5 flip y, bit 4 flip x, bits 0-3 the blend
;;;;
;;;; The layers are a byte a pixel (state.lisp +LAYERS+), (width + 16) wide
;;;; and (height + 16) high, the picture at (8, 8): a sprite drawn across an
;;;; edge writes the margin. A pixel's byte has the background's colour in
;;;; bits 0-1 and the foreground's in bits 2-3; the picture shows the
;;;; foreground's colour where it is not 0 ("the foreground layer treats
;;;; color0 as transparent"), else the background's.
;;;;
;;;; A sprite's pixel of value c (0-3) becomes colour BLEND-LUT[blend][c]; a
;;;; blend divisible by 5 (0, 5, 10, 15) leaves the pixels of value 0 as
;;;; they were ("colors divisible by 5, are see-through"). The table and the
;;;; order of the auto moves are [UXN11]'s (blend_lut, screen_deo_sprite):
;;;; with auto x the extra sprites go down, with auto y to the right, and
;;;; after the DEO x moves by 8 with auto x and y with auto y (backwards when
;;;; flipped).
;;;;
;;;; What a control byte draws is src/isa/uxnscreen; here are the ports, the
;;;; layers and the loops over the dots.

(in-package :sys.varvara)

(declaim (type u16 *screen-w* *screen-h*)
         (type (signed-byte 32) *rx* *ry*)
         (type u16 *ra*) (type u8 *rmx* *rmy* *rma* *rml* *rdx* *rdy*)
         (type (simple-array u32 (16)) *palette*)
         (type u64 *hash-every*))
(defparameter *screen-w* 0)
(defparameter *screen-h* 0)
(defparameter *rx* 0)
(defparameter *ry* 0)
(defparameter *ra* 0)
(defparameter *rmx* 0)
(defparameter *rmy* 0)
(defparameter *rma* 0)
(defparameter *rml* 0)
(defparameter *rdx* 0)
(defparameter *rdy* 0)
(defparameter *palette* (make-array 16 :element-type 'u32 :initial-element #x000000FF)
  "a layer byte's colour, #xRRGGBBAA")
(defparameter *hash-every* 0)

(defun vv-size () (+ *screen-w* (ash *screen-h* 16)))

(defmacro layer-at (i) `(mem-read 8 (+ +layers+ ,i)))
(defmacro set-layer-at (i v) `(mem-write 8 (+ +layers+ ,i) ,v))

(defun screen-resize (w h)
  "the screen at W x H, its layers cleared; the size on the device page"
  (declare (type u32 w h))
  (when (or (/= w *screen-w*) (/= h *screen-h*))
    (setq *screen-w* w *screen-h* h)
    (uxn-set-dev16 #x22 w)
    (uxn-set-dev16 #x24 h)
    (dotimes (i (* (+ w 16) (+ h 16))) (set-layer-at i 0)))
  nil)

(defparameter *colors* (make-array 4 :element-type 'u32 :initial-element #x000000FF))
(declaim (type (simple-array u32 (4)) *colors*))

(defun screen-colorize ()
  "the 4 colours from System's red, green and blue shorts, a nibble each, colour 0 the top nibble"
  (dotimes (i 4)
    (let* ((shift (if (= (logand i 1) 0) 4 0)) (k (ash i -1))
           (r (logand (ash (uxn-dev8 (+ #x08 k)) (- shift)) 15))
           (g (logand (ash (uxn-dev8 (+ #x0a k)) (- shift)) 15))
           (b (logand (ash (uxn-dev8 (+ #x0c k)) (- shift)) 15)))
      (setf (aref *colors* i) (logior (ash (* r 17) 24) (ash (* g 17) 16) (ash (* b 17) 8) #xFF))))
  ;; [UXN11]: screen_palette[i] = colors[i < 4 ? i : i >> 2], i the layer byte
  (dotimes (i 16)
    (setf (aref *palette* i) (aref *colors* (if (< i 4) i (ash i -2)))))
  nil)

(defun vv-pixel (x y)
  "the picture's pixel at X, Y: #xRRGGBBAA"
  (declare (type u32 x y))
  (aref *palette* (logand (layer-at (+ (* (+ y 8) (+ *screen-w* 16)) x 8)) 15)))

(define-picture-hash vv-frame-hash (vv-size) (x y) (vv-pixel x y))

(declaim (notinline vv-show))
(defun vv-show ()
  "show the picture: nothing without a presenter (show.lisp defines it again)"
  nil)

(defvar *screen* (isa.uxnscreen:make-screen) "the registers of the Screen's instructions")
(declaim (type isa.uxnscreen:screen *screen*))

(defun screen-load ()
  "the device's registers into the instructions'"
  (let ((r *screen*))
    (setf (isa.uxnscreen:screen-x r) (wrap 32 *rx*) (isa.uxnscreen:screen-y r) (wrap 32 *ry*) (isa.uxnscreen:screen-addr r) *ra*
          (isa.uxnscreen:screen-w r) *screen-w* (isa.uxnscreen:screen-h r) *screen-h*
          (isa.uxnscreen:screen-auto-x r) (if (/= *rmx* 0) 1 0) (isa.uxnscreen:screen-auto-y r) (if (/= *rmy* 0) 1 0)
          (isa.uxnscreen:screen-dx r) *rdx* (isa.uxnscreen:screen-dy r) *rdy* (isa.uxnscreen:screen-da r) *rma*))
  nil)

(defun screen-store ()
  "X, Y and the address back, as the instructions leave them"
  (let ((r *screen*))
    (setq *rx* (sext 32 (isa.uxnscreen:screen-x r)) *ry* (sext 32 (isa.uxnscreen:screen-y r)) *ra* (isa.uxnscreen:screen-addr r)))
  nil)

(defun screen-setup (stage ctrl)
  (declare (type u32 stage ctrl))
  (isa.uxnscreen:setup-step *screen* (logior (ash stage 8) ctrl))
  nil)

(defun screen-paint (at port ctrl)
  "the layer's byte at AT through the pixel's instruction"
  (declare (type u32 at port ctrl))
  (let ((r *screen*))
    (setf (isa.uxnscreen:screen-dst r) (layer-at at))
    (isa.uxnscreen:paint-step r (logior (ash port 8) ctrl))
    (when (= (isa.uxnscreen:screen-keep r) 1) (set-layer-at at (isa.uxnscreen:screen-dst r))))
  nil)

(defun screen-pixel-deo ()
  (let ((ctrl (uxn-dev8 #x2e)) (r *screen*) (stride (+ *screen-w* 16)))
    (declare (type u32 ctrl stride))
    (screen-load)
    (screen-setup isa.uxnscreen:+setup-rect+ ctrl)
    (when (= (isa.uxnscreen:screen-keep r) 1)
      (dotimes (j (isa.uxnscreen:screen-high r))
        (let ((row (+ (* (+ (isa.uxnscreen:screen-top r) j) stride) (isa.uxnscreen:screen-left r))))
          (dotimes (i (isa.uxnscreen:screen-wide r))
            (screen-paint (+ row i) isa.uxnscreen:+paint-pixel+ ctrl))))
      (screen-setup isa.uxnscreen:+setup-after+ ctrl)
      (screen-store)))
  nil)

(defun screen-sprite-deo ()
  (let ((ctrl (uxn-dev8 #x2f)) (r *screen*) (stride (+ *screen-w* 16)))
    (declare (type u32 ctrl stride))
    (screen-load)
    (setf (isa.uxnscreen:screen-sx r) (isa.uxnscreen:screen-x r) (isa.uxnscreen:screen-sy r) (isa.uxnscreen:screen-y r))
    (dotimes (i (+ *rml* 1))
      (screen-setup isa.uxnscreen:+setup-place+ ctrl)
      (when (= (isa.uxnscreen:screen-keep r) 1)
        (dotimes (j 8)
          (setf (isa.uxnscreen:screen-row r) j)
          (screen-setup isa.uxnscreen:+setup-row+ ctrl)
          (let ((src (isa.uxnscreen:screen-src r))
                (base (+ (* (+ (sext 32 (isa.uxnscreen:screen-sy r)) 8 j) stride) (sext 32 (isa.uxnscreen:screen-sx r)) 8)))
            (declare (type u32 src) (type (signed-byte 64) base))
            (setf (isa.uxnscreen:screen-ch1 r) (uxn-ram8 src)
                  (isa.uxnscreen:screen-ch2 r) (if (logbitp 7 ctrl) (uxn-ram8 (+ src 8)) 0))
            (dotimes (k 8)
              (setf (isa.uxnscreen:screen-col r) k)
              (screen-paint (+ base k) isa.uxnscreen:+paint-sprite+ ctrl)))))
      (screen-setup isa.uxnscreen:+setup-next+ ctrl))
    (screen-setup isa.uxnscreen:+setup-done+ ctrl)
    (screen-store))
  nil)

;;; the Screen's ports, #x20 to #x2F: a DEO has put its byte on the page already
(defdevice vv-screen :size 16 :width 8 :rest (uxn-dev8 (+ #x20 off)))
(defdevreg vv-screen width   #x3 :access :wo :keep 0
  :write ((screen-resize (logand (uxn-dev16 #x22) #xfff) (logand *screen-h* #xfff))))
(defdevreg vv-screen height  #x5 :access :wo :keep 0
  :write ((screen-resize (logand *screen-w* #xfff) (logand (uxn-dev16 #x24) #xfff))))
(defdevreg vv-screen auto    #x6 :access :wo :keep 0
  :write ((let ((a (uxn-dev8 #x26)))
            (setq *rmx* (logand a 1) *rmy* (logand a 2) *rma* (ash (logand a 4) 1) *rml* (ash a -4)
                  *rdx* (ash *rmx* 3) *rdy* (ash *rmy* 2)))))
;; x, y and addr: a DEI of the high byte gives it and puts the low one on the page; a DEO of the low byte takes both
(defdevreg vv-screen x-high  #x8 :keep 0 :read-acts t
  :read (progn (uxn-set-dev8 #x29 *rx*) (logand (ash *rx* -8) #xff)))
(defdevreg vv-screen x-low   #x9 :access :wo :keep 0 :write ((setq *rx* (sext 16 (uxn-dev16 #x28)))))
(defdevreg vv-screen y-high  #xA :keep 0 :read-acts t
  :read (progn (uxn-set-dev8 #x2b *ry*) (logand (ash *ry* -8) #xff)))
(defdevreg vv-screen y-low   #xB :access :wo :keep 0 :write ((setq *ry* (sext 16 (uxn-dev16 #x2a)))))
(defdevreg vv-screen a-high  #xC :keep 0 :read-acts t
  :read (progn (uxn-set-dev8 #x2d *ra*) (ash *ra* -8)))
(defdevreg vv-screen a-low   #xD :access :wo :keep 0 :write ((setq *ra* (uxn-dev16 #x2c))))
(defdevreg vv-screen pixel   #xE :access :wo :keep 0 :write ((screen-pixel-deo)))
(defdevreg vv-screen sprite  #xF :access :wo :keep 0 :write ((screen-sprite-deo)))
(define-device-access vv-screen)

(defun screen-out (port)
  (declare (type u8 port))
  (when (= (logand port #xf0) #x20) (vv-screen-write (logand port 15) 0))
  nil)

(defun screen-in (port)
  "the Screen's DEI at PORT"
  (declare (type u8 port))
  (if (= (logand port #xf0) #x20) (vv-screen-read (logand port 15)) (uxn-dev8 port)))

;;;; present.lisp - the GameCube's picture: the XFB the VI scans out, hashed and handed to whoever shows it, once a field.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The picture is the external framebuffer (XFB) in MEM1, Y'CbCr 4:2:2
;;;; (two pixels in 4 bytes: Y0, Cb, Y1, Cr), WPL * 16 pixels a line, a
;;;; field's lines STD * 32 bytes apart from TFBL's (the top field) or
;;;; BFBL's (the bottom) address ([DOLPHIN] VideoInterface.cpp OutputField:
;;;; fbWidth, fbStride, the XFB addresses; vi.lisp). An interlaced mode (an
;;;; odd number of half-lines in the even field, NIN clear) shows both
;;;; fields woven, 2 * ACV lines, the top field's on the even ones; a
;;;; progressive one the top field's ACV lines. Each pixel becomes RGB by
;;;; ITU-R BT.601's inverse (ISA.GX:XFB-RGB, src/isa/gx/copy.lisp: a GPU host
;;;; shows a display copy it kept in the same colours). A pixel outside MEM1
;;;; is black; memory is read past GX's copies kept on the GPU, which are
;;;; written back first (ISA.GX:GX-TOUCH). No picture: the VI
;;;; off (ENB clear), no XFB address, no width or no lines; a picture
;;;; larger than 720 x 576 is not shown (said once). Not described (a
;;;; gap): the VI's horizontal scaler and filter, XOFF, the 3D mode.
;;;;
;;;; At each field's end (VI-FIELD-DONE): the pads' poll (si.lisp), the
;;;; frame counted, the picture shown one frame in *PRESENT-EVERY* by
;;;; GC-SHOW (show.lisp defines it again over the presenter; the machine
;;;; alone shows nothing) and hashed every *HASH-EVERY* frames (a 64-bit
;;;; FNV-1a of its #xRRGGBBAA pixels: what the tests compare), as the N64
;;;; does (src/lib/picture.lisp).

(in-package :sys.gc)

(defconstant +picture-max+ (* 720 576))

(declaim (type u64 *hash-every* *present-every*) (type u8 *picture-refused*))
(defparameter *hash-every* 0)
(defparameter *present-every* 1)
(defparameter *picture-refused* 0)

(defun xfb-picture-size ()
  "the picture's width + 65536 * height, or 0 when the VI shows nothing"
  (let* ((w (vi-width)) (lines (vi-acv)) (h (if (vi-interlaced-p) (* 2 lines) lines)))
    (declare (type u32 w lines h))
    (cond ((or (not (logbitp 0 (vi-reg #x02))) (= (vi-xfb-address 0) 0) (= w 0) (= h 0)) 0)
          ((> (* w h) +picture-max+)
           (when (= *picture-refused* 0)
             (setq *picture-refused* 1)
             (say 0 "vi: a picture of " (udec w) "x" (udec h) " is larger than " (udec +picture-max+)
                  " pixels: not shown"))
           0)
          (t (+ w (* 65536 h))))))

(defun xfb-pixel (x y)
  "the picture's pixel X, Y as #xRRGGBBAA"
  (declare (type u32 x y))
  (let* ((interlaced (vi-interlaced-p))
         (field (if interlaced (logand y 1) 0))
         (line (if interlaced (ash y -1) y))
         (a (+ (vi-xfb-address field) (* line (vi-stride-bytes)) (* 4 (ash x -1)))))
    (declare (type u32 field line) (type u64 a))
    (if (or (<= (+ a 4) +mem1-size+)
            (and (= +gc-wii+ 1) (>= a +mem2-base+) (<= (+ a 4) (+ +mem2-base+ +mem2-size+))))
        (let ((w (progn (isa.gx:gx-touch *gx* (wrap 32 a) 4)
                        (mem-read 32 a))))
          (declare (type u32 w))
          (isa.gx:xfb-rgb (if (= (logand x 1) 0) (ldb (byte 8 24) w) (ldb (byte 8 8) w))
                          (ldb (byte 8 16) w) (ldb (byte 8 0) w)))
        #xFF)))

(defmacro xfb-clamp8 (v)
  `(min 255 (max 0 ,v)))

;; a 64-bit FNV-1a hash of the picture's pixels, hoisting VI geometry and decoding Y0 Cb Y1 Cr pairs per scanline
(defun gc-frame-hash ()
  (let* ((s (xfb-picture-size)) (w (logand s #xFFFF)) (h (ash s -16))
         (hash #xCBF29CE484222325))
    (declare (type u32 s w h) (type u64 hash))
    (when (and (> w 0) (> h 0))
      (let* ((interlaced (vi-interlaced-p))
             (top (vi-xfb-address 0))
             (bot (if interlaced (vi-xfb-address 1) top))
             (stride (vi-stride-bytes))
             (w-pairs (ash w -1))
             (line-bytes (ash w-pairs 2))
             (odd-tail (= (logand w 1) 1)))
        (declare (type u32 top bot stride w-pairs line-bytes))
        (dotimes (y h)
          (let* ((base (if (and interlaced (= (logand y 1) 1)) bot top))
                 (line (if interlaced (ash y -1) y))
                 (la (+ (the u64 base) (* (the u64 line) stride))))
            (declare (type u32 base line) (type u64 la))
            (if (and (< la #x100000000) (/= (gc-ram-span-p (wrap 32 la) line-bytes) 0))
                (let ((p (wrap 32 la)) (pairs w-pairs))
                  (declare (type u32 p pairs))
                  (gc-gx-touch-range p line-bytes)
                  (dotimes (k pairs)
                    (let* ((word (mem-read 32 p))
                           (b (- (the (signed-byte 32) (ldb (byte 8 16) word)) 128))
                           (r (- (the (signed-byte 32) (ldb (byte 8 0) word)) 128))
                           (cr-r (+ (* 409 r) 128))
                           (cg (- 128 (* 100 b) (* 208 r)))
                           (cb-b (+ (* 516 b) 128))
                           (c0 (* 298 (- (the (signed-byte 32) (ldb (byte 8 24) word)) 16)))
                           (c1 (* 298 (- (the (signed-byte 32) (ldb (byte 8 8) word)) 16)))
                           (px0 (logior (ash (xfb-clamp8 (ash (+ c0 cr-r) -8)) 24)
                                        (ash (xfb-clamp8 (ash (+ c0 cg) -8)) 16)
                                        (ash (xfb-clamp8 (ash (+ c0 cb-b) -8)) 8)
                                        #xFF))
                           (px1 (logior (ash (xfb-clamp8 (ash (+ c1 cr-r) -8)) 24)
                                        (ash (xfb-clamp8 (ash (+ c1 cg) -8)) 16)
                                        (ash (xfb-clamp8 (ash (+ c1 cb-b) -8)) 8)
                                        #xFF)))
                      (declare (type u32 word px0 px1)
                               (type (signed-byte 32) b r cr-r cg cb-b c0 c1))
                      (setq hash (wrap 64 (* (logxor hash px0) #x100000001B3)))
                      (setq hash (wrap 64 (* (logxor hash px1) #x100000001B3)))
                      (setq p (+ p 4))))
                  (when odd-tail
                    (setq hash (wrap 64 (* (logxor hash (xfb-pixel (- w 1) y)) #x100000001B3)))))
                (dotimes (x w)
                  (setq hash (wrap 64 (* (logxor hash (xfb-pixel x y)) #x100000001B3)))))))))
    hash))

;; the binary defines it again (show.lisp): no direct calls
(declaim (notinline gc-show vi-bt-poll-field))
(defun gc-show ()
  "show the picture: nothing without a presenter"
  nil)

(defun vi-bt-poll-field ()
  "poll Bluetooth HID input reports at field end: nothing on GameCube"
  nil)

(defun vi-field-done (bottom)
  "a field ended: the pads' poll, the frame, the picture shown and hashed"
  (declare (type u8 bottom) (ignore bottom))
  (with-time-bucket-void (:present)
    (si-poll-field)
    (vi-bt-poll-field)
    (setq *frames* (+ *frames* 1)
          *frame-done* 1)
    (picture-frame-end *frames* *present-every* gc-show *hash-every* gc-frame-hash (xfb-picture-size)))
  nil)

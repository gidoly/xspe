;;;; blit.lisp - the 2D engine's blit from memory, done in guest memory.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/gpu/maxwell/fermi2d.c (f2d_surface,
;;;; f2d_plane, f2d_sample, f2d_float_format, f2d_blit_memory, f2d_fixed,
;;;; f2d_config, f2d_blit) and tests/support/fermi2d_ref.c (blit_mem_ref,
;;;; convert_pixel) ([SCARLETNX]), which are ported from Eden
;;;; (src/video_core/engines/fermi_2d.cpp, sw_blitter/blitter.cpp):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2022 yuzu Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018 yuzu Emulator Project
;;;; (Eden's code is GPL-2.0-or-later.)
;;;;
;;;; The last word of the source origin (PIXELS_FROM_MEMORY_SRC_Y0_INT,
;;;; [OPENGPUDOC] cl902d.h) starts a blit: each pixel of the destination
;;;; rectangle (SET_PIXELS_FROM_MEMORY_DST_X0, _Y0, _WIDTH, _HEIGHT), cut to
;;;; the destination surface, takes the source pixel its centre falls on.
;;;; The source position of destination column x is SRC_X0 + (x - DST_X0 +
;;;; 1/2) DU_DX, with SRC_X0 and DU_DX signed 32.32 fixed point (a _FRAC and
;;;; an _INT word); with the CORNER origin (SET_PIXELS_FROM_MEMORY_SAMPLE_MODE)
;;;; SRC_X0 is half a step back. The column is that position's whole part,
;;;; cut to the source surface (0 below it). Rows the same, with DV_DY. The
;;;; positions are exact, in units of 2^-33 (ScarletNX takes doubles, which
;;;; round past 2^53 units): a blit whose steps reach 256 pixels, whose
;;;; origin reaches 2^25 pixels or whose destination reaches 2^20 pixels is
;;;; refused (counted, said once), which bounds every position below 2^63.
;;;;
;;;; The surfaces (SET_DST_* and SET_SRC_*): pitch linear rows PITCH bytes
;;;; apart, or block linear (gob.lisp) with the block of SET_*_BLOCK_SIZE.
;;;; A block linear destination with a depth above 1 is a 3D surface, its
;;;; LAYER the slice; with a depth of 1, LAYER is a whole number of slices
;;;; further on: the row bytes cut up to a GOB's 64 times the rows cut up to
;;;; a block's, per layer, as ScarletNX's f2d_plane has it. The source has
;;;; no layer register in the header (0x90 is TWOD_INVALIDATE_TEXTURE_DATA_
;;;; CACHE, which Eden and ScarletNX read as the source's layer): its slice
;;;; is 0.
;;;;
;;;; The pixels. The same format: the bytes are copied. Two formats that
;;;; differ: each pixel converted through its canonical value (four single
;;;; floats, src/core/texfmt.lisp), read through the source's texel format and
;;;; written through the destination's (fmtgfx.lisp: SET_SRC_FORMAT and
;;;; SET_DST_FORMAT take the colour target's codes). The conversions are
;;;; declared at build time (DEFINE-MX-BLIT-CONVERSIONS): a load for each
;;;; source format and a store for each destination format, from the core's
;;;; TEXFMT-LOAD-FORM and TEXFMT-STORE-FORM, so every pair of the 2D engine's
;;;; described formats converts (the maintainer's answer to question 4 of PR
;;;; #228). A source's padding reads as 0, and as 1 where it stands for alpha
;;;; (RF32_GF32_BF32_X32); a destination's X padding takes the alpha, its Z
;;;; padding 0 and its O padding ones. A float to a float is rounded to
;;;; nearest even, as ScarletNX's convert_pixel does; a float to a normalized
;;;; field to the nearest step. A format with no texel format (AY8, Y1_8X8),
;;;; or one whose fields have no store, is refused (counted in
;;;; *MX-BLITS-UNCONVERTED*, said once).
;;;; The blit samples the nearest pixel also when SAMPLE_MODE asks for the
;;;; bilinear filter (said once), and every SET_OPERATION is a copy, as in
;;;; ScarletNX.

(in-package :dev.gpu.nvgpu)

(declaim (type (unsigned-byte 64) *mx-blits* *mx-blit-pixels* *mx-blits-unconverted*))
(defparameter *mx-blits* 0)             ; blits done
(defparameter *mx-blit-pixels* 0)       ; pixels written
(defparameter *mx-blits-unconverted* 0) ; blits between formats not described: nothing written

(defconstant +mx-blit-step-max+ (ash 1 40))   ; |DU_DX|, |DV_DY| below 256 pixels (2^-32 units)
(defconstant +mx-blit-origin-max+ (ash 1 57)) ; |SRC_X0|, |SRC_Y0| below 2^25 pixels
(defconstant +mx-blit-coord-max+ (ash 1 20))  ; the destination's coordinates and sizes

(declaim (type (simple-array (unsigned-byte 32) (4)) *mx-blit-px*))
(defparameter *mx-blit-px* (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)) ; r g b a, f32 bits

(defun mx-blit-fixed (lo hi)
  "a signed 32.32 value from its _FRAC and _INT words, in units of 2^-32"
  (declare (type (unsigned-byte 32) lo hi))
  (sext 64 (logior (ash hi 32) lo)))

(defmacro mx-blit-read (bits at)
  "the little-endian word of BITS at the GPU address AT"
  (ecase bits
    (8 `(mx-read8 ,at))
    (16 `(let ((a ,at)) (logior (mx-read8 a) (ash (mx-read8 (+ a 1)) 8))))
    (32 `(mx-read32 ,at))))

(defmacro mx-blit-write (bits at value)
  "VALUE written as the little-endian word of BITS at the GPU address AT"
  (ecase bits
    (8 `(mx-write8 ,at ,value))
    (16 `(let ((a ,at) (v ,value)) (mx-write8 a (logand v #xFF)) (mx-write8 (+ a 1) (ash v -8))))
    (32 `(mx-write32 ,at ,value))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mx-blit-texfmts ()
    "(code texfmt) of each 2D format that has a texel format"
    (loop for (nil code) in (mx-header-values :2d 'set-src-format 'v)
          for e = (find-if (lambda (e) (and (eq (second e) :color) (= (third e) code))) *mx-gfx-texfmts*)
          when e collect (list code (texfmt-find (first e)))))

  (defun mx-blit-load-channels (tf)
    "TF's channels as a blit reads them: padding that stands for a channel reads 1 as alpha, else 0"
    (loop for c in (tf-channels tf) for k from 0
          collect (if (and (symbolp c) (not (member (symbol-name c) '("R" "G" "B" "A") :test #'string=)))
                      (if (= k 3) 1 0)
                      c)))

  (defun mx-blit-store-channels (tf)
    "TF's channels as a blit writes them: Z and O padding never takes a channel (it is written 0 or ones)"
    (loop for c in (tf-channels tf)
          collect (if (and (symbolp c) (member (char (symbol-name c) 0) '(#\Z #\O))) 1 c)))

  (defun mx-blit-pad (name)
    "a destination's padding not written from a channel: O ones, others 0"
    (if (char= (char (symbol-name name) 0) #\O) -1 0)))

(defmacro define-mx-blit-conversions ()
  "MX-BLIT-LOAD (the canonical value of a source pixel into *MX-BLIT-PX*), MX-BLIT-STORE (a destination pixel from
   it), and MX-BLIT-LOADS and MX-BLIT-STORES (1 when a format has each), over the 2D engine's formats"
  (let ((loads nil) (stores nil))
    (loop for (code tf) in (mx-blit-texfmts)
          do (let ((l (texfmt-load-form tf (lambda (bits off) `(mx-blit-read ,bits (+ from ,off)))
                                        (lambda (k v) `(setf (aref px ,k) ,v))
                                        :channels (mx-blit-load-channels tf)))
                   (st (texfmt-store-form tf (lambda (k) `(aref px ,k))
                                          (lambda (bits off v) `(mx-blit-write ,bits (+ to ,off) ,v))
                                          :channels (mx-blit-store-channels tf) :pad #'mx-blit-pad)))
               (when l (push (list code l) loads))
               (when st (push (list code st) stores))))
    `(progn
       (defun mx-blit-load (code from)
         "the canonical value of the pixel of 2D format CODE at FROM, into *MX-BLIT-PX*"
         (declare (type (unsigned-byte 32) code) (type (unsigned-byte 64) from))
         (let ((px *mx-blit-px*))
           (case code ,@(reverse loads) (otherwise nil)))
         nil)
       (defun mx-blit-store (code to)
         "the pixel of 2D format CODE at TO, from the canonical value in *MX-BLIT-PX*"
         (declare (type (unsigned-byte 32) code) (type (unsigned-byte 64) to))
         (let ((px *mx-blit-px*))
           (case code ,@(reverse stores) (otherwise nil)))
         nil)
       (defun mx-blit-loads (code)
         (declare (type (unsigned-byte 32) code))
         (case code (,(mapcar #'first loads) 1) (otherwise 0)))
       (defun mx-blit-stores (code)
         (declare (type (unsigned-byte 32) code))
         (case code (,(mapcar #'first stores) 1) (otherwise 0))))))

(define-mx-blit-conversions)

;; each destination format is the source format of its name (the source has one more, AY8)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (x (mx-values-of :2d 'set-dst-format 'v))
    (unless (member x (mx-values-of :2d 'set-src-format 'v) :test #'equal)
      (error "the 2D destination format ~A is not a source format" x))))

(defun mx-blit-sample (pos n)
  "the pixel of a surface N pixels across at position POS (units of 2^-33): its whole part, cut to the surface"
  (declare (type (signed-byte 64) pos) (type (unsigned-byte 32) n))
  (if (<= pos 0) 0 (min (- n 1) (ash pos -33))))

(defun mx-blit-plane-base (ch dst bpp)
  "the address of the plane the blit reads (DST 0) or writes (DST 1): the surface's, plus the layers before its own
   for a block linear 2D array"
  (declare (type (unsigned-byte 32) ch dst bpp))
  (let* ((addr (if (= dst 1) (mx-addr (reg-2d ch set-dst-offset-upper) (reg-2d ch set-dst-offset-lower))
                   (mx-addr (reg-2d ch set-src-offset-upper) (reg-2d ch set-src-offset-lower))))
         (layer (if (= dst 1) (reg-2d ch set-dst-layer) 0))
         (bh (mxf :2d set-dst-block-size height (reg-2d ch set-dst-block-size)))
         (rows-per (ash 8 bh)))
    (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) layer bh rows-per))
    (if (and (= dst 1) (mx-is :2d set-dst-memory-layout v blocklinear (reg-2d ch set-dst-memory-layout))
             (<= (reg-2d ch set-dst-depth) 1) (/= layer 0))
        (wrap 64 (+ addr (* (logand (+ (* (reg-2d ch set-dst-width) bpp) 63) (lognot 63))
                            (* (ash (+ (reg-2d ch set-dst-height) (- rows-per 1)) (- (+ 3 bh))) rows-per)
                            layer)))
        addr)))

(defmacro mx-blit-at (ch side x y bpp base)
  "the address of pixel X Y of SIDE (dst or src) of the blit"
  (flet ((r (n) (intern (format nil "SET-~A-~A" side n) :dev.gpu.nvgpu)))
    `(if (mx-is :2d ,(r "MEMORY-LAYOUT") v pitch (reg-2d ,ch ,(r "MEMORY-LAYOUT")))
         (wrap 64 (+ ,base (* ,y (reg-2d ,ch ,(r "PITCH"))) (* ,x ,bpp)))
         (let ((blk (reg-2d ,ch ,(r "BLOCK-SIZE"))) (deep (> (reg-2d ,ch ,(r "DEPTH")) 1)))
           (wrap 64 (+ ,base (mx-bl-offset (* ,x ,bpp) ,y
                                           ,(if (string= side "DST") `(if deep (reg-2d ,ch set-dst-layer) 0) 0)
                                           (* (reg-2d ,ch ,(r "WIDTH")) ,bpp) (reg-2d ,ch ,(r "HEIGHT"))
                                           (mxf :2d ,(r "BLOCK-SIZE") height blk)
                                           (if deep (mxf :2d ,(r "BLOCK-SIZE") depth blk) 0))))))))

(defmacro mx-blit-span (ch side bpp)
  "the byte span of SIDE (\"SRC\" or \"DST\")'s active layer/plane"
  (flet ((r (n) (intern (format nil "SET-~A-~A" side n) :dev.gpu.nvgpu)))
    `(let ((w (reg-2d ,ch ,(r "WIDTH")))
           (h (reg-2d ,ch ,(r "HEIGHT"))))
       (declare (type (unsigned-byte 32) w h))
       (if (mx-is :2d ,(r "MEMORY-LAYOUT") v pitch (reg-2d ,ch ,(r "MEMORY-LAYOUT")))
           (* (max 1 h) (max (* w ,bpp) (reg-2d ,ch ,(r "PITCH"))))
           (let ((blk (reg-2d ,ch ,(r "BLOCK-SIZE")))
                 (z (if (and ,(string= side "DST") (> (reg-2d ,ch set-dst-depth) 1)) (reg-2d ,ch set-dst-layer) 0)))
             (declare (type (unsigned-byte 32) blk z))
             (mx-bl-size (* w ,bpp) h (+ z 1) (mxf :2d set-dst-block-size height blk)
                         (mxf :2d set-dst-block-size depth blk)))))))

(defun mx-blit-pixel (ch x y sx sy bs bd sfmt dfmt dbase sbase)
  "destination pixel X Y from source pixel SX SY: its bytes (SFMT = DFMT), or converted"
  (declare (type (unsigned-byte 32) ch x y sx sy bs bd sfmt dfmt) (type (unsigned-byte 64) dbase sbase))
  (let ((from (mx-blit-at ch "SRC" sx sy bs sbase)) (to (mx-blit-at ch "DST" x y bd dbase)))
    (declare (type (unsigned-byte 64) from to))
    (if (= sfmt dfmt)
        (dotimes (k bs) (mx-write8 (+ to k) (mx-read8 (+ from k))))
        (progn (mx-blit-load sfmt from) (mx-blit-store dfmt to))))
  nil)

(defun mx-blit (ch)
  "the blit of channel CH's 2D registers"
  (declare (type (unsigned-byte 32) ch))
  (let* ((sfmt (mxf :2d set-src-format v (reg-2d ch set-src-format)))
         (dfmt (mxf :2d set-dst-format v (reg-2d ch set-dst-format)))
         (bs (mx-color-bytes sfmt)) (bd (mx-color-bytes dfmt))
         (dx0 (sext 32 (reg-2d ch set-pixels-from-memory-dst-x0)))
         (dy0 (sext 32 (reg-2d ch set-pixels-from-memory-dst-y0)))
         (dw (sext 32 (reg-2d ch set-pixels-from-memory-dst-width)))
         (dh (sext 32 (reg-2d ch set-pixels-from-memory-dst-height)))
         (du (mx-blit-fixed (reg-2d ch set-pixels-from-memory-du-dx-frac) (reg-2d ch set-pixels-from-memory-du-dx-int)))
         (dv (mx-blit-fixed (reg-2d ch set-pixels-from-memory-dv-dy-frac) (reg-2d ch set-pixels-from-memory-dv-dy-int)))
         (sx0 (mx-blit-fixed (reg-2d ch set-pixels-from-memory-src-x0-frac)
                             (reg-2d ch set-pixels-from-memory-src-x0-int)))
         (sy0 (mx-blit-fixed (reg-2d ch set-pixels-from-memory-src-y0-frac)
                             (reg-2d ch pixels-from-memory-src-y0-int)))
         (mode (reg-2d ch set-pixels-from-memory-sample-mode))
         (corner (mx-is :2d set-pixels-from-memory-sample-mode origin corner mode))
         (sw (reg-2d ch set-src-width)) (shh (reg-2d ch set-src-height))
         (dsw (reg-2d ch set-dst-width)) (dsh (reg-2d ch set-dst-height)))
    (declare (type (unsigned-byte 32) sfmt dfmt bs bd mode sw shh dsw dsh)
             (type (signed-byte 64) dx0 dy0 dw dh du dv sx0 sy0))
    (when (mx-is :2d set-pixels-from-memory-sample-mode filter bilinear mode)
      (when (mx-say-once 43)
        (say 0 "maxwell: a 2D blit with the bilinear filter samples the nearest pixel, as ScarletNX's")))
    (cond ((or (<= dw 0) (<= dh 0) (= sw 0) (= shh 0)) nil)
          ((or (= bs 0) (= bd 0))
           (when (mx-say-once 44)
             (say 0 "maxwell: a 2D blit of a format the class header does not size is refused: nothing is written"))
           (setq *mx-refused* (+ *mx-refused* 1)))
          ((not (or (= sfmt dfmt) (and (= (mx-blit-loads sfmt) 1) (= (mx-blit-stores dfmt) 1))))
           (setq *mx-blits-unconverted* (+ *mx-blits-unconverted* 1))
           (when (mx-say-once 42)
             (say 0 "maxwell: a 2D blit from format 0x" (hex sfmt 2) " to 0x" (hex dfmt 2)
                  " has no conversion: a format has no texel format, or no store: nothing is written")))
          ((or (>= du +mx-blit-step-max+) (<= du (- +mx-blit-step-max+))
               (>= dv +mx-blit-step-max+) (<= dv (- +mx-blit-step-max+))
               (>= sx0 +mx-blit-origin-max+) (<= sx0 (- +mx-blit-origin-max+))
               (>= sy0 +mx-blit-origin-max+) (<= sy0 (- +mx-blit-origin-max+))
               (>= dx0 +mx-blit-coord-max+) (<= dx0 (- +mx-blit-coord-max+))
               (>= dy0 +mx-blit-coord-max+) (<= dy0 (- +mx-blit-coord-max+))
               (>= dsw +mx-blit-coord-max+) (>= dsh +mx-blit-coord-max+))
           (mx-refuse-once 2))
          (t
           ;; the rectangle cut to the destination surface
           (let ((x0 (max dx0 0)) (y0 (max dy0 0)) (x1 (min (+ dx0 dw) dsw)) (y1 (min (+ dy0 dh) dsh))
                 ;; the origin in units of 2^-33, half a step back at a corner
                 (ox (- (* 2 sx0) (if corner du 0))) (oy (- (* 2 sy0) (if corner dv 0)))
                 (dbase (mx-blit-plane-base ch 1 bd)) (sbase (mx-blit-plane-base ch 0 bs)))
             (declare (type (signed-byte 64) x0 y0 x1 y1 ox oy) (type (unsigned-byte 64) dbase sbase))
             (when (and (< x0 x1) (< y0 y1))
               (mx-before-read sbase (mx-blit-span ch "SRC" bs))
               (mx-before-read dbase (mx-blit-span ch "DST" bd))
               (dotimes (j (- y1 y0))
                 (let* ((y (+ y0 j)) (sy (mx-blit-sample (+ oy (* (+ (* 2 (- y dy0)) 1) dv)) shh)))
                   (declare (type (signed-byte 64) y) (type (unsigned-byte 32) sy))
                   (dotimes (i (- x1 x0))
                     (let ((x (+ x0 i)))
                       (declare (type (signed-byte 64) x))
                       (mx-blit-pixel ch x y (mx-blit-sample (+ ox (* (+ (* 2 (- x dx0)) 1) du)) sw) sy bs bd
                                      sfmt dfmt dbase sbase)))))
               (mx-wrote dbase (mx-blit-span ch "DST" bd))
               (setq *mx-blit-pixels* (+ *mx-blit-pixels* (* (- x1 x0) (- y1 y0))))))
           (setq *mx-blits* (+ *mx-blits* 1)))))
  nil)

(defmethod-mx :2d pixels-from-memory-src-y0-int (ch v i last)
  (mx-blit ch))

(defun mx-blit-reset ()
  "the blits' counts as at power on (maxwell-reset)"
  (setq *mx-blits* 0 *mx-blit-pixels* 0 *mx-blits-unconverted* 0)
  nil)

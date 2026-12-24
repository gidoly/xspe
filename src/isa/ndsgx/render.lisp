;;;; render.lisp - the rendering engine: each polygon of the render list said in the abstract graphics state, then drawn.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A polygon of polygon RAM is a draw of the abstract graphics state
;;;; (src/core/gfx.lisp, docs/gfx.md), what of it the state has a concept
;;;; for:
;;;;
;;;; | DS | Abstract state |
;;;; |---|---|
;;;; | the polygon's vertices (screen x y, z or w, the normalised w, colour, texel coordinates) | `immediate` 0..n-1 (colour: each 9-bit channel c as c >> 1, alpha the polygon's), topology `polygon` |
;;;; | TEXIMAGE_PARAM, PLTT_BASE | `texture 0`: format (format.lisp), address, size, `clut-address`, `zero-discard` (bit 29); `sampler 0`: repeat, mirrored repeat or clamp per axis, nearest |
;;;; | polygon mode 0-3, DISP3DCNT bit 1 | `texture 0 function`: modulate, decal, toon, toon-highlight (a shadow polygon modulates) |
;;;; | DISP3DCNT bit 0 (texture mapping) | `texture 0 enable` with a format |
;;;; | DISP3DCNT bit 2, ALPHA_TEST_REF | `alpha-test`: greater than ref / 31 |
;;;; | DISP3DCNT bit 3 | `blend 0`: source alpha, one minus source alpha |
;;;; | POLYGON_ATTR bits 11, 14 | `depth`: compare less or equal, write for opaque polygons and with bit 11 |
;;;; | POLYGON_ATTR bit 15, DISP3DCNT bit 7, FOG_COLOR | `fog`: enable, colour, source `depth-table` |
;;;; | the rasterization | `raster rules` `nds-spans`, `coordinates` uv-fraction 4, perspective |
;;;; | the picture | `color-target 0` (R G B 6 bits, A 5), 256 x 192 |
;;;;
;;;; The DS's own concepts the state has none for stay in the polygon's
;;;; attributes and the rendering registers, which the rules read
;;;; (pixel.lisp, pass.lisp): polygon IDs (translucency, edges, shadows), the toon,
;;;; edge and fog density tables, the rear plane, edge marking.

(in-package :isa.ndsgx)

(defun gx-init-gfx (gx)
  "what the abstract state holds of the 3D engine whatever its commands"
  (declare (type gx gx))
  (let ((gfx (gx-gfx gx)))
    (setf (gs color-target count) 1 (gs color-target 0 format) (texfmt-code a8b8g8r8)
          (gs pass width) 256 (gs pass height) 192
          (gs coordinates xy-fraction) 0 (gs coordinates uv-fraction) 4 (gs coordinates perspective) 1
          (gs raster rules) (gfx-code raster-rules nds-spans) (gs raster shade-model) (gfx-code shade-model smooth)
          (gs primitive topology) (gfx-code topology polygon)
          (gs depth test) 1 (gs blend count) 1
          (gs blend 0 src-color) (gfx-code blend-factor src-alpha) (gs blend 0 dst-color) (gfx-code blend-factor one-minus-src-alpha)
          (gs blend 0 src-alpha) (gfx-code blend-factor one) (gs blend 0 dst-alpha) (gfx-code blend-factor zero)
          (gs alpha-test compare) (gfx-code compare-op greater)
          (gs fog source) (gfx-code fog-source depth-table)
          (gs texture 0 kind) (gfx-code texture-kind d2) (gs texture 0 layout) (gfx-code texture-layout linear)
          (gs texture 0 clut-format) (texfmt-code a1b5g5r5) (gs texture 0 clut-layout) (gfx-code texture-layout linear)
          (gs sampler 0 min-filter) (gfx-code filter nearest) (gs sampler 0 mag-filter) (gfx-code filter nearest)
          (gs sampler 0 mipmap-mode) (gfx-code mipmap-mode none)))
  nil)

(defun address-mode (rep flip)
  (declare (type u8 rep flip))
  (cond ((= rep 0) (gfx-code address-mode clamp-to-edge))
        ((= flip 1) (gfx-code address-mode mirrored-repeat))
        (t (gfx-code address-mode repeat))))

(defun polygon-gfx (gx p)
  "polygon P of polygon RAM said in the abstract state, then drawn"
  (declare (type prim gx) (type u32 p))
  (let* ((gfx (gx-gfx gx)) (rr (gx-rraw gx)) (dc (gx-render-disp-cnt gx))
         (attr (aref (gx-p-attr gx) p)) (texp (aref (gx-p-texp gx) p)) (flags (aref (gx-p-flags gx) p))
         (n (aref (gx-p-n gx) p)) (alpha (bit-field attr 16 5)) (mode (bit-field attr 4 2))
         (fmt (if (= (bit-at dc 0) 1) (bit-field texp 26 3) 0))
         (opaque (if (logbitp 2 flags) 0 1))
         (func (case mode
                 (1 (gfx-code texture-function decal))
                 (2 (if (= (bit-at dc 1) 1) (gfx-code texture-function toon-highlight) (gfx-code texture-function toon)))
                 (t (gfx-code texture-function modulate)))))
    (declare (type u32 attr texp) (type u8 flags n alpha mode fmt opaque func))
    ;; the vertices
    (setf (gs immediate count) n)
    (dotimes (i n)
      (let ((v (aref (gx-p-v gx) (+ (* 10 p) i))))
        (setf (gs immediate i x) (vx gx fx v) (gs immediate i y) (vx gx fy v)
              (gs immediate i z) (aref (gx-p-z gx) (+ (* 10 p) i)) (gs immediate i w) (wrap 32 (aref (gx-p-w gx) (+ (* 10 p) i)))
              (gs immediate i color) (logior (ash (vx gx fr v) -1) (ash (ash (vx gx fg v) -1) 8) (ash (ash (vx gx fb v) -1) 16)
                                             (ash alpha 24))
              (gs immediate i u) (vx gx ts v) (gs immediate i v) (vx gx tt v))))
    ;; the texture
    (setf (gs texture 0 enable) (if (= fmt 0) 0 1) (gs texture 0 format) (gx-format-code fmt)
          (gs texture 0 address) (* 8 (logand texp #xFFFF))
          (gs texture 0 width) (ash 8 (bit-field texp 20 3)) (gs texture 0 height) (ash 8 (bit-field texp 23 3))
          (gs texture 0 pitch) (ash 8 (bit-field texp 20 3))
          (gs texture 0 clut-address) (ash (aref (gx-p-pal gx) p) (if (= fmt 2) 3 4))
          (gs texture 0 zero-discard) (bit-at texp 29) (gs texture 0 function) func
          (gs sampler 0 address-u) (address-mode (bit-at texp 16) (bit-at texp 18))
          (gs sampler 0 address-v) (address-mode (bit-at texp 17) (bit-at texp 19)))
    ;; tests, blending, fog
    (setf (gs alpha-test enable) (bit-at dc 2)
          (gs alpha-test reference) (/ (float (logand (raw8 rr #x340) 31) 1.0) 31.0)
          (gs blend 0 enable) (bit-at dc 3)
          (gs depth compare) (if (logbitp 14 attr) (gfx-code compare-op equal) (gfx-code compare-op less))
          (gs depth write) (if (or (= opaque 1) (logbitp 11 attr)) 1 0)
          (gs fog enable) (logand (bit-at attr 15) (bit-at dc 7))
          (gs fog r) (bit-field (raw16 rr #x358) 0 5) (gs fog g) (bit-field (raw16 rr #x358) 5 5)
          (gs fog b) (bit-field (raw16 rr #x358) 10 5))
    (gfx-draw gfx (gfx-code draw-kind direct) n 1 0 0 0)
    (gx-polygon gx p))
  nil)

(defun gx-render (gx)
  "the picture of the render list: the rear plane, every polygon (degenerate ones and those
   past the screen's bottom are not drawn), edge marking, fog"
  (declare (type prim gx))
  (when (= (prim-bound gx) 0) (px-bind-textures gx) (setf (prim-bound gx) 1))
  (px-bind-toon gx)
  (pass-bind gx)
  (gx-pass gx 0)
  (dotimes (k (gx-render-count gx))
    (let ((p (aref (gx-rlist gx) k)))
      (unless (logbitp 0 (aref (gx-p-flags gx) p))
        (polygon-gfx gx p))))
  (gx-pass gx 1)
  (let ((dc (gx-render-disp-cnt gx)))
    (when (logbitp 4 dc) (gx-gap gx +gap-antialias+)))
  nil)

(defun gx-line-rgba (gx x y)
  "the picture's pixel X Y: R G B (6 bits) in bytes 0-2, alpha (5 bits) in byte 3"
  (declare (type gx gx) (type u32 x y))
  (aref (gx-col gx) (+ (logand x 255) (* 256 y))))

(defun gx-picture-hash (gx)
  "a 64-bit FNV-1a hash of the picture's pixels"
  (declare (type gx gx))
  (let ((h #xCBF29CE484222325))
    (declare (type u64 h))
    (dotimes (i 49152)
      (setq h (wrap 64 (* (logxor h (aref (gx-col gx) i)) #x100000001B3))))
    h))
